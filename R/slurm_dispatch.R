# Fire-and-Track Pipeline Dispatch
# SLURM dependency chaining and barrier functions for targets integration

#' Dispatch Job with SLURM Dependencies
#'
#' Wraps a processing function to handle SLURM job dependencies automatically.
#' Inspects upstream [slurm_job_result] objects, errors on failed jobs, and
#' injects `--dependency=afterok:JOBID` for jobs still running.
#'
#' @param fn Function that calls [run_slurm_job()] or [run_singularity_job()].
#' @param upstream A [slurm_job_result] or list of them from an upstream target.
#' @param ... Additional arguments passed to `fn`.
#'
#' @return A [slurm_job_result] from `fn`.
#'
#' @details
#' The dispatch flow:
#' 1. Extract job IDs from upstream results
#' 2. Check status of each upstream job with [check_slurm_status_confirmed()]
#' 3. Error immediately if any upstream failed/cancelled/timed out, or if its
#'    status is still `"unknown"` after the retries
#' 4. Verify completion files exist for completed jobs
#' 5. For pending/running jobs, set `options(slurm_job_dependency = "afterok:JOBID")`
#'    which [run_slurm_job()] reads to inject `#SBATCH --dependency=` headers
#' 6. Call `fn(get_result_path(upstream, wait = FALSE), ...)`
#'
#' This enables the entire SLURM DAG to be submitted in one `tar_make()` call
#' without blocking. SLURM's own dependency system handles sequencing.
#'
#' @section Usage in targets:
#' ```r
#' tar_target(
#'   cellbender_result,
#'   dispatch_with_deps(run_cellbender, upstream = cellranger_result, ...),
#'   deployment = "main",
#'   cue = tar_cue(mode = "always")
#' )
#' ```
#'
#' @seealso [get_result_path()], [run_slurm_job()], [slurm_job_result]
#' @export
#' @importFrom cli cli_alert_info cli_abort
dispatch_with_deps <- function(fn, upstream, ...) {
    job_ids <- collect_job_ids(upstream)

    if (length(job_ids) > 0) {
        statuses <- vapply(job_ids, check_slurm_status_confirmed, character(1))

        failed <- statuses %in% slurm_failed_statuses
        if (any(failed)) {
            cli::cli_abort(c(
                "Upstream job(s) failed",
                "x" = "{paste0(job_ids[failed], ' (', statuses[failed], ')', collapse = ', ')}"
            ))
        }

        # An upstream SLURM cannot account for, even after retries, used to
        # match no branch here: no dependency was added and fn() ran at once,
        # possibly on outputs that do not exist. Neither proceeding nor
        # depending on a job SLURM does not know is safe, so stop.
        unknown <- statuses == "unknown"
        if (any(unknown)) {
            cli::cli_abort(c(
                "Cannot determine the state of upstream job(s):
                 {paste(job_ids[unknown], collapse = ', ')}",
                "x" = "{.code squeue} and {.code sacct} gave no usable status
                       across repeated attempts.",
                "i" = "Check the job(s) by hand before re-running."
            ))
        }

        complete <- statuses == "complete"
        if (any(complete)) {
            verify_completion_files(upstream)
        }

        pending <- statuses %in% slurm_active_statuses
        if (any(pending)) {
            dep_string <- paste0("afterok:", paste(job_ids[pending], collapse = ":"))
            cli::cli_alert_info("Adding dependency: {dep_string}")
            old_opt <- getOption("slurm_job_dependency")
            on.exit(options(slurm_job_dependency = old_opt), add = TRUE)
            options(slurm_job_dependency = dep_string)
        }
    }

    fn(get_result_path(upstream, wait = FALSE), ...)
}


#' Get Result Path from SLURM Job Result
#'
#' Extracts the output path from a [slurm_job_result], optionally blocking
#' until the SLURM job completes. Used as a barrier in targets pipelines.
#'
#' While waiting it polls [check_slurm_status()] and stops as soon as the
#' answer is final:
#' * `"complete"` returns the path.
#' * `"failed"`, `"cancelled"` or `"timeout"` aborts at once. These include
#'   `OUT_OF_MEMORY`, `NODE_FAIL` and the other terminal SLURM states (see
#'   [map_slurm_state()]), which used to be polled until `timeout`.
#' * `"pending"` or `"running"` keeps waiting.
#' * `"unknown"` keeps waiting, but aborts once it has lasted
#'   `unknown_timeout` seconds without a break: a short squeue/sacct outage
#'   is ridden out, a job SLURM cannot account for is not waited on for the
#'   whole `timeout`.
#'
#' A result whose `job_id` is `NA` or empty (a script exists but no job ID is
#' known) aborts at once when `wait = TRUE`: there is no job to poll, and
#' polling one would only end at `timeout`.
#'
#' @param x A [slurm_job_result] or character path.
#' @param wait Logical. If `TRUE` (default), polls SLURM until job completes.
#' @param poll_interval Numeric. Seconds between status checks (default 30).
#' @param timeout Numeric. Maximum seconds to wait (default 7200 = 2 hours).
#' @param unknown_timeout Numeric. Seconds an unbroken run of `"unknown"`
#'   answers is tolerated before aborting (default 600 = 10 minutes).
#'
#' @return Character path to the completion file or script.
#'
#' @section Barrier pattern in targets:
#' ```r
#' tar_target(
#'   job_ready,
#'   get_result_path(job_result, wait = TRUE),
#'   deployment = "main"
#' )
#' ```
#'
#' @seealso [dispatch_with_deps()], [slurm_job_result], [check_slurm_status()]
#' @export
#' @importFrom cli cli_alert_info cli_alert_success cli_abort
get_result_path <- function(x, wait = TRUE, poll_interval = 30, timeout = 7200,
                            unknown_timeout = 600) {
    if (!inherits(x, "slurm_job_result")) return(as.character(x))

    if (x$status == "complete" || is.null(x$job_id)) {
        return(x$path)
    }

    if (!wait) return(x$path)

    if (is.na(x$job_id) || !nzchar(x$job_id)) {
        cli::cli_abort(c(
            "Cannot wait for {.path {x$path}}: no SLURM job ID is known.",
            "i" = "A pending job writes no {.file slurm-<id>.out}, so its ID
                   cannot be read from {.path {x$working_dir}}.",
            "i" = "{.fn find_live_slurm_job} asks SLURM for it by name."
        ))
    }

    cli::cli_alert_info("Waiting for SLURM job {x$job_id}...")
    start_time <- Sys.time()
    unknown_since <- NULL

    repeat {
        status <- check_slurm_status(x$job_id)
        now <- Sys.time()

        if (status == "complete") {
            cli::cli_alert_success("Job {x$job_id} completed")
            break
        }

        if (status %in% slurm_failed_statuses) {
            cli::cli_abort(c(
                "SLURM job {x$job_id} {status}",
                "i" = "Check logs in {x$working_dir}",
                "i" = "{.code sacct -j {x$job_id} -o JobID,State,ExitCode,MaxRSS}
                       shows the exact SLURM state."
            ))
        }

        if (identical(status, "unknown")) {
            unknown_since <- unknown_since %||% now
            unknown_for <- as.numeric(difftime(now, unknown_since, units = "secs"))
            if (unknown_for >= unknown_timeout) {
                cli::cli_abort(c(
                    "Cannot determine the state of SLURM job {x$job_id}.",
                    "x" = "{.code squeue} and {.code sacct} gave no usable status
                           for {round(unknown_for)}s.",
                    "i" = "Check the job by hand; logs in {x$working_dir}"
                ))
            }
        } else {
            unknown_since <- NULL
        }

        elapsed <- as.numeric(difftime(now, start_time, units = "secs"))
        if (elapsed > timeout) {
            cli::cli_abort("Timeout waiting for job {x$job_id} after {timeout}s")
        }

        Sys.sleep(poll_interval)
    }

    x$path
}


#' Collect Job IDs from Upstream Results
#'
#' Extracts SLURM job IDs from a single [slurm_job_result] or list of them.
#'
#' @param upstream A [slurm_job_result], list of them, or NULL.
#' @return Character vector of job IDs (may be empty).
#'
#' @export
collect_job_ids <- function(upstream) {
    if (is.null(upstream)) return(character(0))

    if (is.list(upstream) && !inherits(upstream, "slurm_job_result")) {
        ids <- vapply(upstream, function(x) {
            if (inherits(x, "slurm_job_result") && !is.null(x$job_id)) {
                x$job_id
            } else {
                NA_character_
            }
        }, character(1))
        return(ids[!is.na(ids)])
    }

    if (inherits(upstream, "slurm_job_result") && !is.null(upstream$job_id)) {
        return(upstream$job_id)
    }

    character(0)
}


#' Get Working Directory from SLURM Result
#'
#' Extracts the working directory from a [slurm_job_result] or infers it
#' from a file path by walking up directory levels.
#'
#' @param result A [slurm_job_result] or character path.
#' @param completion_depth Integer. Number of directory levels to walk up
#'   from the path to reach the working directory (default 0).
#'
#' @return Character path to the working directory, or NULL.
#'
#' @export
get_slurm_working_dir <- function(result, completion_depth = 0L) {
    if (inherits(result, "slurm_job_result")) return(result$working_dir)

    path <- as.character(result)
    if (is.null(path) || length(path) == 0 || is.na(path)) return(NULL)
    if (grepl("\\.sh$", path)) return(dirname(path))

    for (i in seq_len(completion_depth + 1L)) path <- dirname(path)
    path
}
