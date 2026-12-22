# SLURM Job Status Checking
# Query squeue and sacct, and map what they print onto one finite vocabulary.

# The single mapping from raw SLURM job states to hprcc's status vocabulary.
# Every status consumer in hprcc reads it through map_slurm_state(); nothing
# compares a raw squeue/sacct string. Ported from haemProcessR's #194 fix and
# extended to squeue (haemProcessR #380): squeue reported its state unmapped,
# so callers matching the documented set missed "completed", "completing",
# "out_of_memory" and the rest, and get_result_path() polled until timeout.
#
# It is a table, not a chain of grepl() branches, so the table is the
# documentation (rendered into ?map_slurm_state) and there is one copy.
slurm_state_map <- c(
    # Queued, held, stopped or suspended. The job still exists and will move
    # on. SLURM requeues a job by putting it back to PENDING.
    PENDING       = "pending",
    CONFIGURING   = "pending",
    REQUEUED      = "pending",
    REQUEUE_HOLD  = "pending",
    REQUEUE_FED   = "pending",
    RESV_DEL_HOLD = "pending",
    SUSPENDED     = "pending",
    STOPPED       = "pending",
    RESIZING      = "pending",
    # Running, or finished but not yet closed out by SLURM: the exit state is
    # not final, so this is not "complete" yet.
    RUNNING       = "running",
    COMPLETING    = "running",
    SIGNALING     = "running",
    STAGE_OUT     = "running",
    COMPLETED     = "complete",
    # Terminal failures. sacct reports most of these as their own strings,
    # NOT as FAILED. Before haemProcessR #194 they fell through to "unknown",
    # which that caller read as success: an OOM kill looked like a good run.
    FAILED        = "failed",
    OUT_OF_MEMORY = "failed",
    NODE_FAIL     = "failed",
    BOOT_FAIL     = "failed",
    DEADLINE      = "failed",
    # PREEMPTED is terminal unless requeued. Failed is the fail-closed reading:
    # a requeued job shows as PENDING on the next poll (squeue is asked first),
    # whereas reporting success for a stopped job cannot be undone.
    PREEMPTED     = "failed",
    SPECIAL_EXIT  = "failed",
    REVOKED       = "failed",
    CANCELLED     = "cancelled",
    TIMEOUT       = "timeout"
)

# Status groups, read by every caller that branches on a status, so the sets
# are defined once.
slurm_failed_statuses <- c("failed", "cancelled", "timeout")
slurm_active_statuses <- c("pending", "running")

# The table above as roxygen markdown, so ?map_slurm_state cannot drift from it.
slurm_state_doc_table <- function() {
    statuses <- unique(slurm_state_map)
    rows <- vapply(statuses, function(s) {
        states <- names(slurm_state_map)[slurm_state_map == s]
        paste0("| `\"", s, "\"` | ", paste0("`", states, "`", collapse = ", "), " |")
    }, character(1))
    paste(c("| Status | Raw SLURM states |", "|---|---|", rows,
            "| `\"unknown\"` | anything else, an empty answer, or no answer |"),
          collapse = "\n")
}


#' Map A Raw SLURM Job State To hprcc's Status Vocabulary
#'
#' Turns a job state as printed by `squeue -o %T` or `sacct -o State` into
#' one of a finite set of statuses. [check_slurm_status()] uses it for both
#' commands, so its callers never see a raw state.
#'
#' The mapping:
#'
#' `r slurm_state_doc_table()`
#'
#' The input is matched case-insensitively. Text after the state word is
#' ignored, as in sacct's `"CANCELLED by 12345"`. sacct's default 10-character
#' column truncates long states and marks them with `+` (`"OUT_OF_ME+"`,
#' `"CANCELLED+"`). A truncated state is accepted when every state it could be
#' maps to the same status.
#'
#' A state that is not in the table maps to `"unknown"` with a warning naming
#' it. Reading a state we do not recognise is not the same as reading nothing,
#' and the warning says the table needs extending. It is never folded into a
#' plausible status.
#'
#' @param state Character vector of raw SLURM states.
#'
#' @return A character vector the same length as `state`, each element one of
#'   `"pending"`, `"running"`, `"complete"`, `"failed"`, `"cancelled"`,
#'   `"timeout"` or `"unknown"`.
#'
#' @examples
#' map_slurm_state(c("RUNNING", "OUT_OF_MEMORY", "CANCELLED by 12345", "OUT_OF_ME+"))
#'
#' @seealso [check_slurm_status()]
#' @export
map_slurm_state <- function(state) {
    vapply(as.character(state), map_one_slurm_state, character(1),
           USE.NAMES = FALSE)
}

map_one_slurm_state <- function(raw) {
    if (is.na(raw)) return("unknown")
    # Keep the state word only: sacct appends the canceller ("CANCELLED by N").
    token <- toupper(sub("[[:space:]].*$", "", trimws(raw)))
    if (!nzchar(token)) return("unknown")

    if (token %in% names(slurm_state_map)) return(unname(slurm_state_map[token]))

    if (endsWith(token, "+")) {
        stem <- sub("\\+$", "", token)
        candidates <- unique(slurm_state_map[startsWith(names(slurm_state_map), stem)])
        if (nzchar(stem) && length(candidates) == 1L) return(unname(candidates))
    }

    cli::cli_warn(c(
        "Unrecognised SLURM job state {.val {raw}}, treated as {.val unknown}.",
        "i" = "hprcc's state table ({.fn map_slurm_state}) should learn this state."
    ))
    "unknown"
}


#' Check SLURM Job Status
#'
#' Queries SLURM for a job's status. Asks `squeue` first, which knows queued
#' and running jobs and, for a few minutes, recently finished ones. Falls back
#' to `sacct` for jobs that have left the queue. Whichever answers, its state
#' goes through [map_slurm_state()], so the result is always one of the
#' documented statuses, never a raw SLURM state.
#'
#' `"unknown"` means SLURM gave no usable answer, or gave a state hprcc does
#' not recognise (with a warning). It never means the job finished. A single
#' indeterminate reading can be a transient `squeue`/`sacct` failure; use
#' [check_slurm_status_confirmed()] to retry it before deciding anything.
#'
#' @param job_id Character. SLURM job ID to check.
#'
#' @return Character string: one of `"pending"`, `"running"`, `"complete"`,
#'   `"failed"`, `"cancelled"`, `"timeout"`, `"unknown"`. `"unknown"` also when
#'   `job_id` is NULL, NA or empty, or when neither command can be run (for
#'   example off the cluster).
#'
#' @seealso [map_slurm_state()] for the mapping,
#'   [check_slurm_status_confirmed()] to retry an indeterminate answer.
#' @export
check_slurm_status <- function(job_id) {
    if (is.null(job_id) || length(job_id) != 1L || is.na(job_id) ||
        !nzchar(job_id)) {
        return("unknown")
    }

    state <- query_slurm_state("squeue", c("-j", job_id, "-h", "-o", "%T"))
    # -P: no padding and no truncation, so "OUT_OF_MEMORY" arrives whole.
    state <- state %||%
        query_slurm_state("sacct", c("-j", job_id, "-n", "-X", "-P", "-o", "State"))

    if (is.null(state)) return("unknown")
    map_slurm_state(state)
}

# The first state line a SLURM command printed, or NULL when it gave no answer.
# No answer covers: the command is missing (CI, off-cluster); it exited
# non-zero, as squeue does for a job that has left the queue
# ("slurm_load_jobs error: Invalid job id specified", exit 1); or it printed
# nothing, as sacct does for an id it has never seen.
query_slurm_state <- function(cmd, args) {
    out <- tryCatch(
        suppressWarnings(system2(cmd, args, stdout = TRUE, stderr = TRUE)),
        error = function(e) NULL
    )
    if (is.null(out)) return(NULL)
    exit <- attr(out, "status")
    if (!is.null(exit) && exit != 0) return(NULL)
    out <- trimws(out)
    out <- out[nzchar(out)]
    if (!length(out) || grepl("error|invalid", out[1], ignore.case = TRUE)) {
        return(NULL)
    }
    out[1]
}


#' Check SLURM Job Status, Confirming An Indeterminate Answer
#'
#' Like [check_slurm_status()], but an `"unknown"` answer is retried before it
#' is believed. A single `"unknown"` conflates a transient `squeue`/`sacct`
#' failure with a job SLURM genuinely cannot account for. Deciding on one such
#' reading is what let an unknown status be read as success (haemProcessR
#' #194).
#'
#' Only the indeterminate case is retried. A definite answer is returned at
#' once, so the common path costs one query.
#'
#' @param job_id Character. SLURM job ID.
#' @param retries Integer. Extra attempts, made only while the answer is
#'   `"unknown"`.
#' @param wait Numeric. Seconds between attempts.
#'
#' @return The same vocabulary as [check_slurm_status()]. `"unknown"` only if
#'   every attempt was indeterminate.
#'
#' @export
#' @importFrom cli cli_alert_info
check_slurm_status_confirmed <- function(job_id, retries = 2L, wait = 5) {
    status <- check_slurm_status(job_id)
    if (!identical(status, "unknown") || retries <= 0) return(status)

    for (i in seq_len(retries)) {
        Sys.sleep(wait)
        status <- check_slurm_status(job_id)
        if (!identical(status, "unknown")) {
            cli::cli_alert_info(
                "SLURM status for job {job_id} resolved to {.val {status}} on
                 attempt {i + 1}; the first query was indeterminate."
            )
            return(status)
        }
    }
    status
}


#' Latest SLURM Job Launched From A Directory
#'
#' The job ID of the newest `slurm-<id>.out` in `dir`, chosen by numeric ID.
#' Picking the maximum as text chooses the wrong job once IDs gain a digit:
#' `"9999999"` sorts after `"10000000"`.
#'
#' @param dir Character. Directory holding the `slurm-<id>.out` files, such as
#'   a [run_slurm_job()] working directory.
#'
#' @return The job ID as a string, or `NA_character_` if there is none.
#'
#' @export
latest_slurm_job_id <- function(dir) {
    files <- list.files(dir, pattern = "^slurm-[0-9]+\\.out$")
    if (!length(files)) return(NA_character_)
    ids <- sub("^slurm-([0-9]+)\\.out$", "\\1", files)
    ids[which.max(as.numeric(ids))]
}


#' Find A Live SLURM Job By Name
#'
#' Asks SLURM whether one of your jobs with this name, running in this
#' working directory, is pending or running.
#'
#' @param name Character. The SLURM job name.
#' @param working_dir Character. The job's working directory. Jobs with the same
#'   name in a different directory are not matched, so a name only has to be
#'   unique per directory.
#'
#' @return The job ID as a character string, or `NULL` if none is live.
#'
#' @export
find_live_slurm_job <- function(name, working_dir) {
    # No squeue (CI, off-cluster) means SLURM cannot be asked: return NULL and
    # let run_slurm_job() fall back to its file checks, as before.
    res <- tryCatch(
        suppressWarnings(
            # system2() does not quote its args: unquoted, the | in the format
            # is a shell pipe. shQuote() on both user-controlled and literal
            # values.
            system2("squeue", c("--me", "--name", shQuote(name), "-h", "-o",
                                shQuote("%i|%Z")),
                    stdout = TRUE, stderr = TRUE)
        ),
        error = function(e) character(0)
    )
    res <- res[grepl("^[0-9]+\\|", res)]
    if (!length(res)) return(NULL)
    ids  <- sub("\\|.*$", "", res)
    dirs <- sub("^[^|]*\\|", "", res)
    want <- normalizePath(working_dir, mustWork = FALSE)
    hit  <- ids[normalizePath(dirs, mustWork = FALSE) == want]
    if (length(hit)) hit[1] else NULL
}


#' Verify Completion Files Exist
#'
#' Checks that expected output files exist for a completed SLURM job.
#' Used by [dispatch_with_deps()] to validate upstream results before
#' submitting dependent jobs.
#'
#' @param result A [slurm_job_result] object or list of them.
#'
#' @return Invisible `TRUE` if all files verified. Errors if a completed
#'   job has missing output files.
#'
#' @export
#' @importFrom cli cli_abort
verify_completion_files <- function(result) {
    if (is.list(result) && !inherits(result, "slurm_job_result")) {
        for (r in result) verify_completion_files(r)
        return(invisible(TRUE))
    }

    if (!inherits(result, "slurm_job_result")) return(invisible(TRUE))
    if (is.null(result$completion_files) || is.null(result$job_id)) {
        return(invisible(TRUE))
    }

    status <- check_slurm_status(result$job_id)
    if (status != "complete") return(invisible(TRUE))

    exists <- vapply(result$completion_files, file.exists, logical(1))
    if (!any(exists)) {
        cli::cli_abort(c(
            "Upstream job {result$job_id} completed but output files missing",
            "x" = "Expected: {result$completion_files[1]}",
            "i" = "Check logs in {result$working_dir}"
        ))
    }
    invisible(TRUE)
}
