#' @import dplyr
#' @import ggplot2
#' @import shiny
#' @importFrom stats density
NULL

#' Remove hash suffix from phase name
#' 
#' @param phase Character vector of phase names with IDs
#' @return Character vector of cleaned phase names
#' @keywords internal
clean_phase_name <- function(phase) {
    # Remove hash suffix to group tasks by phase
    sub("_[0-9a-f]{16}$", "", phase)
}

# Memory headroom required above a target's measured peak before a controller
# counts as big enough. autometric samples once a second and measures the
# worker's R process only, so it misses short spikes between samples and the
# memory of child processes (BiocParallel / future workers); 1.3x covers both
# and leaves room to avoid OOM kills.
MEMORY_MARGIN <- 1.3

#' Summarize resource usage and recommend controllers for targets
#'
#' Reads the crew worker logs (see [read_targets_logs()]) and, for each target,
#' compares its measured peak memory, CPU and run time with the controller it
#' actually ran on, then recommends the smallest controller that fits.
#'
#' @section Which controller a target ran on:
#' For each worker job, from SLURM's own record (`sacct`): crew.cluster names a
#' worker job `crew-worker-<controller>-<hash>`, and sacct keeps the CPUs,
#' memory and time limit that job was given. That is what ran, even if the
#' script has changed since, and it covers custom controllers made with
#' [add_controller()] exactly as it covers presets. Jobs sacct no longer knows
#' (or any job, off-cluster) fall back to the targets script: the controller
#' that [targets::tar_manifest()] resolves for the target, with the
#' `tar_option_set(resources = )` default for targets that set none. The
#' `controller_source` column says which was used.
#'
#' @section Recommendations:
#' Candidates are the controllers the pipeline defines (hprcc's presets plus
#' its custom controllers, read from the script's controller group), any
#' controller seen in the logs, and `controllers` if given. A controller fits
#' a target when
#' * its memory is at least `memory_margin` (default 1.3) times the target's
#'   peak, which covers spikes between the 1 s samples and child processes
#'   autometric does not see;
#' * it has at least the CPUs the target kept busy; and
#' * its walltime is at least the target's longest run.
#'
#' `status` is `"underprovisioned"` when the controller the target ran on does
#' not fit, `"overprovisioned"` when another candidate fits and is no larger on
#' CPUs, memory or walltime and smaller on at least one, `"ok"` otherwise, and
#' `"unknown"` when the controller or its resources cannot be determined.
#' GPU controllers are only recommended for targets that ran on one.
#'
#' CPU load is capped at each job's allocation by SLURM, so CPUs can show a
#' controller is too big, never too small, and a peak measured on a bigger
#' controller is not evidence the target needs it: CPUs are judged from the
#' jobs on `current_controller` only. Memory and run time are judged from all
#' jobs in the window.
#'
#' @section Memory:
#' autometric samples the worker's R process only, so it misses the memory of
#' child processes (BiocParallel, future and similar workers). When the job
#' ran a single target (the default, `tasks_max = 1`), SLURM's MaxRSS for the
#' job, which includes them, is used if it is larger. Without sacct the peak is
#' autometric's alone and can be far too low for a target that forks.
#'
#' @section Historic peaks:
#' Logs accumulate across runs, so a peak may come from an old run or from a
#' worker that was killed. Each row reports the job and time of its peak
#' (`peak_job_id`, `peak_time`, and `peak_job_state` from sacct, e.g.
#' `OUT_OF_MEMORY`). Use `since`, `until` or `job_ids` to summarise one run.
#'
#' @section Targets that run on the main process:
#' Targets with `deployment = "main"` run in the `tar_make()` process, which
#' crew does not monitor, so they have no autometric log and are not in the
#' result. Their names are in `attr(result, "main_targets")` when the script is
#' known. To size one, run it once with `deployment = "worker"`.
#'
#' @param path Path to the logs directory. Defaults to `_targets/logs`.
#' @param targets_file Path to the targets script. If `NULL`, `_targets.R` is
#'   looked for two levels above `path` (or in the working directory). A script
#'   that is given or found but cannot be read by [targets::tar_manifest()] is
#'   an error.
#' @param since,until,job_ids Restrict the logs, as in [read_targets_logs()].
#' @param controllers Optional extra candidate controllers, as a data frame
#'   with columns `controller` (or `tier`), `cpus`, `memory_gb` and
#'   `walltime_min` (or `time_min`) - for example [slurm_tiers()]. These take
#'   precedence over the script's specs for the same name.
#' @param memory_margin Memory headroom factor, default 1.3.
#' @param sacct `TRUE` (default) to look the worker jobs up in SLURM
#'   accounting; `FALSE` to use the targets script only.
#'
#' @return A data frame, one row per target, with columns:
#'   \describe{
#'     \item{target}{Target name.}
#'     \item{current_controller}{Controller of the target's most recent job.}
#'     \item{controller_source}{`"sacct"` or `"script"`.}
#'     \item{script_controller}{Controller the script assigns now (`NA` if
#'       unknown); differs from `current_controller` when the script changed
#'       after the last run.}
#'     \item{cpus, memory_gb, walltime_min}{Resources of `current_controller`.}
#'     \item{peak_memory_gb}{Peak memory, in GiB (SLURM's `G`): the larger of
#'       autometric's peak and SLURM's MaxRSS for the job (see Memory).}
#'     \item{autometric_peak_gb}{Peak resident memory of the worker's R
#'       process alone, from autometric.}
#'     \item{peak_cpu_pct}{Peak CPU load relative to one core (200 = two
#'       cores busy), on `current_controller`'s jobs (see Recommendations).}
#'     \item{duration_min}{Longest run, in minutes.}
#'     \item{n_jobs}{Worker jobs (branches and reruns) summarised.}
#'     \item{peak_job_id, peak_time, peak_job_state}{SLURM job, time and final
#'       SLURM state of the peak memory sample.}
#'     \item{recommended_controller}{Smallest fitting candidate (`NA` if none
#'       fits).}
#'     \item{status}{`"underprovisioned"`, `"overprovisioned"`, `"ok"` or
#'       `"unknown"`.}
#'   }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' summary <- summarize_resource_usage(
#'     "/path/to/_targets/logs",
#'     targets_file = "/path/to/_targets.R",
#'     since = "2026-12-20"
#' )
#' summary[summary$status != "ok", ]
#' }
summarize_resource_usage <- function(path = NULL,
                                     targets_file = NULL,
                                     since = NULL,
                                     until = NULL,
                                     job_ids = NULL,
                                     controllers = NULL,
                                     memory_margin = MEMORY_MARGIN,
                                     sacct = TRUE) {
    logs <- read_targets_logs(path, units_memory = "bytes",
                              since = since, until = until, job_ids = job_ids)
    script <- resolve_targets_script(path, targets_file)
    summarize_logs(logs, script = script, controllers = controllers,
                   memory_margin = memory_margin, sacct = sacct)
}

# The work of summarize_resource_usage() on logs already read (memory in
# bytes), so explore_logs() can reuse it without reading the logs twice.
summarize_logs <- function(logs, script, controllers = NULL,
                           memory_margin = MEMORY_MARGIN, sacct = TRUE) {
    if (!is.numeric(memory_margin) || length(memory_margin) != 1L ||
        is.na(memory_margin) || memory_margin < 1) {
        cli::cli_abort("{.arg memory_margin} must be one number >= 1.")
    }
    pipeline <- if (!is.null(script)) script_controllers(script) else NULL
    if (is.null(pipeline)) {
        cli::cli_warn(c(
            "No targets script given or found.",
            "i" = "Controllers come from SLURM accounting only, and only controllers seen in the logs can be recommended.",
            "i" = "Pass {.arg targets_file} to use the pipeline's own controllers."
        ))
    }

    # Worker samples only: drop autometric's idle phase, targets' main-process
    # phases, and samples autometric flags as untrustworthy.
    keep <- !is.na(logs$status) & logs$status == 0L &
        !is.na(logs$resident) & logs$phase != "__DEFAULT__" &
        !grepl("^(prepare|conclude): ", logs$phase)
    logs <- logs[keep, , drop = FALSE]
    if (nrow(logs) == 0) {
        cli::cli_inform("No target samples in the logs.")
        return(empty_usage_summary())
    }
    logs$target <- target_of_phase(logs$phase, pipeline$targets$target)

    jobs <- target_jobs(logs)
    sacct_jobs <- if (isTRUE(sacct)) {
        sacct_worker_jobs(
            unique(jobs$slurm_job_id),
            from = as.POSIXct(min(jobs$start), origin = "1970-01-01"),
            to = as.POSIXct(max(jobs$end), origin = "1970-01-01")
        )
    }
    jobs <- attach_job_controllers(jobs, sacct_jobs, pipeline)
    candidates <- candidate_controllers(pipeline, sacct_jobs, controllers)

    result <- do.call(rbind, lapply(split(jobs, jobs$target), function(d) {
        evaluate_target(d, candidates, pipeline, memory_margin)
    }))

    status_order <- c("underprovisioned", "overprovisioned", "unknown", "ok")
    result <- result[order(match(result$status, status_order), result$target), ,
                     drop = FALSE]
    rownames(result) <- NULL

    if (!is.null(pipeline)) {
        main <- pipeline$targets$target[pipeline$targets$deployment == "main"]
        attr(result, "main_targets") <- main
        if (length(main)) {
            cli::cli_inform(c(
                "i" = "{length(main)} target{?s} run{?s/} on the main process ({.code deployment = \"main\"}) and {?has/have} no autometric log.",
                " " = "See {.code attr(x, \"main_targets\")}."
            ))
        }
    }
    result
}

empty_usage_summary <- function() {
    data.frame(
        target = character(), current_controller = character(),
        controller_source = character(), script_controller = character(),
        cpus = numeric(), memory_gb = numeric(), walltime_min = numeric(),
        peak_memory_gb = numeric(), autometric_peak_gb = numeric(),
        peak_cpu_pct = numeric(),
        duration_min = numeric(), n_jobs = integer(),
        peak_job_id = character(), peak_time = as.POSIXct(character()),
        peak_job_state = character(), recommended_controller = character(),
        status = character(), stringsAsFactors = FALSE
    )
}

# Target name of each autometric phase: the phase itself, or a branch
# (`<target>_<16 hex>`) of a known target.
target_of_phase <- function(phase, known = NULL) {
    stripped <- clean_phase_name(phase)
    if (length(known)) ifelse(phase %in% known, phase, stripped) else stripped
}

# One row per (target, worker job).
target_jobs <- function(logs) {
    logs$epoch <- as.numeric(logs$timestamp)
    logs |>
        dplyr::group_by(target, slurm_job_id) |>
        dplyr::summarise(
            peak_memory_gb = max(resident) / 1024^3,
            peak_time = epoch[which.max(resident)],
            peak_core = max(core),
            start = min(epoch),
            end = max(epoch),
            .groups = "drop"
        ) |>
        dplyr::mutate(duration_min = (end - start) / 60) |>
        as.data.frame(stringsAsFactors = FALSE)
}

# Add the controller each job ran on, and its resources: sacct first, the
# script's mapping and controller specs as the fallback.
attach_job_controllers <- function(jobs, sacct_jobs, pipeline) {
    idx <- if (is.null(sacct_jobs)) rep(NA_integer_, nrow(jobs)) else
        match(jobs$slurm_job_id, sacct_jobs$slurm_job_id)
    from_sacct <- !is.na(idx)
    jobs$controller_source <- ifelse(from_sacct, "sacct", NA_character_)
    jobs$controller <- NA_character_
    jobs$state <- NA_character_
    jobs$cpus <- NA_real_
    jobs$memory_gb <- NA_real_
    jobs$walltime_min <- NA_real_
    jobs$partition <- NA_character_
    jobs$maxrss_gb <- NA_real_
    if (any(from_sacct)) {
        s <- sacct_jobs[idx[from_sacct], , drop = FALSE]
        jobs$controller[from_sacct] <- s$controller
        jobs$state[from_sacct] <- s$state
        jobs$cpus[from_sacct] <- s$cpus
        jobs$memory_gb[from_sacct] <- s$memory_gb
        jobs$walltime_min[from_sacct] <- s$walltime_min
        jobs$partition[from_sacct] <- s$partition
        jobs$maxrss_gb[from_sacct] <- s$maxrss_gb
    }
    if (!is.null(pipeline)) {
        fallback <- is.na(jobs$controller)
        mapped <- pipeline$targets$controller[
            match(jobs$target[fallback], pipeline$targets$target)
        ]
        jobs$controller[fallback] <- mapped
        jobs$controller_source[fallback & !is.na(jobs$controller)] <- "script"
        # Resources sacct did not give come from the script's definition.
        spec <- match(jobs$controller, pipeline$controllers$controller)
        for (col in c("cpus", "memory_gb", "walltime_min", "partition")) {
            fill <- is.na(jobs[[col]]) & !is.na(spec)
            jobs[[col]][fill] <- pipeline$controllers[[col]][spec[fill]]
        }
    }
    # autometric measures the worker's R process only. SLURM's MaxRSS covers the
    # whole job, child processes included (a target with 4 parallel processes
    # measured 4.6 GB by autometric and 24 GB by MaxRSS), so a job's peak is the
    # larger of the two - but only for a job that ran a single target, as
    # MaxRSS cannot be split between targets.
    single <- stats::ave(seq_len(nrow(jobs)), jobs$slurm_job_id, FUN = length) == 1L
    jobs$job_memory_gb <- ifelse(
        single & !is.na(jobs$maxrss_gb),
        pmax(jobs$peak_memory_gb, jobs$maxrss_gb),
        jobs$peak_memory_gb
    )
    jobs
}

# Every controller a recommendation may name, with its resources. Precedence
# for the same name: `controllers` argument > script definition > latest sacct
# record.
candidate_controllers <- function(pipeline, sacct_jobs, controllers) {
    cols <- c("controller", "cpus", "memory_gb", "walltime_min", "partition")
    from_sacct <- if (!is.null(sacct_jobs) && nrow(sacct_jobs)) {
        s <- sacct_jobs[order(as.numeric(sacct_jobs$slurm_job_id),
                              decreasing = TRUE), cols, drop = FALSE]
        s[!duplicated(s$controller), , drop = FALSE]
    }
    from_user <- if (!is.null(controllers)) normalise_controllers(controllers)
    from_script <- if (!is.null(pipeline)) pipeline$controllers[, cols, drop = FALSE]
    all <- rbind(from_user, from_script, from_sacct)
    if (is.null(all) || nrow(all) == 0) {
        return(data.frame(controller = character(), cpus = numeric(),
                          memory_gb = numeric(), walltime_min = numeric(),
                          partition = character()))
    }
    all <- all[!duplicated(all$controller), , drop = FALSE]
    all[stats::complete.cases(all[, c("cpus", "memory_gb", "walltime_min")]), ,
        drop = FALSE]
}

normalise_controllers <- function(x) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    if (is.null(x$controller)) x$controller <- x$tier
    if (is.null(x$walltime_min)) x$walltime_min <- x$time_min
    if (is.null(x$partition)) x$partition <- NA_character_
    need <- c("controller", "cpus", "memory_gb", "walltime_min")
    missing <- need[vapply(need, function(n) is.null(x[[n]]), logical(1))]
    if (length(missing)) {
        cli::cli_abort(
            "{.arg controllers} needs column{?s} {.field {missing}} (see {.fn slurm_tiers})."
        )
    }
    data.frame(
        controller = as.character(x$controller),
        cpus = as.numeric(x$cpus),
        memory_gb = as.numeric(x$memory_gb),
        walltime_min = as.numeric(x$walltime_min),
        partition = as.character(x$partition),
        stringsAsFactors = FALSE
    )
}

is_gpu_partition <- function(partition) {
    !is.na(partition) & grepl("gpu", partition)
}

# One summary row for one target's jobs.
evaluate_target <- function(d, candidates, pipeline, memory_margin) {
    latest <- d[which.max(d$start), ]
    peak <- d[which.max(d$job_memory_gb), ]
    peak_memory <- peak$job_memory_gb
    duration <- max(d$duration_min)
    # CPU load is capped by each job's allocation, so a peak from a bigger
    # controller says nothing about what the target needs on this one: take it
    # from the jobs on the current controller. A saturated 2-CPU job samples a
    # hair over 200%; the 5% tolerance keeps that at 2 CPUs, not 3.
    on_current <- if (is.na(latest$controller)) rep(TRUE, nrow(d)) else
        !is.na(d$controller) & d$controller == latest$controller
    peak_core <- max(d$peak_core[on_current])
    required_cpus <- max(1, ceiling(peak_core / 100 - 0.05))

    fits <- function(cpus, memory_gb, walltime_min) {
        memory_gb >= peak_memory * memory_margin &
            cpus >= required_cpus &
            walltime_min >= duration
    }

    current <- latest$controller
    known <- !is.na(current) &&
        !anyNA(c(latest$cpus, latest$memory_gb, latest$walltime_min))
    pool <- candidates[is_gpu_partition(candidates$partition) ==
                           is_gpu_partition(latest$partition), , drop = FALSE]
    pool <- pool[fits(pool$cpus, pool$memory_gb, pool$walltime_min), ,
                 drop = FALSE]
    pool <- pool[order(pool$memory_gb, pool$cpus, pool$walltime_min), ,
                 drop = FALSE]

    if (!known) {
        status <- "unknown"
        recommended <- if (nrow(pool)) pool$controller[1] else NA_character_
    } else if (!fits(latest$cpus, latest$memory_gb, latest$walltime_min)) {
        status <- "underprovisioned"
        recommended <- if (nrow(pool)) pool$controller[1] else NA_character_
    } else {
        smaller <- pool[pool$controller != current &
                            pool$cpus <= latest$cpus &
                            pool$memory_gb <= latest$memory_gb &
                            pool$walltime_min <= latest$walltime_min &
                            (pool$cpus < latest$cpus |
                                 pool$memory_gb < latest$memory_gb |
                                 pool$walltime_min < latest$walltime_min), ,
                        drop = FALSE]
        if (nrow(smaller)) {
            status <- "overprovisioned"
            recommended <- smaller$controller[1]
        } else {
            status <- "ok"
            recommended <- current
        }
    }

    script_controller <- if (is.null(pipeline)) NA_character_ else
        pipeline$targets$controller[match(latest$target, pipeline$targets$target)]

    data.frame(
        target = latest$target,
        current_controller = if (is.na(current)) "unknown" else current,
        controller_source = latest$controller_source,
        script_controller = script_controller,
        cpus = latest$cpus,
        memory_gb = latest$memory_gb,
        walltime_min = latest$walltime_min,
        peak_memory_gb = round(peak_memory, 2),
        autometric_peak_gb = round(max(d$peak_memory_gb), 2),
        peak_cpu_pct = round(peak_core, 1),
        duration_min = round(duration, 1),
        n_jobs = nrow(d),
        peak_job_id = peak$slurm_job_id,
        peak_time = as.POSIXct(peak$peak_time, origin = "1970-01-01"),
        peak_job_state = peak$state,
        recommended_controller = recommended,
        status = status,
        stringsAsFactors = FALSE
    )
}

#' Print resource usage recommendations
#'
#' Prints a formatted summary of resource usage and recommendations for
#' targets, from [summarize_resource_usage()]. Useful for reviewing before
#' changing a target's `resources`.
#'
#' @inheritParams summarize_resource_usage
#' @param show_ok Logical, whether to show targets with status "ok". Default
#'   FALSE.
#' @param ... Further arguments to [summarize_resource_usage()], such as
#'   `since`, `until`, `job_ids` or `controllers`.
#'
#' @return Invisibly returns the summary data frame.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Print only targets needing adjustment, for one day's run
#' print_resource_recommendations(since = "2026-12-20")
#'
#' # Print all targets including those that are ok
#' print_resource_recommendations(show_ok = TRUE)
#' }
print_resource_recommendations <- function(path = NULL, targets_file = NULL,
                                           show_ok = FALSE, ...) {
    summary <- summarize_resource_usage(path, targets_file, ...)
    shown <- if (show_ok) summary else summary[summary$status != "ok", ]

    if (nrow(shown) == 0) {
        cat("All targets are appropriately provisioned.\n")
        return(invisible(summary))
    }

    cat("Resource Usage Recommendations\n")
    cat("==============================\n\n")

    for (i in seq_len(nrow(shown))) {
        row <- shown[i, ]
        status_icon <- switch(row$status,
            "underprovisioned" = "[!]",
            "overprovisioned" = "[>]",
            "unknown" = "[?]",
            "ok" = "[ok]"
        )
        cat(sprintf("%s %s\n", status_icon, row$target))
        cat(sprintf("    Ran on:      %s (%s CPUs, %s GB, %s min; from %s)\n",
                    row$current_controller, format(row$cpus),
                    format(row$memory_gb), format(row$walltime_min),
                    row$controller_source))
        if (!is.na(row$script_controller) &&
            row$script_controller != row$current_controller) {
            cat(sprintf("    Script now:  %s\n", row$script_controller))
        }
        cat(sprintf("    Recommended: %s\n", row$recommended_controller))
        cat(sprintf("    Usage: %.1f GB memory, %.0f%% CPU, %.1f min (%d jobs)\n",
                    row$peak_memory_gb, row$peak_cpu_pct, row$duration_min,
                    row$n_jobs))
        cat(sprintf("    Peak: job %s at %s%s\n", row$peak_job_id,
                    format(row$peak_time, "%Y-%m-%d %H:%M"),
                    if (is.na(row$peak_job_state)) "" else
                        paste0(" (", row$peak_job_state, ")")))
        if (row$status != "ok" && !is.na(row$recommended_controller)) {
            cat(sprintf("    -> run it on controller %s\n",
                        row$recommended_controller))
        }
        cat("\n")
    }

    cat("Legend: [!] underprovisioned, [>] overprovisioned, [?] unknown, [ok] appropriate\n")
    invisible(summary)
}

### globals
utils::globalVariables(c(
  "slurm_job_id", "time", "time_bin", "min_val", "max_val", "mean_val"
))
#' Create metric plot with max n min
#'
#' @param data Data frame with log data
#' @param metric Column name to plot
#' @param y_label Y-axis label
#' @param normalize_time Whether to normalize time axis
#' @import ggplot2
#' @importFrom dplyr mutate group_by ungroup summarise
#' @keywords internal
create_metric_plot <- function(data, metric, y_label, normalize_time = FALSE) {
  # Scale time axis
  if(normalize_time) {
    data <- data |>
      group_by(slurm_job_id) |>
      mutate(
        time = (time - min(time)) / (max(time) - min(time)) * 100
      ) |>
      ungroup()
  } else {
    data <- data |>
      mutate(time = time/60)  # Convert to minutes
  }
  
  # Calculate bin statistics
  stats <- data |>
    mutate(
      time_bin = cut(time, 
                    breaks = 100, 
                    labels = FALSE)
    ) |>
    group_by(time_bin) |>
    summarise(
      time = mean(time),
      mean_val = mean(.data[[metric]], na.rm = TRUE),
      min_val = min(.data[[metric]], na.rm = TRUE),
      max_val = max(.data[[metric]], na.rm = TRUE),
      .groups = "drop"
    )
  
  # Build plot
  ggplot(stats, aes(x = time)) +
    geom_ribbon(aes(ymin = min_val, 
                    ymax = max_val),
                fill = "#4B7BE5",
                alpha = 0.2) +
    geom_line(aes(y = mean_val),
              color = "#4B7BE5",
              linewidth = 1) +
    labs(x = if(normalize_time) "Time (%)" else "Time (minutes)",
         y = y_label) +
    theme_minimal() +
    theme(legend.position = "none")
}

### globals
utils::globalVariables(c(
  "slurm_job_id", "time", "time_bin", "min_val", "max_val",
  "mean_val", "phase", "completion_time", "resident", "cpu", "core",
  "walltime", "clean_phase_name", "target", "epoch", "start", "end"
))
#' Run Shiny app to explore autometric log data
#'
#' Launch an interactive Shiny application for visualizing and analyzing resource usage logs created by
#' the [autometric](https://wlandau.github.io/autometric/) package. The app provides plots and statistics
#' for memory usage, CPU utilization, and task completion times, and resource request suggestions.
#'
#' @inheritParams summarize_resource_usage
#'
#' @return A Shiny application object
#'
#' @details
#' The application provides:
#' * Interactive plots for memory, CPU usage and wall time analysis
#' * Resource usage statistics by job
#' * Analysis of usage patterns
#' * Controller recommendations based on observed resource requirements
#'
#' The recommendations panel shows the selected target's row of
#' [summarize_resource_usage()]: the controller it actually ran on (custom or
#' preset), that controller's resources, the job and time of its peak, and the
#' smallest controller in the pipeline that fits. Targets that run on the main
#' process have no log and do not appear.
#'
#' @examples
#' \dontrun{
#' explore_logs()
#' explore_logs("path/to/logs")
#' explore_logs("path/to/logs", targets_file = "path/to/_targets.R",
#'              since = "2026-12-20")
#' }
#'
#' @export
explore_logs <- function(path = NULL, targets_file = NULL, since = NULL,
                         until = NULL, job_ids = NULL) {
  # Load log data
  logs <- read_targets_logs(path, since = since, until = until,
                            job_ids = job_ids)

  # Per-target controller evaluation, the same as summarize_resource_usage()
  script <- resolve_targets_script(path, targets_file)
  usage <- summarize_logs(
    transform(logs, resident = resident * 1e6),
    script = script
  )

  # Add clean phase names as a column
  logs <- logs |>
    mutate(clean_phase_name = clean_phase_name(phase))
  
  # Get unique cleaned phase names
  phases <- sort(unique(logs$clean_phase_name))
  phases <- phases[phases != "__DEFAULT__"]
  
  # Add wall time
  logs <- logs |>
    group_by(slurm_job_id) |>
    mutate(walltime = time - min(time)) |>
    ungroup()
  
  # Define UI layout
  ui <- fluidPage(
    titlePanel("Resource Usage Explorer"),
    
    sidebarLayout(
      sidebarPanel(
        selectizeInput("phase", "Select Phase:",
                    choices = phases,
                    multiple = FALSE,
                    selected = phases[1]),
        
        hr(),
        
        sliderInput("time_window", "Time Window (minutes):",
                   min = 0, max = max(logs$time)/60,
                   value = c(0, max(logs$time)/60),
                   step = 1,
                   round = TRUE),
        
        checkboxInput("normalize_time", "Normalize Time Axis", value = FALSE),
        
        hr(),
        
        helpText("Select a phase to analyze resource usage patterns."),
        helpText("Use time window to focus on specific periods."),
        helpText("Normalize time to compare runs of different durations.")
      ),
      
      mainPanel(
        tabsetPanel(
          tabPanel("Memory Usage",
            plotOutput("memory_plot", height = "400px"),
            div(style = "margin-top: 20px",
              h4("Memory Statistics by Job"),
              tableOutput("memory_stats")
            )
          ),
          
          tabPanel("CPU Usage",
            plotOutput("cpu_plot", height = "400px"),
            div(style = "margin-top: 20px",
              h4("CPU Statistics by Job"),
              tableOutput("cpu_stats")
            )
          ),

          tabPanel("Wall Time",
            plotOutput("wall_plot", height = "400px"),
            div(style = "margin-top: 20px",
              h4("Wall Time Statistics by Job"),
              tableOutput("wall_stats")
            )
          ),
          
          tabPanel("Analysis",
            h4("Resource Usage Patterns"),
            verbatimTextOutput("analysis_text"),
            h4("Recommendations"),
            uiOutput("recommendations")  # Changed from verbatimTextOutput
            )
        )
      )
    )
  )
  
  # Define server logic
  server <- function(input, output, session) {
    # Filter data reactively
    filtered_data <- reactive({
      req(input$phase)
      
      logs |>
        filter(clean_phase_name == input$phase,
               time >= input$time_window[1] * 60,
               time <= input$time_window[2] * 60)
    })
    
    # Update time range slider
    observe({
      req(input$phase)
      phase_data <- logs[logs$clean_phase_name == input$phase,]
      max_time <- max(phase_data$time)/60
      
      updateSliderInput(session, "time_window",
                       min = 0, 
                       max = ceiling(max_time),
                       value = c(0, ceiling(max_time)))
    })
    
    # Memory plot
    output$memory_plot <- renderPlot({
      data <- filtered_data()
      if(nrow(data) == 0) return(NULL)
      
      create_metric_plot(data, 
                     "resident", 
                     "Memory Usage (GB)",
                     input$normalize_time) +
        scale_y_continuous(labels = function(x) x/1024)
    })
    
    # CPU plot
    output$cpu_plot <- renderPlot({
      data <- filtered_data()
      if(nrow(data) == 0) return(NULL)
      
      create_metric_plot(data, 
                     "core", 
                     "CPU load (% of one core)",
                     input$normalize_time)
    })

    # Wall time distribution plot
    output$wall_plot <- renderPlot({
      data <- filtered_data()
      if(nrow(data) == 0) {
        plot.new()
        title("No data available for wall time plot")
        return()
      }
      
      completion_times <- data |>
        group_by(slurm_job_id) |>
        summarise(completion_time = if(n() > 1) { diff(range(time, na.rm = TRUE))/60 } else { diff(range(time, na.rm = TRUE))/60 })
      
      if(nrow(completion_times) < 2) {
        plot.new()
        title(sprintf("Task completed in: %.1f minutes", completion_times$completion_time))
        return()
      }
      
      ggplot(completion_times, aes(x = completion_time)) +
        geom_histogram(aes(y = after_stat(density)), 
                      fill = "#4B7BE5", 
                      alpha = 0.6, 
                      bins = 30) +
        geom_density(color = "#3C5488", 
                    linewidth = 1) +
        labs(x = "Completion Time (minutes)", 
             y = "Density") +
        theme_minimal()
    })
    
    # Memory statistics
    output$memory_stats <- renderTable({
      data <- filtered_data()
      if(nrow(data) == 0) return(NULL)
      
      data |>
        group_by(slurm_job_id) |>
        summarise(
          "Min (GB)" = min(resident/1024) |> round(1),
          "Median (GB)" = median(resident/1024) |> round(1),
          "Max (GB)" = max(resident/1024) |> round(1),
          "95th Percentile (GB)" = quantile(resident/1024, 0.95) |> round(1),
          "Duration (min)" = diff(range(time))/60 |> round(1),
          .groups = "drop"
        )
    })
    
    # CPU statistics
    output$cpu_stats <- renderTable({
      data <- filtered_data()
      if(nrow(data) == 0) return(NULL)
      
      data |>
        group_by(slurm_job_id) |>
        summarise(
          "Median (%)" = median(core) |> round(1),
          "Max (%)" = max(core) |> round(1),
          "95th Percentile (%)" = quantile(core, 0.95) |> round(1),
          "High CPU Time (%)" = (sum(core > 90) / n() * 100) |> round(1),
          "Duration (min)" = diff(range(time))/60 |> round(1),
          .groups = "drop"
        )
    })

    # Wall time statistics
    output$wall_stats <- renderTable({
      data <- filtered_data()
      if(nrow(data) == 0) return(NULL)
      
      data |>
        group_by(slurm_job_id) |>
        summarise(
          "Duration (min)" = if (n() > 1) { diff(range(time, na.rm = TRUE))/60 |> round(1) } else { NA_real_ },
          "Peak Rate (min/min)" = if (n() > 1) { max(diff(walltime/60), na.rm = TRUE) |> round(2) } else { NA_real_ },
          "Average Rate (min/min)" = if (n() > 1) { mean(diff(walltime/60), na.rm = TRUE) |> round(2) } else { NA_real_ },
          .groups = "drop"
        )
    })
    
    # Analysis summary
    output$analysis_text <- renderText({
      data <- filtered_data()
      if(nrow(data) == 0) return("No data available for analysis")
      
      analysis <- data |>
        group_by(slurm_job_id) |>
        summarise(
          peak_mem_gb = max(resident)/1024,
          median_mem_gb = median(resident)/1024,
          peak_cpu = max(core),
          median_cpu = median(core),
          duration_min = diff(range(time))/60,
          .groups = "drop"
        )
      
      paste(
        sprintf("Phase: %s\n\n", input$phase),
        "Resource Usage Summary:\n",
        sprintf("Duration: %.1f minutes (avg)\n", mean(analysis$duration_min)),
        sprintf("Total jobs: %d\n\n", nrow(analysis)),
        "Memory Usage:\n",
        sprintf("Peak memory: %.1f GB\n", max(analysis$peak_mem_gb)),
        sprintf("Average memory: %.1f GB\n\n", mean(analysis$median_mem_gb)),
        "CPU Usage:\n",
        sprintf("Peak CPU: %.1f%% of one core\n", max(analysis$peak_cpu)),
        sprintf("Average CPU: %.1f%% of one core", mean(analysis$median_cpu))
      )
    })
    
# Resource recommendations: the target's row of summarize_resource_usage()
output$recommendations <- renderUI({
  row <- usage[usage$target == input$phase, , drop = FALSE]
  if (nrow(row) == 0) {
    return(tags$p("No data available for recommendations"))
  }
  spec <- function(cpus, memory_gb, walltime_min) {
    tags$ul(
      tags$li(sprintf("Memory: %s GB", format(memory_gb))),
      tags$li(sprintf("CPUs: %s", format(cpus))),
      tags$li(sprintf("Wall time: %s minutes", format(walltime_min)))
    )
  }

  current_ui <- tags$div(
    class = "p-3 mb-3 bg-light rounded",
    tags$h4("Current Controller", class = "text-primary mb-3"),
    tags$p(tags$strong("Ran on: "), row$current_controller,
           sprintf(" (from %s)", row$controller_source)),
    if (!is.na(row$script_controller) &&
        row$script_controller != row$current_controller) {
      tags$p(tags$strong("Script now assigns: "), row$script_controller)
    },
    tags$p(tags$strong("Specifications: ")),
    spec(row$cpus, row$memory_gb, row$walltime_min),
    tags$p(tags$strong("Peak Usage: ")),
    tags$ul(
      tags$li(sprintf("Memory: %.1f GB (job %s, %s%s)", row$peak_memory_gb,
                      row$peak_job_id, format(row$peak_time, "%Y-%m-%d %H:%M"),
                      if (is.na(row$peak_job_state)) "" else
                        paste0(", ", row$peak_job_state))),
      tags$li(sprintf("CPU: %.1f cores", row$peak_cpu_pct / 100)),
      tags$li(sprintf("Time: %.1f minutes", row$duration_min)),
      tags$li(sprintf("Jobs: %d", row$n_jobs))
    )
  )

  status_class <- switch(row$status,
    ok = "text-success", overprovisioned = "text-info",
    underprovisioned = "text-danger", "text-warning")
  recommended <- row$recommended_controller
  recommendation_ui <- tags$div(
    class = "p-3 mb-3 bg-light rounded",
    tags$h4("Recommendation", class = "text-info"),
    tags$p(tags$strong(class = status_class, sprintf("Status: %s", row$status))),
    if (row$status == "ok") {
      tags$p(class = "text-success",
             tags$strong("Current controller is appropriate"))
    } else if (is.na(recommended)) {
      tags$p("No controller in this pipeline fits the measured usage.")
    } else {
      tags$p(tags$strong(class = "text-warning", "Suggested Controller: "),
             tags$strong(class = "text-warning", recommended))
    }
  )

  tagList(
    tags$h3("Resource Usage Analysis", class = "mt-4"),
    tags$p(tags$strong("Phase: "), input$phase),
    current_ui,
    recommendation_ui
  )
})
  }
# Launch app
shinyApp(ui = ui, server = server)
}
