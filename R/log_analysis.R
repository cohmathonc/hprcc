#' Read and combine autometric logs from crew workers
#'
#' Reads the `crew-<jobid>.out` files that hprcc's crew workers write when
#' `options(hprcc.slurm_logs = TRUE)`, keeping only the
#' [autometric](https://wlandau.github.io/autometric/) lines. One file is one
#' SLURM job, i.e. one crew worker.
#'
#' A logs directory keeps every run until it is pruned (see
#' [prune_targets_logs()]), so an unfiltered read mixes months of runs and
#' earlier resource settings. Use `since`, `until` or `job_ids` to read one
#' run, or one period.
#'
#' @section Targets that run on the main process:
#' Only crew workers write these logs. A target with `deployment = "main"`
#' runs inside the `tar_make()` process itself, which crew does not monitor,
#' so it has **no autometric log** and never appears here or in
#' [summarize_resource_usage()]. To measure one, move it to a worker
#' (`deployment = "worker"`) for a run.
#'
#' @param path Path to the logs directory. Defaults to `_targets/logs` in the
#'   working directory.
#' @param pattern Regular expression for the log file names. Defaults to
#'   `"^crew-[0-9]+\\.out$"`.
#' @param units_cpu Units of the `core` and `cpu` columns, `"percentage"` or
#'   `"fraction"`. See [autometric::log_read()].
#' @param units_memory Units of the `resident` and `virtual` columns:
#'   `"megabytes"`, `"bytes"`, `"kilobytes"` or `"gigabytes"`.
#' @param units_time Units of the `time` column: `"seconds"`, `"minutes"`,
#'   `"hours"` or `"days"`.
#' @param hidden `TRUE` to include hidden files.
#' @param since,until Optional time window, as `POSIXct`, `Date` or a string
#'   such as `"2026-12-20 09:00"` (read in the session time zone). A log is kept
#'   when its **first** autometric sample falls in `[since, until]`, so a
#'   worker is never cut in half.
#' @param job_ids Optional SLURM job IDs to keep (character or numeric).
#'
#' @return A data frame with one row per autometric sample and the columns of
#'   [autometric::log_read()] (`version`, `phase`, `pid`, `name`, `status`,
#'   `time`, `core`, `cpu`, `resident`, `virtual`), plus:
#'   \describe{
#'     \item{file_name}{Source log file name.}
#'     \item{slurm_job_id}{SLURM job ID, from the `crew-<jobid>.out` name.}
#'     \item{timestamp}{Wall-clock time of the sample (`POSIXct`).}
#'   }
#'   `time` is relative to the first sample of the same file, as before;
#'   `timestamp` is absolute. Rows are ordered by `timestamp`.
#'
#'   `core` is CPU load relative to ONE core (200 = two cores busy); `cpu` is
#'   relative to every core on the node, so it depends on the node's size.
#' @export
#'
#' @examples
#' \dontrun{
#' logs <- read_targets_logs("_targets/logs")
#' # One day only
#' logs <- read_targets_logs("_targets/logs", since = "2026-12-20")
#' plot_targets_logs(logs, metric = "resident")
#' }
read_targets_logs <- function(path = NULL,
                              pattern = NULL,
                              units_cpu = "percentage",
                              units_memory = "megabytes",
                              units_time = "seconds",
                              hidden = FALSE,
                              since = NULL,
                              until = NULL,
                              job_ids = NULL) {
    units_cpu <- match.arg(units_cpu, c("percentage", "fraction"))
    units_memory <- match.arg(
        units_memory,
        c("megabytes", "bytes", "kilobytes", "gigabytes")
    )
    units_time <- match.arg(units_time, c("seconds", "minutes", "hours", "days"))
    since <- as_log_time(since, "since")
    until <- as_log_time(until, "until")

    path <- path %||% file.path("_targets", "logs")
    if (!dir.exists(path)) {
        cli::cli_abort("Directory not found: {.path {path}}")
    }

    files <- list_crew_logs(path, pattern = pattern, hidden = hidden)
    if (length(files) == 0) {
        cli::cli_abort("No crew log files found in {.path {path}}.")
    }
    if (!is.null(job_ids)) {
        files <- files[log_job_id(files) %in% as.character(job_ids)]
    }
    # A file last written before `since` cannot hold a worker that started
    # after it. mtime only ever moves forward (a scratch refresh `touch`es
    # files), so this can keep extra files but never drops a wanted one.
    if (!is.null(since) && length(files)) {
        files <- files[file.mtime(files) >= since]
    }
    if (length(files) == 0) {
        cli::cli_abort("No crew log files in {.path {path}} match the filters.")
    }

    logs <- parse_autometric_files(files)
    if (nrow(logs) == 0) {
        cli::cli_abort("No valid autometric data found in {.path {path}}.")
    }

    if (!is.null(since) || !is.null(until)) {
        start <- tapply(logs$timestamp, logs$file_name, min)
        lo <- if (is.null(since)) -Inf else as.numeric(since)
        hi <- if (is.null(until)) Inf else as.numeric(until)
        keep <- names(start)[start >= lo & start <= hi]
        logs <- logs[logs$file_name %in% keep, , drop = FALSE]
        if (nrow(logs) == 0) {
            cli::cli_abort(
                "No crew worker in {.path {path}} started inside the time window."
            )
        }
    }

    # Unit conversion, as autometric::log_read() does it. `time` is recentred
    # per file (one file per worker), which is what this function always
    # returned; `timestamp` keeps the absolute time.
    factor_cpu <- c(percentage = 1, fraction = 1 / 100)[[units_cpu]]
    factor_memory <- c(
        bytes = 1, kilobytes = 1e-3, megabytes = 1e-6, gigabytes = 1e-9
    )[[units_memory]]
    factor_time <- c(
        seconds = 1, minutes = 1 / 60, hours = 1 / 3600, days = 1 / 86400
    )[[units_time]]
    logs$core <- logs$core * factor_cpu
    logs$cpu <- logs$cpu * factor_cpu
    logs$resident <- logs$resident * factor_memory
    logs$virtual <- logs$virtual * factor_memory
    first <- stats::ave(logs$timestamp, logs$file_name, FUN = min)
    logs$time <- (logs$timestamp - first) * factor_time
    logs$timestamp <- as.POSIXct(logs$timestamp, origin = "1970-01-01")

    logs <- logs[order(logs$timestamp, logs$file_name), , drop = FALSE]
    rownames(logs) <- NULL
    logs[, c(
        "version", "phase", "pid", "name", "status", "time", "core", "cpu",
        "resident", "virtual", "file_name", "slurm_job_id", "timestamp"
    )]
}

#' Prune old autometric logs
#'
#' Deletes old crew worker logs (`crew-<jobid>.out`) from a targets logs
#' directory. Every crew worker writes one, so a busy pipeline accumulates
#' thousands; nothing else removes them.
#'
#' **It is a dry run unless `dry_run = FALSE`.** The default only lists what
#' would be deleted.
#'
#' A log is kept if ANY rule keeps it:
#' \describe{
#'   \item{keep_days}{Keep logs whose last autometric sample is newer than this
#'     many days. The age comes from the log's content, not its modification
#'     time, which a scratch-refresh `touch` resets. A log with no autometric
#'     data falls back to its modification time.}
#'   \item{keep_last_runs}{Keep the logs of the last N runs. A run is a
#'     `tar_make()` session that wrote `hprcc_settings_<jobid>.txt` (hprcc
#'     writes one when it is attached in a SLURM job with
#'     `hprcc.slurm_logs = TRUE`) and launched at least one worker. SLURM job IDs
#'     increase with submission time, so every worker log with a job ID at or
#'     above the Nth-latest run's ID is kept. A session that did not write a
#'     settings file (e.g. `tar_make()` outside SLURM) is not counted, and
#'     sessions started back to back with no worker between them count as one
#'     run; both only ever keep more.}
#' }
#'
#' Only `crew-<jobid>.out` files are touched; `hprcc_settings_*.txt` files and
#' anything else in the directory are left alone.
#'
#' @param path Path to the logs directory. Defaults to `_targets/logs`.
#' @param keep_days Number of days of logs to keep, or `NULL`.
#' @param keep_last_runs Number of most recent runs to keep, or `NULL`.
#' @param dry_run `TRUE` (the default) lists what would be deleted. Only an
#'   explicit `FALSE` deletes.
#'
#' @return Invisibly, a data frame with one row per worker log: `file`,
#'   `slurm_job_id`, `last_sample` (`POSIXct`), `size_mb` and `action`
#'   (`"keep"` or `"delete"`; `"deleted"` after a real run).
#' @export
#'
#' @examples
#' \dontrun{
#' # What would go? Nothing is deleted.
#' prune_targets_logs("_targets/logs", keep_days = 30, keep_last_runs = 3)
#'
#' # Delete
#' prune_targets_logs("_targets/logs", keep_days = 30, keep_last_runs = 3,
#'                    dry_run = FALSE)
#' }
prune_targets_logs <- function(path = NULL,
                               keep_days = NULL,
                               keep_last_runs = NULL,
                               dry_run = TRUE) {
    if (is.null(keep_days) && is.null(keep_last_runs)) {
        cli::cli_abort(
            "Give {.arg keep_days}, {.arg keep_last_runs}, or both."
        )
    }
    if (!is.null(keep_days) &&
        (!is.numeric(keep_days) || length(keep_days) != 1L ||
            is.na(keep_days) || keep_days < 0)) {
        cli::cli_abort("{.arg keep_days} must be one non-negative number.")
    }
    if (!is.null(keep_last_runs) &&
        (!is.numeric(keep_last_runs) || length(keep_last_runs) != 1L ||
            is.na(keep_last_runs) || keep_last_runs < 1)) {
        cli::cli_abort("{.arg keep_last_runs} must be one number >= 1.")
    }
    if (!is.logical(dry_run) || length(dry_run) != 1L || is.na(dry_run)) {
        cli::cli_abort("{.arg dry_run} must be TRUE or FALSE.")
    }

    path <- path %||% file.path("_targets", "logs")
    if (!dir.exists(path)) {
        cli::cli_abort("Directory not found: {.path {path}}")
    }
    files <- list_crew_logs(path)
    if (length(files) == 0) {
        cli::cli_inform("No crew logs in {.path {path}}; nothing to prune.")
        return(invisible(data.frame(
            file = character(), slurm_job_id = character(),
            last_sample = as.POSIXct(character()), size_mb = numeric(),
            action = character()
        )))
    }
    ids <- log_job_id(files)
    keep <- rep(FALSE, length(files))

    last_sample <- last_autometric_time(files)
    if (!is.null(keep_days)) {
        cutoff <- Sys.time() - keep_days * 86400
        keep <- keep | last_sample >= cutoff
    }
    if (!is.null(keep_last_runs)) {
        runs <- run_start_ids(path, worker_ids = ids)
        if (length(runs) == 0) {
            cli::cli_abort(c(
                "No runs found in {.path {path}}, so {.arg keep_last_runs} cannot be applied.",
                "i" = "Runs are identified by {.file hprcc_settings_<jobid>.txt}, written when hprcc is attached in a SLURM job with {.code hprcc.slurm_logs = TRUE}.",
                "i" = "Use {.arg keep_days} instead."
            ))
        }
        first_kept <- runs[max(1L, length(runs) - keep_last_runs + 1L)]
        keep <- keep | as.numeric(ids) >= first_kept
    }

    out <- data.frame(
        file = files,
        slurm_job_id = ids,
        last_sample = last_sample,
        size_mb = round(file.size(files) / 1e6, 3),
        action = ifelse(keep, "keep", "delete"),
        stringsAsFactors = FALSE
    )
    doomed <- out$action == "delete"
    mb <- round(sum(out$size_mb[doomed]), 1)

    if (isFALSE(dry_run) && any(doomed)) {
        removed <- file.remove(out$file[doomed])
        out$action[which(doomed)[removed]] <- "deleted"
        cli::cli_alert_success(
            "Deleted {sum(removed)} of {nrow(out)} crew log{?s} ({mb} MB) from {.path {path}}."
        )
        if (!all(removed)) {
            cli::cli_warn("{sum(!removed)} log{?s} could not be deleted.")
        }
    } else if (!any(doomed)) {
        cli::cli_inform("Nothing to prune: all {nrow(out)} crew log{?s} in {.path {path}} are kept.")
    } else {
        cli::cli_inform(c(
            "i" = "Dry run: would delete {sum(doomed)} of {nrow(out)} crew log{?s} ({mb} MB) in {.path {path}}.",
            " " = "Run again with {.code dry_run = FALSE} to delete them."
        ))
    }
    invisible(out)
}

#' Plot combined metrics from multiple log files
#'
#' @param logs Data frame returned by read_targets_logs()
#' @param metric Character string with the name of metric to plot
#' @param job_ids Optional character vector of SLURM job IDs to include
#' @param ... Additional arguments passed to autometric::log_plot()
#'
#' @return A base plot of the metric over time, colored by SLURM job ID
#' @export
#'
#' @examples
#' \dontrun{
#' logs <- read_targets_logs()
#' plot_targets_logs(logs, metric = "resident")
#' }
#' @importFrom grDevices rainbow
#' @importFrom graphics legend lines plot.new title
#' @importFrom stats median quantile
plot_targets_logs <- function(logs, metric = "resident", job_ids = NULL, ...) {

  if (!is.null(job_ids)) {
    logs <- logs[logs$slurm_job_id %in% job_ids, ]
  }

  if (nrow(logs) == 0) {
    stop("No log data to plot")
  }

  # Create base plot
  plot(logs$time, logs[[metric]],
       type = "n",
       xlab = "Time",
       ylab = metric,
       ...)

  # Plot each job with different color
  job_colors <- rainbow(length(unique(logs$slurm_job_id)))
  for (i in seq_along(unique(logs$slurm_job_id))) {
    job_id <- unique(logs$slurm_job_id)[i]
    job_data <- logs[logs$slurm_job_id == job_id, ]
    lines(job_data$time, job_data[[metric]],
          col = job_colors[i])
  }

  # Add legend
  legend("topright",
         legend = unique(logs$slurm_job_id),
         col = job_colors,
         lty = 1,
         title = "SLURM Job ID")
}

# Internal helpers -------------------------------------------------------------

`%||%` <- function(x, y) if (is.null(x)) y else x

list_crew_logs <- function(path, pattern = NULL, hidden = FALSE) {
    list.files(
        path = path,
        pattern = pattern %||% "^crew-[0-9]+\\.out$",
        full.names = TRUE,
        recursive = FALSE,
        all.files = hidden,
        include.dirs = FALSE,
        no.. = TRUE
    )
}

# SLURM job ID from crew-<jobid>.out. A file name that does not match (custom
# `pattern`) is returned unchanged, as read_targets_logs() always did.
log_job_id <- function(files) {
    sub("^crew-([0-9]+)\\.out$", "\\1", basename(files))
}

# NULL, POSIXct, Date or a string -> POSIXct (or NULL). Fails loudly on a
# string it cannot read rather than silently ignoring the filter.
as_log_time <- function(x, arg) {
    if (is.null(x)) return(NULL)
    if (length(x) != 1L || is.na(x)) {
        cli::cli_abort("{.arg {arg}} must be a single time.")
    }
    if (inherits(x, "POSIXct")) return(x)
    if (inherits(x, "Date")) return(as.POSIXct(format(x)))
    if (is.character(x)) {
        out <- tryCatch(
            as.POSIXct(x, tryFormats = c(
                "%Y-%m-%d %H:%M:%OS", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %H:%M",
                "%Y-%m-%dT%H:%M", "%Y-%m-%d"
            )),
            error = function(e) NA
        )
        if (!is.na(out)) return(out)
    }
    cli::cli_abort(
        "{.arg {arg}} must be a POSIXct, a Date, or a string like {.val 2026-12-20 09:00}; got {.val {format(x)}}."
    )
}

# Extract the autometric records from log text, as autometric does
# (autometric:::log_read_lines), but keep only lines that carry both markers: a
# worker killed mid-write can leave a truncated last line, which would otherwise
# fail the whole file.
autometric_records <- function(lines) {
    lines <- lines[grepl("__AUTOMETRIC__", lines, fixed = TRUE, useBytes = TRUE)]
    lines <- lines[grepl("__AUTOMETRIC__\\|.*\\|__AUTOMETRIC__", lines,
                         useBytes = TRUE)]
    gsub(".*__AUTOMETRIC__\\|(.*)\\|__AUTOMETRIC__.*", "\\1", lines,
         useBytes = TRUE)
}

# Read many crew logs into one data frame of raw autometric values: bytes,
# percentages and epoch seconds in `timestamp`. Parsed in a single pass over
# all records, which is much faster than autometric::log_read() per file.
parse_autometric_files <- function(files) {
    records <- lapply(files, function(f) {
        lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) character())
        autometric_records(lines)
    })
    n <- lengths(records)
    records <- unlist(records, use.names = FALSE)
    empty <- data.frame(
        version = character(), phase = character(), pid = integer(),
        name = character(), status = integer(), time = numeric(),
        core = numeric(), cpu = numeric(), resident = numeric(),
        virtual = numeric(), file_name = character(),
        slurm_job_id = character(), timestamp = numeric()
    )
    if (length(records) == 0) return(empty)

    fields <- strsplit(records, "|", fixed = TRUE)
    ok <- lengths(fields) == 10L
    file_of <- rep(basename(files), n)[ok]
    m <- matrix(unlist(fields[ok], use.names = FALSE), ncol = 10L, byrow = TRUE)
    if (nrow(m) == 0) return(empty)
    num <- function(i) suppressWarnings(as.numeric(m[, i]))
    data.frame(
        version = m[, 1],
        phase = m[, 10],
        pid = suppressWarnings(as.integer(m[, 2])),
        name = m[, 3],
        status = suppressWarnings(as.integer(m[, 4])),
        time = num(5),
        core = num(6),
        cpu = num(7),
        resident = num(8),
        virtual = num(9),
        file_name = file_of,
        slurm_job_id = log_job_id(file_of),
        timestamp = num(5),
        stringsAsFactors = FALSE
    )
}

# Time of the last autometric sample in each file (POSIXct); falls back to the
# file's modification time when it has none.
last_autometric_time <- function(files) {
    out <- vapply(files, function(f) {
        rec <- autometric_records(
            tryCatch(readLines(f, warn = FALSE), error = function(e) character())
        )
        if (length(rec) == 0) return(NA_real_)
        t <- suppressWarnings(as.numeric(
            vapply(strsplit(rec, "|", fixed = TRUE),
                   function(x) if (length(x) >= 5) x[[5]] else NA_character_,
                   character(1))
        ))
        if (all(is.na(t))) NA_real_ else max(t, na.rm = TRUE)
    }, numeric(1), USE.NAMES = FALSE)
    miss <- is.na(out)
    out[miss] <- as.numeric(file.mtime(files[miss]))
    as.POSIXct(out, origin = "1970-01-01")
}

# Job IDs of the runs (main tar_make sessions) in a logs directory, ascending.
# A run is an hprcc_settings_<jobid>.txt whose job ID is followed by at least
# one worker log before the next settings file, so an interactive session that
# attached hprcc but launched nothing is not counted. Two sessions submitted
# back to back (a scRNA-seq and a viz run) then count as one, the later; that
# errs towards keeping logs, never towards deleting them.
run_start_ids <- function(path, worker_ids) {
    settings <- list.files(path, pattern = "^hprcc_settings_[0-9]+\\.txt$")
    if (length(settings) == 0) return(numeric())
    starts <- sort(unique(as.numeric(
        sub("^hprcc_settings_([0-9]+)\\.txt$", "\\1", settings)
    )))
    workers <- suppressWarnings(as.numeric(worker_ids))
    workers <- workers[!is.na(workers)]
    nxt <- c(starts[-1], Inf)
    launched <- vapply(seq_along(starts), function(i) {
        any(workers > starts[i] & workers < nxt[i])
    }, logical(1))
    starts[launched]
}
