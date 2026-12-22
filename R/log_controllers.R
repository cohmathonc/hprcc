# Which controller each logged target ran on, and that controller's real
# resources, for summarize_resource_usage() (#52).
#
# Two sources, used in this order:
#
# 1. SLURM accounting (sacct) for the worker's own job. crew.cluster names each
#    worker job `crew-worker-<controller>-<8 hex>`, and sacct records the CPUs,
#    memory and time limit the job was actually given. This is what ran, even
#    if the targets script has changed since. The crew-<jobid>.out log itself
#    carries no controller name (autometric's `name` field is crew's log id),
#    so the job name is the most direct record there is.
# 2. The targets script, through targets::tar_manifest(), for jobs sacct no
#    longer knows (purged accounting, or off-cluster). This is what the script
#    says NOW, so it is the fallback, and every row says which source it used.

#' Resolve the targets script for the log summaries
#'
#' @param path Logs directory, or NULL for `_targets/logs`.
#' @param targets_file Explicit script path, or NULL to look for one.
#' @return An absolute path, or NULL when none is given and none is found.
#' @keywords internal
#' @noRd
resolve_targets_script <- function(path, targets_file) {
    if (!is.null(targets_file)) {
        if (!file.exists(targets_file)) {
            cli::cli_abort("Targets script not found: {.path {targets_file}}")
        }
        return(normalizePath(targets_file))
    }
    # Logs live in <store>/logs and a default store sits next to the script.
    # Without a path, the project in the working directory: its configured
    # script (_targets.yaml), else _targets.R.
    candidate <- if (is.null(path)) {
        targets::tar_config_get("script")
    } else {
        file.path(path, "..", "..", "_targets.R")
    }
    if (file.exists(candidate)) normalizePath(candidate) else NULL
}

#' Controllers a targets pipeline defines, and which one each target uses
#'
#' Runs [targets::tar_manifest()] on the script in a fresh R process, in the
#' script's own directory, so sourced tier files and relative paths resolve as
#' they do under `tar_make()`. The controller is read from what targets
#' resolved (`resources$crew$controller`), not from the source text, so it is
#' right for variables whose name differs from the controller's
#' (`small <- add_controller("small_interim", ...)`), for tiers defined in a
#' sourced file, and for targets that take the `tar_option_set(resources = )`
#' default.
#'
#' @param script Path to the targets script.
#' @return A list with `targets` (data frame: `target`, `controller`,
#'   `deployment`), `controllers` (data frame: `controller`, `cpus`,
#'   `memory_gb`, `walltime_min`, `partition`) and `default_controller`.
#' @keywords internal
#' @noRd
script_controllers <- function(script) {
    script <- normalizePath(script, mustWork = TRUE)
    out <- tryCatch(
        callr::r(
            manifest_in_subprocess,
            args = list(dir = dirname(script), script = basename(script)),
            show = FALSE
        ),
        error = function(e) {
            msg <- conditionMessage(e)
            if (!is.null(e$parent)) msg <- conditionMessage(e$parent)
            cli::cli_abort(c(
                "Could not read the targets in {.path {script}}.",
                "x" = msg,
                "i" = "Check that {.code targets::tar_manifest(script = {.val {basename(script)}})} works in {.path {dirname(script)}}."
            ), call = NULL)
        }
    )
    out
}

# Runs in the callr subprocess, so it must not call hprcc internals: the
# subprocess has only the packages the script itself loads.
manifest_in_subprocess <- function(dir, script) {
    setwd(dir)
    manifest <- targets::tar_manifest(
        fields = c("name", "resources", "deployment"),
        script = script,
        callr_function = NULL
    )
    group <- targets::tar_option_get("controller")
    ctrls <- if (is.null(group)) {
        list()
    } else if (!is.null(group$controllers)) {
        group$controllers
    } else {
        stats::setNames(list(group), group$launcher$name)
    }
    field <- function(ctrl, name) {
        value <- tryCatch(ctrl$launcher$options_cluster[[name]],
                          error = function(e) NULL)
        if (is.null(value) || length(value) == 0) NA else value
    }
    controllers <- data.frame(
        controller = names(ctrls),
        cpus = vapply(ctrls, function(x) as.numeric(field(x, "cpus_per_task")),
                      numeric(1)),
        memory_gb = vapply(ctrls, function(x)
            as.numeric(field(x, "memory_gigabytes_required")), numeric(1)),
        walltime_min = vapply(ctrls, function(x)
            as.numeric(field(x, "time_minutes")), numeric(1)),
        partition = vapply(ctrls, function(x)
            paste(field(x, "partition"), collapse = ","), character(1)),
        row.names = NULL,
        stringsAsFactors = FALSE
    )
    # A target whose resources name no crew controller runs on the
    # tar_option_set(resources = ) default, and without one on the group's
    # first controller, which is what crew picks.
    default <- targets::tar_option_get("resources")$crew$controller
    if (is.null(default) && length(ctrls)) default <- names(ctrls)[[1]]
    if (is.null(default)) default <- NA_character_
    controller <- vapply(manifest$resources, function(r) {
        x <- r$crew$controller
        if (is.null(x)) NA_character_ else as.character(x)
    }, character(1))
    controller[is.na(controller)] <- default
    list(
        targets = data.frame(
            target = manifest$name,
            controller = controller,
            deployment = manifest$deployment,
            stringsAsFactors = FALSE
        ),
        controllers = controllers,
        default_controller = default
    )
}

#' The SLURM record of each crew worker job
#'
#' @param job_ids SLURM job IDs of the worker logs.
#' @param from,to `POSIXct` range the jobs ran in; sacct is asked for this
#'   window (padded by a day, which also absorbs any time zone difference
#'   between this R session and the SLURM host) and the result is matched by
#'   job ID. A window query takes about a second where a query by job ID takes
#'   minutes for thousands of jobs.
#' @return A data frame (`slurm_job_id`, `job_name`, `controller`, `state`,
#'   `cpus`, `memory_gb`, `walltime_min`, `partition`, `maxrss_gb`), or NULL
#'   when sacct is unavailable.
#' @keywords internal
#' @noRd
sacct_worker_jobs <- function(job_ids, from, to) {
    if (!nzchar(Sys.which("sacct"))) return(NULL)
    fmt <- function(x) format(x, "%Y-%m-%dT%H:%M:%S")
    end <- min(to + 86400, Sys.time())
    lines <- tryCatch(
        suppressWarnings(system2(
            "sacct",
            c("-P", "-n", "-S", fmt(from - 86400), "-E", fmt(end),
              paste0("--format=", SACCT_FIELDS)),
            stdout = TRUE, stderr = FALSE
        )),
        error = function(e) NULL
    )
    if (is.null(lines) || !is.null(attr(lines, "status"))) return(NULL)
    jobs <- parse_sacct_workers(lines)
    jobs[jobs$slurm_job_id %in% as.character(job_ids), , drop = FALSE]
}

SACCT_FIELDS <- "JobIDRaw,JobName,State,AllocCPUS,ReqMem,TimelimitRaw,Partition,MaxRSS"

# Parse `sacct -P -n --format=<SACCT_FIELDS>` output: one row per crew worker
# job, with MaxRSS (the whole job's memory, child processes included) taken
# from its steps. Kept separate from the system call so it can be tested on
# real sacct lines.
parse_sacct_workers <- function(lines) {
    fields <- strsplit(lines[nzchar(lines)], "|", fixed = TRUE)
    fields <- fields[lengths(fields) >= 6L]
    empty <- data.frame(
        slurm_job_id = character(), job_name = character(),
        controller = character(), state = character(), cpus = numeric(),
        memory_gb = numeric(), walltime_min = numeric(),
        partition = character(), maxrss_gb = numeric(),
        stringsAsFactors = FALSE
    )
    if (length(fields) == 0) return(empty)
    col <- function(i) vapply(fields, function(f)
        if (length(f) >= i) f[[i]] else NA_character_, character(1))
    id <- col(1)
    step <- grepl(".", id, fixed = TRUE)
    rss <- parse_slurm_size_gb(col(8))
    job_rss <- tapply(rss[step], sub("\\..*", "", id[step]), function(x)
        if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE))

    cpus <- suppressWarnings(as.numeric(col(4)))
    out <- data.frame(
        slurm_job_id = id,
        job_name = col(2),
        controller = worker_controller(col(2)),
        state = sub(" .*", "", col(3)),
        cpus = cpus,
        memory_gb = parse_reqmem_gb(col(5), cpus),
        walltime_min = suppressWarnings(as.numeric(col(6))),
        partition = col(7),
        stringsAsFactors = FALSE
    )[!step, , drop = FALSE]
    out$maxrss_gb <- unname(job_rss[out$slurm_job_id])
    out <- out[!is.na(out$controller), , drop = FALSE]
    rownames(out) <- NULL
    out
}

# crew.cluster names a worker job `crew-worker-<controller>-<8 hex>`
# (nanonext::random(4)). NA for anything else.
worker_controller <- function(job_name) {
    pattern <- "^crew-worker-(.+)-[0-9a-f]{8}$"
    ifelse(grepl(pattern, job_name), sub(pattern, "\\1", job_name), NA_character_)
}

# A SLURM size such as "24932508K", "4000M", "120G" in GiB. A bare number is
# bytes for MaxRSS (SLURM prints "0" for an empty step).
parse_slurm_size_gb <- function(x, bare = "bytes") {
    m <- regmatches(x, regexec("^([0-9.]+)([KMGT]?)$", x))
    vapply(m, function(p) {
        if (length(p) != 3) return(NA_real_)
        unit <- if (nzchar(p[3])) p[3] else bare
        as.numeric(p[2]) * c(bytes = 1 / 1024^3, K = 1 / 1024^2,
                             M = 1 / 1024, G = 1, T = 1024)[[unit]]
    }, numeric(1))
}

# sacct ReqMem, e.g. "120G", "4000M", "20Gn" (per node) or "4Gc" (per CPU), in
# GiB. A bare number is megabytes.
parse_reqmem_gb <- function(x, cpus) {
    per_cpu <- grepl("c$", x)
    gb <- parse_slurm_size_gb(sub("[nc]$", "", x), bare = "M")
    ifelse(per_cpu, gb * cpus, gb)
}
