# Configurations for {crew.cluster} controllers
# On the COH HPRCC

#-----------------------------------------------------------------------------

#' Package Options for hprcc
#'
#' The **hprcc** package has a number of settings that can be configured
#' via [options()][base::options] or environment variables, providing
#' the flexibility to use it with any containerized environment supporting
#' R and [targets][targets::targets-package] (>=1.9.1).
#'
#' Options can be set by calling [options()][base::options] _before_ loading the **hprcc** package in
#' `_targets.R`. Option settings take precedence over environment variables, where
#' indicated below. If no `options` are set, the default configuration
#' runs the [RStudio for Bioconductor](http://hprcc.coh.org/user-guide/rbioc/) container.
#'
#' @section Options:
#' \describe{
#'   \item{hprcc.slurm_logs}{logical. Enable SLURM job & [autometric](https://wlandau.github.io/autometric/index.html)
#'         logging. If `TRUE`, logs are saved to `logs/` in [targets::tar_path_store()]. Logs capture the `stderr`
#'         and `stdout` of each SLURM job, and can be parsed by [autometric::log_read()]. \cr
#'         Default: `FALSE`.}
#'   \item{hprcc.slurm_verbose}{logical. Show SLURM messages in the console. \cr
#'         Default: `FALSE`}
#'   \item{hprcc.slurm_jobs}{logical. Write SLURM submission scripts to `jobs/ in `[targets::tar_path_store()]; use the
#'         default of `$TMPDIR` if `FALSE`. \cr
#'         Default: `FALSE`}
#'   \item{hprcc.slurm_account}{character. SLURM account for job submission. \cr
#'         Default: `$USER`}
#'   \item{hprcc.r_libs_user}{Path to user R libraries. \cr
#'         Environment: `$R_LIBS_USER` \cr
#'         Default: `"~/R/x86_64-pc-linux-gnu-library/%V"`}
#'   \item{hprcc.r_libs_site}{Site-specific library path. \cr
#'         Environment: `$R_LIBS_SITE` \cr
#'         Apollo default: `"/opt/singularity-images/rbioc/rlibs/bioc-$BIOCONDUCTOR_VERSION"` \cr
#'         Gemini default: `"/packages/singularity/shared_cache/rbioc/rlibs/bioc-$BIOCONDUCTOR_VERSION"`}
#'   \item{hprcc.singularity_bin}{Path to the Singularity binary. \cr
#'         Environment: `$SINGULARITY_BIN` \cr
#'         Apollo default: `"/opt/singularity/3.7.0/bin/singularity"` \cr
#'         Gemini default: `"/packages/easy-build/software/singularity/3.7.0/bin/singularity"`}
#'   \item{hprcc.singularity_container}{Path to the Singularity image. \cr
#'         Environment: `$SINGULARITY_CONTAINER` \cr
#'         Apollo default: `"/opt/singularity-images/rbioc/vscode-rbioc_$BIOCONDUCTOR_VERSION.sif"` \cr
#'         Gemini default: `"/packages/singularity/shared_cache/rbioc/vscode-rbioc_$BIOCONDUCTOR_VERSION.sif"`}
#'   \item{hprcc.bind_dirs}{Directories to bind in the Singularity container. \cr
#'         Environment: `$SINGULARITY_BIND` \cr
#'         Apollo default: `"/labs,/opt,/ref_genome,/run"` \cr
#'         Gemini default: `"/packages,/run,/ref_genomes,/scratch"`}
#'   \item{hprcc.default_partition}{Default SLURM partition. Automatically detected using \code{"scontrol show partition"}. \cr
#'         Default: Dynamically retrieved default partition from SLURM configuration.}
#' }
#'
#' @keywords package
#' @seealso \code{\link{add_controller}} for creating SLURM job controllers
#' @name package-options
#' @aliases hprcc-package
NULL

# Env for storing package settings
HPRCC <- new.env(parent = environment())

#' Determine Cluster Based on Hostname
#'
#' Retrieves the name of the COH HPRCC cluster by matching the system's hostname
#' against known patterns. It supports 'apollo' and 'gemini' clusters.
#'
#' @return A character string: either "apollo" or "gemini".
#' @export
#' @examples
#' if (interactive()) {
#'     get_cluster()
#' }
#' @note This function will throw an error if the hostname does not match any known cluster pattern.
get_cluster <- function() {
    hostname <- as.character(Sys.info()["nodename"])
    if (grepl("ppxhpc", hostname)) {
        return("apollo")
    } else if (grepl("^g-[a-z]-[0-9]-[0-9]-[0-9]{2}|^gemini", hostname)) {
        return("gemini")
    } else {
        warning("Unknown cluster")
        return(NULL)
    }
}

#' Set Up a Controller for SLURM Jobs on COH Clusters
#'
#' Configures and initializes a [controller][crew.cluster::crew_controller_slurm]
#' for managing SLURM jobs on City of Hope clusters using the [crew.cluster][crew.cluster::crew.cluster-package]
#' package to facilitate job execution, managing resources such as CPU, memory, walltime, and
#' writing SLURM logs and scripts.
#'
#' @param name A unique identifier for the controller.
#' @param slurm_cpus Number of CPU cores allocated to each task.
#' @param slurm_mem_gigabytes Memory allocated to each task, in gigabytes.
#' @param slurm_walltime_minutes Maximum allowed execution time per task, in minutes. Defaults to 720 (12 hours).
#' @param slurm_workers Total number of parallel tasks the controller can handle. Defaults to 350.
#' @param slurm_partition SLURM partition for job submission. Default set by cluster.
#' @param tasks_max Number of targets a single worker will run before exiting.
#'   Defaults to `1L`: one task per worker, so each target gets a fresh R process
#'   sized for it and `slurm_walltime_minutes` means what it says - a per-task
#'   limit.
#' @param crashes_max Times a crashed worker is retried before the target
#'   errors. Defaults to `2L`, not `crew`'s `5L`: crew changes no resources
#'   between attempts, so a retry only helps a transient SLURM or network blip,
#'   and against a deterministic failure such as OOM every retry is a wasted
#'   allocation (#38).
#'
#'   This was previously unset, taking `crew`'s default of `Inf`, which meant a
#'   worker kept accepting targets until it idled out or SLURM killed it at the
#'   walltime. That silently discarded work: a worker would finish target A, start
#'   target B, and be killed mid-B, so B's hours were lost and it had to be redone
#'   on a later worker. Observed in a scRNA-seq pipeline where all 6 workers on a
#'   long-running SCTransform step ended `FAILED` rather than `COMPLETED`, each
#'   part-way through a second task.
#'
#'   Raise it only for many short targets, where process startup dominates and no
#'   single target comes close to the walltime. A worker with `tasks_max > 1`
#'   gets a `seconds_wall` guard by default, so it cannot start a target late
#'   enough to be killed by the walltime (see `seconds_wall`).
#' @param seconds_idle Seconds a worker waits for a target before exiting.
#'   Defaults to `30L`. It matters most with `tasks_max > 1`; with one task per
#'   worker it only bounds how long a worker that got no target lingers.
#' @param seconds_wall Soft wall time in seconds: after this, a worker takes no
#'   new targets. `NULL` (the default) means `Inf` when `tasks_max = 1`, and a
#'   third of the walltime when `tasks_max > 1`. The soft wall is checked when a
#'   target arrives, and that target still runs, so a worker can outlive it by
#'   two targets plus `seconds_idle`. A third of the walltime therefore keeps any
#'   target shorter than about a third of the walltime clear of SLURM's kill
#'   (#45).
#' See [package options][package-options] for defaults.
#'
#' @details
#' `create_controller` streamlines SLURM job setup on COH clusters using
#' Singularity containers for consistent computing environments. Singularity containers
#' package software and dependencies, ensuring that jobs run reliably across both
#' clusters. This approach aids in computational reproducibility and
#' solves environment inconsistencies between Apollo and Gemini.
#'
#' The function allows customization of SLURM job parameters, including CPUs, memory,
#' and walltime, while managing SLURM logs and script directories. It abstracts cluster-specific
#' configurations, making it easier to run jobs without detailed knowledge of the underlying
#' cluster setup. This functionality is especially useful in environments with varying
#' resource paths and setups, simplifying job execution across the two platforms.
#'
#' @return A `crew_controller` object, ready to manage SLURM job submissions and monitoring.
#' @keywords internal
#' @examples
#' \dontrun{
#'  # Basic controller with minimal resources
#'  ctrl <- create_controller("test",
#'                         slurm_cpus = 2,
#'                         slurm_mem_gigabytes = 8)
#' }
#' # GPU configuration on Gemini
#' \dontrun{
#'  if (get_cluster() == "gemini") {
#'       gpu_ctrl <- create_controller("gpu_job",
#'                               slurm_cpus = 4,
#'                               slurm_mem_gigabytes = 60,
#'                               slurm_partition = "gpu-a100")
#'  }
#' }
#' @importFrom glue glue
#' @importFrom here here
#' @importFrom crew.cluster crew_controller_slurm
#' @seealso \code{\link[crew.cluster]{crew_controller_slurm}} for more on SLURM controllers.
create_controller <- function(
    name,
    slurm_cpus,
    slurm_mem_gigabytes,
    slurm_walltime_minutes = 720L,
    slurm_workers = 350L,
    slurm_partition = default_partition(),
    tasks_max = 1L,
    crashes_max = 2L,
    seconds_idle = 30L,
    seconds_wall = NULL
) {
    seconds_wall <- pooled_seconds_wall(
        seconds_wall, tasks_max, slurm_walltime_minutes
    )
    # GPU check
    if (grepl("gpu", slurm_partition)) {
        if (get_cluster() != "gemini") {
            stop("GPU jobs are only supported on the Gemini cluster.")
        }
        if (slurm_cpus > 8L) {
            stop(
                "For GPU partitions, the number of CPUs must be less than or equal to 8."
            )
        }
        gpu_req <- glue::glue("#SBATCH --gres gpu:1 \n#SBATCH --ntasks=1 \n")
    } else {
        gpu_req <- NULL
    }

    script_lines <- glue::glue(
        "{if (!is.null(gpu_req) && nzchar(gpu_req)) gpu_req else '\n'} ",
        "{HPRCC$slurm_account}\n",
        "cd {getwd()} \n",
        "{HPRCC$singularity_bin} exec {HPRCC$r_libs_user} \\
--env R_LIBS={HPRCC$r_libs_site}:/usr/local/lib/R/site-library:/usr/local/lib/R/library \\
--env R_LIBS_SITE={HPRCC$r_libs_site} \\
--env R_PARALLELLY_AVAILABLECORES_METHODS=Slurm \\
--env HPRCC_TARGETS_STORE_BASE={HPRCC$store_base} \\
-B {HPRCC$singularity_bind_dirs} \\
{HPRCC$singularity_container} \\"
    )

    slurm_options <- crew.cluster::crew_options_slurm(
        script_directory = HPRCC$slurm_jobs_dir,
        script_lines = script_lines,
        cpus_per_task = slurm_cpus,
        memory_gigabytes_required = slurm_mem_gigabytes,
        time_minutes = slurm_walltime_minutes,
        partition = slurm_partition,
        log_output = HPRCC$log_output,
        log_error = HPRCC$log_output,
        verbose = HPRCC$verbose_slurm
    )

    crew.cluster::crew_controller_slurm(
        name = name,
        workers = slurm_workers,
        seconds_idle = seconds_idle,
        seconds_wall = seconds_wall,
        garbage_collection = TRUE,
        tasks_max = tasks_max,
        crashes_max = crashes_max,
        options_cluster = slurm_options,
        options_metrics = crew::crew_options_metrics(
            path = "/dev/stdout",
            seconds_interval = 1L
        )
    )
}


#' Add a Custom Controller, or Override a Preset Tier
#'
#' Builds a SLURM controller and adds it to the
#' [crew controller group][crew::crew_controller_group] that **hprcc** sets up,
#' or, with `replace = TRUE`, swaps out an existing one such as a preset tier.
#'
#' The preset tiers ([SLURM-Resource-Configurations]) are a convenience, not a
#' catalogue. Use a preset when it fits. When a target needs something the
#' presets don't offer, such as more hours, a different CPU/memory shape, or many
#' short targets per worker, build a controller for it here rather than stretching
#' a preset (#45).
#'
#' @param name Controller name. Use it in a target with
#'   `resources = tar_resources(crew = tar_resources_crew(controller = name))`,
#'   or with the `tar_resources` object this function returns.
#' @param slurm_cpus CPUs per worker. Required for a new controller.
#' @param slurm_mem_gigabytes Memory per worker, in GB. Required for a new
#'   controller.
#' @param slurm_walltime_minutes Walltime per worker, in minutes. Defaults to
#'   720 (12 hours) for a new controller. Size it from your targets' measured
#'   runtimes (for example `targets::tar_meta(fields = seconds)`): SLURM reserves
#'   the whole walltime for every worker.
#' @param slurm_workers Maximum number of workers this controller runs at once.
#'   Defaults to `350L`. Lower it to limit how many SLURM jobs one controller
#'   submits in a burst (#36). With `tasks_max > 1`, it is also what makes
#'   workers share targets: crew launches one worker per waiting target, up to
#'   this cap.
#' @param slurm_partition SLURM partition. Defaults to the cluster's default
#'   partition. See [package options][package-options].
#' @param tasks_max Number of targets a worker runs before exiting. Defaults to
#'   `1L`: a fresh R process per target, and the walltime is a per-target limit.
#'   With crew's own default of `Inf`, a worker kept accepting targets until it
#'   idled out or SLURM killed it at the walltime, so a long second target could
#'   be killed part-way through. Raise it only for many short targets. A pooled
#'   worker gets a `seconds_wall` guard (see [create_controller()]).
#' @param crashes_max Times a crashed worker is retried. Defaults to `2L`.
#' @param seconds_idle Seconds a worker waits for a target before exiting.
#'   Defaults to `30L`; it matters most with `tasks_max > 1`.
#' @param seconds_wall Soft wall time in seconds, after which a worker takes no
#'   new targets. Defaults to `Inf` with `tasks_max = 1`, and a third of the
#'   walltime with `tasks_max > 1`. It is never inherited from the controller
#'   being replaced: it is recomputed from the new walltime and `tasks_max`.
#' @param replace Logical. `FALSE` (the default) refuses a name that already
#'   exists. `TRUE` replaces that controller in place, and any argument you leave
#'   `NULL` keeps the replaced controller's value. Every target that names it,
#'   including through the exported preset objects such as `small`, then uses
#'   the new settings.
#'
#' @details
#' Call it in `_targets.R` after `library(hprcc)`, which creates the controller
#' group, and before the target list. It updates the group with
#' [targets::tar_option_set()].
#'
#' @return Invisibly, a `tar_resources` object naming the controller, for the
#'   `resources` argument of [targets::tar_target()].
#'
#' @export
#' @examples
#' \dontrun{
#' library(hprcc)
#' library(targets)
#'
#' # A project-specific controller: 8 CPUs for 16 hours
#' singler <- add_controller(
#'     "singler",
#'     slurm_cpus = 8L,
#'     slurm_mem_gigabytes = 80L,
#'     slurm_walltime_minutes = 960L
#' )
#' tar_target(labels, annotate_with_singler(sce), resources = singler)
#'
#' # Override a preset's walltime. CPUs, memory and partition stay the
#' # preset's, and `resources = small` picks up the change.
#' add_controller("small", slurm_walltime_minutes = 60L, replace = TRUE)
#'
#' # Many short targets: let each worker run up to 50, with at most 20 workers
#' quick <- add_controller(
#'     "quick",
#'     slurm_cpus = 2L,
#'     slurm_mem_gigabytes = 8L,
#'     slurm_walltime_minutes = 60L,
#'     slurm_workers = 20L,
#'     tasks_max = 50L
#' )
#' }
#' @seealso [SLURM-Resource-Configurations] for the preset tiers, and
#'   [slurm_tiers()] for the values in effect.
add_controller <- function(
    name,
    slurm_cpus = NULL,
    slurm_mem_gigabytes = NULL,
    slurm_walltime_minutes = NULL,
    slurm_workers = NULL,
    slurm_partition = NULL,
    tasks_max = NULL,
    crashes_max = NULL,
    seconds_idle = NULL,
    seconds_wall = NULL,
    replace = FALSE
) {
    existing_group <- targets::tar_option_get("controller")
    if (is.null(existing_group)) {
        cli::cli_abort(c(
            "No existing controller group found.",
            "i" = "Make sure {.pkg hprcc} is loaded before calling {.fn add_controller}."
        ))
    }
    controllers <- existing_group$controllers
    exists <- name %in% names(controllers)
    if (exists && !isTRUE(replace)) {
        cli::cli_abort(c(
            "Controller {.val {name}} already exists.",
            "i" = "Use {.code replace = TRUE} to override it, or choose another name.",
            "i" = "Existing controllers: {.val {names(controllers)}}"
        ))
    }
    if (!exists && isTRUE(replace)) {
        cli::cli_abort(c(
            "There is no controller {.val {name}} to replace.",
            "i" = "Existing controllers: {.val {names(controllers)}}"
        ))
    }

    # A replacement starts from the replaced controller's settings; a new
    # controller from the documented defaults.
    base <- if (exists) {
        controller_settings(controllers[[name]], name)
    } else {
        list(
            slurm_cpus = NULL,
            slurm_mem_gigabytes = NULL,
            slurm_walltime_minutes = 720L,
            slurm_workers = 350L,
            slurm_partition = NULL,
            tasks_max = 1L,
            crashes_max = 2L,
            seconds_idle = 30L
        )
    }
    given <- list(
        slurm_cpus = slurm_cpus,
        slurm_mem_gigabytes = slurm_mem_gigabytes,
        slurm_walltime_minutes = slurm_walltime_minutes,
        slurm_workers = slurm_workers,
        slurm_partition = slurm_partition,
        tasks_max = tasks_max,
        crashes_max = crashes_max,
        seconds_idle = seconds_idle
    )
    settings <- utils::modifyList(base, Filter(Negate(is.null), given))
    if (is.null(settings$slurm_cpus) || is.null(settings$slurm_mem_gigabytes)) {
        cli::cli_abort(
            "{.arg slurm_cpus} and {.arg slurm_mem_gigabytes} are required for a new controller."
        )
    }
    settings$slurm_partition <- settings$slurm_partition %||% default_partition()

    controllers[[name]] <- do.call(
        create_controller,
        c(list(name = name, seconds_wall = seconds_wall), settings)
    )
    targets::tar_option_set(
        controller = do.call(crew::crew_controller_group, unname(controllers))
    )

    cli::cli_alert_success(paste0(
        if (exists) "Replaced" else "Added",
        " controller {.val {name}} ({settings$slurm_cpus} CPUs, ",
        "{settings$slurm_mem_gigabytes}GB, {settings$slurm_walltime_minutes}min)"
    ))

    invisible(targets::tar_resources(
        crew = targets::tar_resources_crew(controller = name)
    ))
}

# The create_controller() arguments that rebuild an existing SLURM controller.
controller_settings <- function(controller, name) {
    oc <- controller$launcher$options_cluster
    if (is.null(oc)) {
        cli::cli_abort("Controller {.val {name}} is not a SLURM controller, so it cannot be replaced.")
    }
    list(
        slurm_cpus = oc$cpus_per_task,
        slurm_mem_gigabytes = oc$memory_gigabytes_required,
        slurm_walltime_minutes = oc$time_minutes,
        slurm_workers = controller$launcher$workers,
        slurm_partition = oc$partition,
        tasks_max = controller$launcher$tasks_max,
        crashes_max = controller$crashes_max,
        seconds_idle = controller$launcher$seconds_idle
    )
}

# A pooled worker (tasks_max > 1) stops taking targets after a third of the
# walltime. mirai checks the soft wall when a target arrives and still runs that
# target, so a worker can outlive the wall by two targets plus seconds_idle;
# a third keeps any target under about a third of the walltime from being
# killed. With tasks_max = 1 the walltime is already a per-target limit.
pooled_seconds_wall <- function(seconds_wall, tasks_max, walltime_minutes) {
    if (!is.null(seconds_wall)) {
        return(seconds_wall)
    }
    if (tasks_max <= 1) Inf else walltime_minutes * 60 / 3
}

# Internal functions ---------------------------------------------------------

r_libs_site <- function() {
    if (!is.null(getOption("hprcc.r_libs_site"))) {
        return(getOption("hprcc.r_libs_site"))
    } else if (nzchar(Sys.getenv("R_LIBS_SITE"))) {
        return(Sys.getenv("R_LIBS_SITE"))
    } else if (get_cluster() == "apollo") {
        return(glue::glue(
            "/opt/singularity-images/rbioc/rlibs/bioc-{Sys.getenv('BIOCONDUCTOR_VERSION')}"
        ))
    } else if (get_cluster() == "gemini") {
        return(glue::glue(
            "/packages/singularity/shared_cache/rbioc/rlibs/bioc-{Sys.getenv('BIOCONDUCTOR_VERSION')}"
        ))
    } else {
        warning("Unknown cluster, please set R_LIBS_SITE env var or option")
    }
}

singularity_bin <- function() {
    if (!is.null(getOption("hprcc.singularity_bin"))) {
        return(getOption("hprcc.singularity_bin"))
    } else if (nzchar(Sys.getenv("SINGULARITY_BIN"))) {
        return(Sys.getenv("SINGULARITY_BIN"))
    } else if (get_cluster() == "apollo") {
        return("/opt/singularity/3.7.0/bin/singularity")
    } else if (get_cluster() == "gemini") {
        return(
            "/packages/easy-build/software/singularity/3.7.0/bin/singularity"
        )
    } else {
        warning("Unknown cluster, please set SINGULARITY_BIN env var or option")
    }
}

singularity_container <- function() {
    if (!is.null(getOption("hprcc.singularity_container"))) {
        return(getOption("hprcc.singularity_container"))
    } else if (nzchar(Sys.getenv("SINGULARITY_CONTAINER"))) {
        return(Sys.getenv("SINGULARITY_CONTAINER"))
    } else if (get_cluster() == "apollo") {
        return(glue::glue(
            "/opt/singularity-images/rbioc/vscode-rbioc_",
            Sys.getenv("BIOCONDUCTOR_VERSION"),
            ".sif"
        ))
    } else if (get_cluster() == "gemini") {
        return(glue::glue(
            "/packages/singularity/shared_cache/rbioc/vscode-rbioc_{Sys.getenv('BIOCONDUCTOR_VERSION')}.sif"
        ))
    } else {
        warning(
            "Unknown cluster, please set SINGULARITY_CONTAINER env var or option"
        )
    }
}

singularity_bind_dirs <- function() {
    if (!is.null(getOption("hprcc.singularity_bind_dirs"))) {
        return(getOption("hprcc.singularity_bind_dirs"))
    } else if (nzchar(Sys.getenv("SINGULARITY_BIND"))) {
        return(Sys.getenv("SINGULARITY_BIND"))
    } else if (get_cluster() == "apollo") {
        return("/labs,/opt,/ref_genome,/run")
    } else if (get_cluster() == "gemini") {
        return("/packages,/run,/ref_genomes,/scratch")
    } else {
        warning(
            "Unknown cluster, please set SINGULARITY_BIND env var or option"
        )
    }
}

slurm_default_partition <- function() {
    # Try to run scontrol command, return NULL if it fails
    tryCatch(
        {
            cmd_output <- system("scontrol show partition", intern = TRUE)
            current_partition <- NULL
            # Process each line
            for (i in seq_along(cmd_output)) {
                line <- cmd_output[i]
                # If line starts with PartitionName, get the partition name
                if (grepl("^PartitionName=", line)) {
                    current_partition <- sub(
                        "PartitionName=([^ ]+).*",
                        "\\1",
                        line
                    )
                } else if (
                    !is.null(current_partition) && grepl("Default=YES", line)
                ) {
                    return(current_partition)
                }
            }
            # Return NULL if no default partition found
            return(NULL)
        },
        error = function(e) {
            return(NULL)
        }
    )
}

#' Cluster working-data root
#'
#' Where bulk working data lives on the current cluster. Deliberately **not**
#' called `scratch_dir()`, because the two clusters do not share that concept:
#'
#' \itemize{
#'   \item gemini - `/scratch/{user}`, genuinely per-user scratch
#'   \item apollo - a shared lab directory with no per-user component
#' }
#'
#' A function promising "per-user scratch" would therefore be wrong on apollo.
#' Callers wanting a project path should build on this, e.g.
#' `file.path(work_dir(), "myproject", "_targets")`.
#'
#' Resolution order: `hprcc.work_dir` option, then `HPRCC_WORK_DIR`
#' environment variable, then the cluster default.
#'
#' @param ... Optional path components appended below the root, via [file.path()].
#' @return Absolute path (character).
#' @examples
#' \dontrun{
#' work_dir()
#' work_dir("myproject", "_targets")
#' }
#' @export
work_dir <- function(...) {
    # An override is user-supplied, so it cannot be trusted to honour the
    # "absolute path" contract this function documents. Validate rather than
    # silently return something relative, empty or vectorised, which would only
    # surface later as a file written to the wrong place.
    validate_override <- function(value, source) {
        if (length(value) != 1L || is.na(value) || !is.character(value) ||
            !nzchar(value)) {
            cli::cli_abort(c(
                "{source} must be a single non-empty, non-NA string.",
                "x" = "Got {.val {value}}."
            ))
        }
        value <- path.expand(value)
        if (!startsWith(value, "/")) {
            cli::cli_abort(c(
                "{source} must be an absolute path.",
                "x" = "Got {.path {value}}.",
                "i" = "{.fn work_dir} is documented to return an absolute path."
            ))
        }
        value
    }

    base <- if (!is.null(getOption("hprcc.work_dir"))) {
        validate_override(
            getOption("hprcc.work_dir"),
            "The {.code hprcc.work_dir} option"
        )
    } else if (nzchar(Sys.getenv("HPRCC_WORK_DIR"))) {
        validate_override(
            Sys.getenv("HPRCC_WORK_DIR"),
            "The {.envvar HPRCC_WORK_DIR} environment variable"
        )
    } else {
        cluster <- get_cluster()
        if (identical(cluster, "gemini")) {
            file.path("/scratch", Sys.info()[["user"]])
        } else if (identical(cluster, "apollo")) {
            "/labs/rrockne/MHO"
        } else {
            cli::cli_abort(c(
                "Cannot determine a working directory for cluster {.val {cluster}}.",
                "i" = "Set {.envvar HPRCC_WORK_DIR} or the {.code hprcc.work_dir} option."
            ))
        }
    }
    if (length(list(...)) > 0L) file.path(base, ...) else base
}

#' Nextflow work directory
#'
#' Nextflow's `workDir` for the current cluster - a **sibling** of the nf-core
#' run directory, not a child of it.
#'
#' The sibling arrangement is canonical as of 2026-07-31. gemini already worked
#' this way; apollo previously nested it inside the run directory and carried a
#' redundant `/net/nfs-irwrsrchnas01` NFS prefix. Gemini's path was left exactly
#' as it was so that in-flight runs and `-resume` were not invalidated.
#'
#' @return Absolute path (character).
#' @examples
#' \dontrun{
#' nf_workdir()
#' }
#' @export
nf_workdir <- function() {
    work_dir("nf-workdir")
}

default_partition <- function() {
    # Check for partition in options
    if (!is.null(getOption("hprcc.default_partition"))) {
        return(getOption("hprcc.default_partition"))
    }

    # Get the system default partition
    sys_default <- slurm_default_partition()
    if (!is.null(sys_default)) {
        return(sys_default)
    }

    warning(
        "Could not determine default partition, please set hprcc.default_partition option"
    )
    return(NULL)
}


# Default Targets options ----------------------------------------------------
#' @import autometric
#' @import qs2
configure_targets_options <- function() {
    # Populate the HPRCC environment
    HPRCC$r_libs_user <- if (
        nzchar(
            user_libs_path <- getOption(
                "hprcc.r_libs_user",
                Sys.getenv("R_LIBS_USER")
            )
        )
    ) {
        glue::glue("--env R_LIBS_USER={user_libs_path}")
    } else {
        ""
    }
    HPRCC$r_libs_site <- r_libs_site()
    # Workers load crew from this library. If it is missing there, every worker
    # dies at startup and tar_make() waits with no output and no failed target -
    # 7 silent hours in one case (#31). Warn at load instead.
    if (length(HPRCC$r_libs_site) == 1L && nzchar(HPRCC$r_libs_site) &&
        dir.exists(HPRCC$r_libs_site) &&
        !dir.exists(file.path(HPRCC$r_libs_site, "crew"))) {
        cli::cli_warn(c(
            "Worker library {.path {HPRCC$r_libs_site}} has no {.pkg crew}.",
            x = "crew workers will fail to start and tar_make() will hang.",
            i = "Set {.envvar R_LIBS_SITE} (or option {.code hprcc.r_libs_site})
                 to a library that has crew installed."
        ))
    }
    HPRCC$slurm_account <- if (
        nzchar(account <- getOption("hprcc.slurm_account", ""))
    )
        glue::glue("#SBATCH --account {account}") else ""
    HPRCC$singularity_bin <- singularity_bin()
    HPRCC$singularity_bind_dirs <- singularity_bind_dirs()
    HPRCC$singularity_container <- singularity_container()

    HPRCC$use_jobs_dir <- isTRUE(getOption("hprcc.slurm_jobs", FALSE))
    # Workers receive the resolved store base via env var set by the main process
    if (nzchar(store_base_env <- Sys.getenv("HPRCC_TARGETS_STORE_BASE"))) {
        store_base <- store_base_env
    } else {
        store_base <- normalizePath(
            path.expand(targets::tar_path_store()),
            mustWork = FALSE
        )
    }
    HPRCC$store_base <- store_base
    HPRCC$slurm_jobs_dir <- if (HPRCC$use_jobs_dir) {
        normalizePath(file.path(store_base, "jobs"), mustWork = FALSE)
    } else {
        tempdir()
    }
    if (HPRCC$use_jobs_dir)
        dir.create(HPRCC$slurm_jobs_dir, recursive = TRUE, showWarnings = FALSE)

    HPRCC$use_slurm_log <- isTRUE(getOption("hprcc.slurm_logs", FALSE))
    HPRCC$log_output <- normalizePath(
        file.path(store_base, "logs", "crew-%j.out"),
        mustWork = FALSE
    )
    if (HPRCC$use_slurm_log) {
        dir.create(
            dirname(HPRCC$log_output),
            recursive = TRUE,
            showWarnings = FALSE
        )
    } else {
        HPRCC$log_output <- "/dev/null"
    }

    HPRCC$verbose_slurm <- isTRUE(getOption("hprcc.slurm_verbose", FALSE))

    # Define the common controllers
    #
    # Walltimes are sized from measurement (#45). With tasks_max = 1 every target
    # is its own SLURM job and reserves the tier's whole walltime, and the
    # cluster's Dec 7-14 2026 utilisation report counted 211k reserved-but-unused
    # CPU-hours from one week of crew workers. Measured on gemini, 2026-06-01 to
    # 2026-12-18 (sacct, 26,451 COMPLETED workers from haemProcessR and the DCD
    # projects; tar_meta seconds for the targets behind them), the slowest
    # legitimate target per tier since 2026-10-17 was: tiny 0.4 min, small 28 min,
    # medium 39 min, large 11 min (excluding one DCD SingleR pattern at up to
    # 5.3 h, which needs its own controller), large_mem 18 min, large_mem_2x
    # 180 min, large_mem_3x 152 min, xlarge 11 min. Each walltime below is at
    # least about 3x that, rounded up to a common 2 h for the general tiers and
    # 8 h for the 250/550 GB tiers. huge ran no job in that period and follows
    # xlarge. `long`, `extra_long` and `large_mem_xl` exist for duration and are
    # unchanged. Older multi-hour tails came from work that has since moved to a
    # duration tier: the June large_mem timeouts predate `long` (#33), added for
    # exactly that kind of hours-long, modest-memory step, and a DCD library
    # scan that took 1.5-4 h on `small` in October runs on `long` in its
    # successor pipeline.
    #
    # Everything up to 8 h runs in gemini's `cshort` QOS; above 8 h a job moves
    # to `cmedium`, which carries per-account CPU and memory caps.
    #
    # A target slower than its tier's walltime is the signal for a custom
    # controller (add_controller()), not for a longer preset.
    controllers <- list(
        create_controller(
            "tiny",
            slurm_cpus = 2L,
            slurm_mem_gigabytes = 8L,
            slurm_walltime_minutes = 30L
        ),
        create_controller(
            "small",
            slurm_cpus = 2L,
            slurm_mem_gigabytes = 20L,
            slurm_walltime_minutes = 120L
        ),
        create_controller(
            "medium",
            slurm_cpus = 4L,
            slurm_mem_gigabytes = 40L,
            slurm_walltime_minutes = 120L
        ),
        create_controller(
            "large",
            slurm_cpus = 8L,
            slurm_mem_gigabytes = 80L,
            slurm_walltime_minutes = 120L
        ),
        create_controller(
            "large_mem",
            slurm_cpus = 8L,
            slurm_mem_gigabytes = 100L,
            slurm_walltime_minutes = 120L
        ),
        # Closes the 100 GB -> 600 GB gap reported in #33. Sized from measured
        # peaks across 1082 crew workers on a scRNA-seq pipeline: p99 was 220 GB
        # and the highest per-target peak 139 GB, so this covers the real tail
        # without leaving the general partition. Previously any target over 100 GB
        # had to jump 6x AND change partition.
        #
        # Cluster-gated, because the two clusters' node sizes differ and a tier
        # that fits one can be a scarcity trap on the other - the same reasoning as
        # the GPU gate below:
        #   gemini `compute`: 43 nodes @ 503 GB, 12 @ 754, 30 @ 1007  -> 250 GB
        #                     schedules on all 85
        #   apollo  `all`:     7 nodes @  54 GB, 20 @ 239, 5 @ 488, 5 @ 1465
        #                     -> 250 GB EXCLUDES the 20 mid-tier nodes (239 GB
        #                        usable), leaving only 10. 200 GB keeps all 30.
        create_controller(
            "large_mem_2x",
            slurm_cpus = 8L,
            slurm_mem_gigabytes = if (get_cluster() == "apollo") 200L else 250L,
            slurm_walltime_minutes = 480L
        ),
        # Above large_mem_2x but still off bigmem. Added after a second pipeline
        # (DCD.umass_kent.2025) reported measured peaks of 437.4 GB
        # (pankbase_integrated) and 252 GB (Erdem UCell) - real demand between
        # 250 GB and 600 GB that only large_mem_xl spanned, and that tier routes
        # to bigmem. Their cost was concrete: on 2026-07-27 bigmem was fully
        # allocated with 10+ jobs queued and SLURM estimated their start six days
        # out, for a target that would have run immediately on `compute`.
        #
        # Cluster-gated on node memory, as large_mem_2x is. 550 GB schedules on
        # gemini's 42 nodes with >=754 GB - still 8x bigmem's 5. Apollo has only
        # 10 nodes at >=488 GB, so it gets 450 GB to stay inside them rather than
        # recreating the scarcity this tier exists to avoid.
        create_controller(
            "large_mem_3x",
            slurm_cpus = 8L,
            slurm_mem_gigabytes = if (get_cluster() == "apollo") 450L else 550L,
            slurm_walltime_minutes = 480L
        ),
        # The other half of #33: a long-running target that is NOT memory-hungry
        # had no tier. Stock walltimes top out at 480 min on `compute`, so a
        # 12-hour step was forced onto large_mem_xl purely for its duration - and
        # dragged a 600 GB bigmem reservation with it, which then triggers
        # MaxMemoryPerAccount and throttles the same pipeline's other workers.
        #
        # 4 CPUs deliberately: the motivating workload (SCTransform per library)
        # measured 22.7 GB peak and 49.8% of ONE core over 712 minutes. It is
        # `future`-aware but parallelising it is counterproductive - on a
        # 4000-cell subset, sequential 34.7 s vs 4 workers 166.7 s (4.8x slower),
        # 8 workers OOM-killed, because future_lapply serialises the full model to
        # each worker. Many Seurat/Bioconductor steps are single-threaded like
        # this, so an 8- or 20-CPU tier wastes allocation and inflates the billing
        # weight that drives account limits.
        create_controller(
            "long",
            slurm_cpus = 4L,
            slurm_mem_gigabytes = 100L,
            slurm_walltime_minutes = 1440L
        ),
        # `extra_long`: same shape as `long`, 3x the hours. Added after a single
        # SCTransform branch ran 23h+ at 99% CPU and was killed at `long`'s 24h
        # ceiling, discarding the whole branch (haemProcessR#136). `long` was
        # sized from a measured peak of 712 min; that sample missed the tail.
        #
        # The 24h ceiling was never a cluster limit - `compute` has
        # MaxTime=14-00:00:00 - so this is a tier gap, not a scheduler one.
        #
        # 4320 min (3 days) is deliberately well clear of the 1387 min observed
        # rather than a tight fit, because runtime here is not predictable from
        # data size: across 15 libraries, cell count vs runtime gave Pearson
        # r = -0.167 (12,197 cells -> 1h48m; 12,386 cells -> 11h51m). Until a
        # real cost driver is identified (haemProcessR#135), headroom is the
        # only defence.
        create_controller(
            "extra_long",
            slurm_cpus = 4L,
            slurm_mem_gigabytes = 100L,
            slurm_walltime_minutes = 4320L
        ),
        # 2160 min (36h) is within bigmem's MaxTime of 2-00:00:00 and no QOS caps
        # it lower (cpubased allows 14 days), but it had never actually been
        # exercised: the installed 0.1.0 still had 720, so every large_mem_xl
        # worker to date was generated with `#SBATCH --time=720` and reported
        # Timelimit=12:00:00. Issue #33 read that as SLURM silently overriding the
        # request; it was simply the older installed value. Verified against the
        # generated job scripts, not inferred.
        create_controller(
            "large_mem_xl",
            slurm_cpus = 8L,
            slurm_mem_gigabytes = 600L,
            slurm_walltime_minutes = 2160L,
            slurm_partition = ifelse(get_cluster() == "apollo", "all", "bigmem")
        ),
        create_controller(
            "xlarge",
            slurm_cpus = 20L,
            slurm_mem_gigabytes = 200L,
            slurm_walltime_minutes = 120L
        ),
        create_controller(
            "huge",
            slurm_cpus = 40L,
            slurm_mem_gigabytes = 200L,
            slurm_walltime_minutes = 120L
        )
    )

    # Conditionally add GPU controllers if on the 'gemini' cluster
    if (get_cluster() == "gemini") {
        gpu_controllers <- list(
            create_controller(
                "gpu_medium",
                slurm_cpus = 4,
                slurm_mem_gigabytes = 60,
                slurm_walltime_minutes = 120,
                slurm_partition = "gpu-a100,gpu-v100"
            ),
            create_controller(
                "gpu_large",
                slurm_cpus = 8,
                slurm_mem_gigabytes = 120,
                slurm_walltime_minutes = 240,
                slurm_partition = "gpu-a100,gpu-v100"
            )
        )
        controllers <- c(controllers, gpu_controllers)
    }

    # Targets options
    targets::tar_option_set(
        format = "qs",
        storage = "worker",
        retrieval = "worker",
        controller = do.call(crew::crew_controller_group, controllers),
        resources = targets::tar_resources(
            crew = targets::tar_resources_crew(controller = "small")
        )
    )
}

# -----------------------------------------------------------------------------
.onAttach <- function(libname, pkgname) {
    # Only configure on known clusters (apollo or gemini)
    cluster <- suppressWarnings(get_cluster())
    if (!is.null(cluster)) {
        # Configure HPRCC environment so user options are respected
        # This allows options(hprcc.slurm_logs = TRUE) set before library() to work
        configure_targets_options()

        if (nzchar(Sys.getenv("SLURM_JOB_ID"))) {
            # Additional SLURM-specific configuration
            options(parallelly.availableCores.methods = "Slurm")
            if (isTRUE(getOption("hprcc.slurm_logs", FALSE))) {
                log_hprcc_settings()
            }
        }
    } else {
        packageStartupMessage(
            "Note: This package is designed for use on the City of Hope High Performance Research Computing Cluster (HPRCC). Some functionality may be limited on other systems."
        )
    }
}

.onLoad <- function(libname, pkgname) {
    # Set parallelly options
    if (nzchar(Sys.getenv("SLURM_JOB_ID")))
        options(parallelly.availableCores.methods = "Slurm")
}
