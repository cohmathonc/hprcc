# GPU Partition Selection
# Dynamic selection between gpu-a100 and gpu-v100 based on queue state

#' Choose Best GPU Partition
#'
#' Picks `gpu-a100` or `gpu-v100` for one job from the current queue backlog and
#' node availability. Each job must name a single partition: the cluster
#' rejects `--partition=gpu-a100,gpu-v100` ("Submitting to multiple partitions
#' simultaneously is not allowed"), so a chooser like this is the only way to
#' use both. A100 is preferred unless the V100 queue is much shorter.
#'
#' @return Character string: `"gpu-a100"` or `"gpu-v100"`.
#'
#' @details
#' The selection algorithm:
#' 1. Query `sinfo` for idle or mixed nodes per partition
#' 2. Query `squeue` for pending jobs per partition, cluster-wide
#' 3. Compute queue density (pending jobs / available nodes)
#' 4. Prefer A100 if its effective wait (density / 2.5) <= V100 density * 1.2
#'
#' If `sinfo` or `squeue` cannot be read, it warns and returns `"gpu-a100"`.
#' It used to do that silently (#46).
#'
#' **Whether it helps is unproven (#46).** Measured on gemini, 2026-07 to
#' 2026-12: DCD's CellBender jobs, placed by this logic (DCD carries a copy),
#' went 132 to V100 (2026-09/10) and 24 to A100 (2026-11/12). On V100 they ran a
#' median 27.7 min against 6.4 min on A100 (about 4x, on different libraries),
#' and waited a median 260 min against 49 min, on different dates. None of them
#' had an A100 job of ours submitted within an hour to compare against. One
#' other July batch of CellBender jobs, of unrecorded origin, did: its 19 V100
#' jobs started a median 23 min sooner than our A100 jobs of the same hour,
#' about what the slower GPU then takes back. Because one snapshot decides a
#' whole batch, each batch went entirely to one partition. That is too little
#' to retune the 2.5 / 1.2 weights or to retire the chooser, so its behaviour is
#' unchanged; pass `partition` to [run_singularity_job()] to pin one.
#'
#' @note Only available on Gemini cluster. Apollo does not have GPUs.
#'
#' @export
#' @importFrom cli cli_alert_info
choose_gpu_partition <- function() {
    queries <- list(
        `sinfo -p gpu-a100` = slurm_query(
            "sinfo", c("-p", "gpu-a100", "-h", "-o", "%D %T")
        ),
        `sinfo -p gpu-v100` = slurm_query(
            "sinfo", c("-p", "gpu-v100", "-h", "-o", "%D %T")
        ),
        # No output is a valid answer here: nothing is pending.
        `squeue -t PD` = slurm_query(
            "squeue", c("-h", "-t", "PD", "-o", "%P"), allow_empty = TRUE
        )
    )
    failed <- names(queries)[vapply(queries, is.null, logical(1))]
    if (length(failed)) {
        cli::cli_warn(c(
            "Could not read the GPU queues, so choosing {.val gpu-a100} without comparing.",
            "x" = "No usable output from {.code {failed}}.",
            "i" = "Pass {.code partition} in {.arg slurm_options} to choose explicitly."
        ))
        return("gpu-a100")
    }
    sinfo_a100 <- queries[[1]]
    sinfo_v100 <- queries[[2]]
    squeue_out <- queries[[3]]

    pending_a100 <- sum(grepl("^gpu-a100", squeue_out))
    pending_v100 <- sum(grepl("^gpu-v100", squeue_out))

    nodes_a100 <- sum(as.integer(
        gsub("\\s+.*", "", sinfo_a100[grepl("idle|mix", sinfo_a100)])
    ))
    nodes_v100 <- sum(as.integer(
        gsub("\\s+.*", "", sinfo_v100[grepl("idle|mix", sinfo_v100)])
    ))

    if (nodes_a100 == 0) nodes_a100 <- 1
    if (nodes_v100 == 0) nodes_v100 <- 1

    density_a100 <- pending_a100 / nodes_a100
    density_v100 <- pending_v100 / nodes_v100

    if (density_a100 / 2.5 <= density_v100 * 1.2) {
        return("gpu-a100")
    }

    "gpu-v100"
}

# Run a SLURM query; NULL if the command is missing, exits non-zero, or (unless
# allow_empty) prints nothing.
slurm_query <- function(command, args, allow_empty = FALSE) {
    out <- tryCatch(
        suppressWarnings(system2(command, args, stdout = TRUE, stderr = FALSE)),
        error = function(e) NULL
    )
    status <- attr(out, "status")
    if (is.null(out) || (!is.null(status) && status != 0L) ||
        (!allow_empty && length(out) == 0L)) {
        return(NULL)
    }
    out
}
