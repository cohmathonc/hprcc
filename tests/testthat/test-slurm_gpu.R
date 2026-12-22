library(testthat)
library(hprcc)

# Real gemini output, 2026-12-18 (#46): `sinfo -p <partition> -h -o "%D %T"`
# and the partition column of `squeue -h -t PD -o "%P"`, cluster-wide.
sinfo_a100_real <- c("28 mixed-", "1 drained")
sinfo_v100_real <- c("5 mixed-", "5 allocated")
squeue_real <- c(rep("gpu-a100", 456), rep("gpu-v100", 171), rep("compute", 40))

fake_slurm <- function(sinfo_a100 = sinfo_a100_real,
                       sinfo_v100 = sinfo_v100_real,
                       squeue = squeue_real) {
    function(command, args, ...) {
        if (command == "squeue") return(squeue)
        if ("gpu-a100" %in% args) return(sinfo_a100)
        sinfo_v100
    }
}

test_that("the real 2026-12-18 snapshot chooses A100", {
    # A100: 456 pending / 28 nodes = 16.3; V100: 171 / 5 = 34.2.
    # 16.3 / 2.5 <= 34.2 * 1.2, so A100.
    with_mocked_bindings(system2 = fake_slurm(), .package = "hprcc", {
        expect_no_warning(p <- choose_gpu_partition())
        expect_equal(p, "gpu-a100")
    })
})

test_that("a saturated A100 partition sends the job to V100", {
    # Same queue, but no A100 node idle or mixed: 456 / 1 vs 34.2.
    fake <- fake_slurm(sinfo_a100 = c("28 allocated", "1 drained"))
    with_mocked_bindings(system2 = fake, .package = "hprcc", {
        expect_equal(choose_gpu_partition(), "gpu-v100")
    })
})

test_that("an empty pending queue is an answer, not a failure", {
    fake <- fake_slurm(squeue = character(0))
    with_mocked_bindings(system2 = fake, .package = "hprcc", {
        expect_no_warning(p <- choose_gpu_partition())
        expect_equal(p, "gpu-a100")
    })
})

# Until 0.3.0 a failed sinfo returned "gpu-a100" without a word, so nobody
# could tell a queue comparison from a fallback (#46).
test_that("an unreadable queue warns before falling back to A100", {
    missing <- function(command, args, ...) stop("could not find ", command)
    with_mocked_bindings(system2 = missing, .package = "hprcc", {
        expect_warning(p <- choose_gpu_partition(), "Could not read the GPU queues")
        expect_equal(p, "gpu-a100")
    })

    # A non-zero exit (e.g. slurmctld down) is a failure even with output.
    failing <- function(command, args, ...) {
        structure("slurm_load_partitions: Unable to contact slurm controller",
                  status = 1L)
    }
    with_mocked_bindings(system2 = failing, .package = "hprcc", {
        expect_warning(choose_gpu_partition(), "sinfo -p gpu-a100")
    })
})

# gemini rejects a job that names two partitions, so a tier set to
# "gpu-a100,gpu-v100" could never start a worker; sacct shows none ever did.
test_that("GPU tiers name exactly one partition", {
    cluster <- suppressWarnings(get_cluster())
    skip_if(!identical(cluster, "gemini"), "GPU tiers exist only on gemini")

    tiers <- slurm_tiers(c("gpu_medium", "gpu_large"))
    expect_equal(tiers$partition, c("gpu-a100", "gpu-a100"))
    expect_true(all(tiers$gpu))
})
