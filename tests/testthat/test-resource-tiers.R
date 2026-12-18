library(testthat)
library(hprcc)

# These tests inspect the controllers registered by configure_targets_options(),
# which .onAttach only calls on a recognised HPRCC cluster (apollo or gemini).
# Off-cluster - including CI - get_cluster() returns NULL, no controllers are
# registered, and `scontrol` does not exist, so every assertion here would fail
# for reasons unrelated to what it is testing.
skip_if_not_hprcc <- function() {
    cluster <- suppressWarnings(get_cluster())
    testthat::skip_if(
        is.null(cluster),
        "not on an HPRCC cluster - no controllers registered"
    )
}

# Guards a class of failure that only surfaces at runtime: the exported
# tar_resources objects in R/targets_resource_shortcuts.R name their controller
# as a string, so a typo or a one-sided rename produces a target that dispatches
# to a controller that does not exist. Nothing else checks the two lists agree.
test_that("every exported resource shortcut names a registered controller", {
    skip_if_not_hprcc()

    registered <- names(targets::tar_option_get("controller")$controllers)
    expect_true(length(registered) > 0)

    shortcuts <- c(
        "tiny", "small", "medium", "large", "large_mem", "large_mem_2x",
        "large_mem_3x", "long", "extra_long", "large_mem_xl", "xlarge", "huge"
    )

    for (nm in shortcuts) {
        res <- get(nm, envir = asNamespace("hprcc"))
        named <- res$crew$controller
        expect_true(
            named %in% registered,
            info = paste0(
                "shortcut `", nm, "` names controller `", named,
                "`, which is not registered. Registered: ",
                paste(registered, collapse = ", ")
            )
        )
    }
})

test_that("controllers default to one task per worker", {
    skip_if_not_hprcc()

    # tasks_max = Inf (crew's default) lets a worker accept a second target and
    # then be killed at the SLURM walltime part-way through it, discarding that
    # work. Default is 1L so slurm_walltime_minutes is a per-task limit.
    ctrl <- create_controller(
        "tasks_max_default_probe",
        slurm_cpus = 1L,
        slurm_mem_gigabytes = 1L
    )
    expect_equal(ctrl$launcher$tasks_max, 1L)
})

test_that("tasks_max is overridable", {
    skip_if_not_hprcc()

    ctrl <- create_controller(
        "tasks_max_override_probe",
        slurm_cpus = 1L,
        slurm_mem_gigabytes = 1L,
        tasks_max = 25L
    )
    expect_equal(ctrl$launcher$tasks_max, 25L)
})

test_that("large_mem_2x memory fits the target cluster's nodes", {
    skip_if_not_hprcc()

    # apollo's `all` partition has 20 nodes at 239 GB usable; a 250 GB request
    # would exclude them and leave only 10 candidates, recreating the scarcity
    # this tier exists to avoid. gemini `compute` holds 250 GB on all 85.
    registered <- targets::tar_option_get("controller")$controllers
    mem <- registered[["large_mem_2x"]]$launcher$options_cluster$memory_gigabytes_required
    expected <- if (get_cluster() == "apollo") 200L else 250L
    expect_equal(mem, expected)

    # large_mem_3x likewise: apollo has only 10 nodes at >=488 GB, so 550 would
    # be a scarcity trap there.
    mem3 <- registered[["large_mem_3x"]]$launcher$options_cluster$memory_gigabytes_required
    expected3 <- if (get_cluster() == "apollo") 450L else 550L
    expect_equal(mem3, expected3)
})

# Runs anywhere: pure metadata, no cluster or scontrol needed.
test_that("resource shortcut objects are well-formed tar_resources", {
    shortcuts <- c(
        "tiny", "small", "medium", "large", "large_mem", "large_mem_2x",
        "large_mem_3x", "long", "extra_long", "large_mem_xl", "xlarge", "huge"
    )
    for (nm in shortcuts) {
        res <- get(nm, envir = asNamespace("hprcc"))
        # tar_resources() returns a plain list; the class sits on $crew.
        expect_s3_class(res$crew, "tar_resources_crew")
        expect_equal(res$crew$controller, nm)
    }
})

# The walltimes are a measured decision (#45), not a default to drift: each
# worker reserves its tier's whole walltime, and the cluster flagged the old
# 6-12 h ceilings for reserving ~40x the CPU-hours used. Changing one should be
# a deliberate edit here and in the documented table, with new measurements.
test_that("preset walltimes are the measured values from #45", {
    skip_if_not_hprcc()

    expected <- c(
        tiny = 30L, small = 120L, medium = 120L, large = 120L,
        large_mem = 120L, large_mem_2x = 480L, large_mem_3x = 480L,
        long = 1440L, extra_long = 4320L, large_mem_xl = 2160L,
        xlarge = 120L, huge = 120L
    )
    tiers <- slurm_tiers(names(expected))
    actual <- stats::setNames(tiers$time_min, tiers$tier)[names(expected)]
    expect_equal(actual, expected)

    # Up to 8 h a compute job runs in gemini's cshort QOS; longer moves it to
    # cmedium, with per-account caps. Only the duration tiers may cross that.
    general <- setdiff(names(expected), c("long", "extra_long", "large_mem_xl"))
    expect_true(all(expected[general] <= 480L))
})

# Helper: run `code` against the live controller group, then put it back, so a
# test that replaces a tier cannot leak into the others.
with_controller_group <- function(code) {
    old <- targets::tar_option_get("controller")
    on.exit(targets::tar_option_set(controller = old), add = TRUE)
    force(code)
}

test_that("add_controller(replace = TRUE) overrides a preset in place", {
    skip_if_not_hprcc()

    with_controller_group({
        before <- slurm_tiers()
        suppressMessages(
            res <- add_controller("small", slurm_walltime_minutes = 45L, replace = TRUE)
        )
        after <- slurm_tiers()

        # Same tiers, same order: replaced, not appended.
        expect_equal(after$tier, before$tier)
        small_before <- before[before$tier == "small", ]
        small_after <- after[after$tier == "small", ]
        expect_equal(small_after$time_min, 45L)
        # Everything not given is inherited from the preset.
        expect_equal(small_after$cpus, small_before$cpus)
        expect_equal(small_after$memory_gb, small_before$memory_gb)
        expect_equal(small_after$partition, small_before$partition)
        # The exported `small` resources object names the replaced controller.
        expect_equal(hprcc::small$crew$controller, "small")
        expect_equal(res$crew$controller, "small")
        # The other tiers are untouched.
        expect_equal(after[after$tier != "small", ], before[before$tier != "small", ],
                     ignore_attr = TRUE)
    })
})

test_that("add_controller() guards names and required settings", {
    skip_if_not_hprcc()

    with_controller_group({
        expect_error(
            add_controller("small", slurm_cpus = 2L, slurm_mem_gigabytes = 20L),
            "replace = TRUE"
        )
        expect_error(
            add_controller("no_such_tier", slurm_walltime_minutes = 10L, replace = TRUE),
            "no controller"
        )
        expect_error(
            add_controller("new_tier", slurm_walltime_minutes = 10L),
            "required for a new controller"
        )
        suppressMessages(
            add_controller("new_tier", slurm_cpus = 1L, slurm_mem_gigabytes = 2L)
        )
        new <- slurm_tiers("new_tier")
        expect_equal(new$time_min, 720L)
    })
})

# tasks_max > 1 is what 0.2.0 removed, because a worker that took a second
# target could be killed mid-target at its walltime. The soft wall restores it
# safely: mirai checks it when a target arrives and still runs that target, so
# a worker can outlive it by two targets plus seconds_idle, and a third of the
# walltime keeps targets under about a third of the walltime clear of the kill.
test_that("pooled controllers stop taking targets after a third of the walltime", {
    skip_if_not_hprcc()

    pooled <- create_controller("pooled_probe", slurm_cpus = 1L,
                                slurm_mem_gigabytes = 1L,
                                slurm_walltime_minutes = 90L, tasks_max = 25L)
    expect_equal(pooled$launcher$seconds_wall, 90 * 60 / 3)
    expect_equal(pooled$launcher$seconds_idle, 30)

    single <- create_controller("single_probe", slurm_cpus = 1L,
                                slurm_mem_gigabytes = 1L,
                                slurm_walltime_minutes = 90L)
    expect_equal(single$launcher$seconds_wall, Inf)

    explicit <- create_controller("explicit_probe", slurm_cpus = 1L,
                                  slurm_mem_gigabytes = 1L,
                                  slurm_walltime_minutes = 90L, tasks_max = 25L,
                                  seconds_wall = 600, seconds_idle = 10L)
    expect_equal(explicit$launcher$seconds_wall, 600)
    expect_equal(explicit$launcher$seconds_idle, 10)

    # Replacing a tier recomputes the guard from the new walltime.
    with_controller_group({
        suppressMessages(
            add_controller("tiny", tasks_max = 50L, replace = TRUE)
        )
        tiny <- targets::tar_option_get("controller")$controllers$tiny
        expect_equal(tiny$launcher$tasks_max, 50L)
        expect_equal(tiny$launcher$seconds_wall, 30 * 60 / 3)
    })
})
