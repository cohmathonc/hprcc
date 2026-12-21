# Log tooling (#52), tested on REAL data from a haemProcessR scRNA-seq run:
#
# fixtures/logs/      crew-<jobid>.out files trimmed from real worker logs to a
#                     few autometric lines each, always keeping each job's
#                     peak-memory line:
#   41620445  small worker that died before autometric started (no data)
#   41644910  doublet_tbl on `medium`; two lines prefixed by a progress bar
#   41714022  seurat_merged_lean on `large_mem_2x`, OOM-killed 2026-12-11
#   41923955  seurat_merged_lean on custom `large_mem_2x_interim`, 2026-12-20
#   41925068  seurat_lean_path on custom `object`, 2026-12-20
# fixtures/sacct.txt  sacct's real record of those jobs (plus the tar_make job)
# fixtures/pipeline/  a targets script whose custom controllers live in a
#                     sourced tiers.R, bound to variables whose names differ
#                     from the controllers' (`big` -> large_mem_2x_interim)

fixture <- function(...) testthat::test_path("fixtures", ...)
fixture_logs <- function() fixture("logs")
fixture_script <- function() fixture("pipeline", "_targets.R")

# sacct as SLURM really recorded the fixture jobs.
mock_sacct <- function() {
    function(job_ids, from, to) {
        jobs <- parse_sacct_workers(readLines(fixture("sacct.txt")))
        jobs[jobs$slurm_job_id %in% job_ids, , drop = FALSE]
    }
}

copy_logs <- function() {
    dir <- withr::local_tempdir(.local_envir = parent.frame())
    file.copy(list.files(fixture_logs(), full.names = TRUE), dir)
    dir
}

summary_row <- function(s, target) s[s$target == target, , drop = FALSE]

# read_targets_logs() ----------------------------------------------------------

test_that("read_targets_logs() keeps absolute time and matches autometric", {
    logs <- read_targets_logs(fixture_logs())

    # The worker that never started autometric contributes nothing, and the
    # other four are all read.
    expect_setequal(
        unique(logs$slurm_job_id),
        c("41644910", "41714022", "41923955", "41925068")
    )
    expect_s3_class(logs$timestamp, "POSIXct")
    expect_false(is.unsorted(logs$timestamp))

    # Lines a progress bar printed onto are still read: 10 samples in that
    # log, two of them after a progress bar on the same line.
    expect_equal(sum(logs$slurm_job_id == "41644910"), 10L)
    expect_true(any(abs(as.numeric(logs$timestamp) - 1796857271.306) < 1e-3))

    # Values and per-file relative time are exactly autometric's own.
    ref <- autometric::log_read(file.path(fixture_logs(), "crew-41925068.out"))
    ours <- logs[logs$slurm_job_id == "41925068", ]
    expect_equal(ours$resident, ref$resident)
    expect_equal(ours$core, ref$core)
    expect_equal(ours$phase, ref$phase)
    expect_equal(ours$time, ref$time)
    expect_equal(
        as.numeric(min(ours$timestamp)),
        1797816154.276,
        tolerance = 1e-6
    )
})

test_that("read_targets_logs() filters by time window and job id", {
    # The 2026-12-11 OOM run and the 2026-12-09 run are excluded by `since`.
    recent <- read_targets_logs(fixture_logs(), since = "2026-12-20")
    expect_setequal(unique(recent$slurm_job_id), c("41923955", "41925068"))

    old <- read_targets_logs(fixture_logs(), until = as.Date("2026-12-15"))
    expect_setequal(unique(old$slurm_job_id), c("41644910", "41714022"))

    one <- read_targets_logs(fixture_logs(), job_ids = 41714022)
    expect_equal(unique(one$slurm_job_id), "41714022")

    expect_error(read_targets_logs(fixture_logs(), since = "last tuesday"),
                 "since")
    expect_error(read_targets_logs(fixture_logs(), since = "2030-01-01"),
                 "match the filters|time window")
})

# Target -> controller mapping ---------------------------------------------------

test_that("the script's controllers come from tar_manifest(), not its source text", {
    pipeline <- script_controllers(fixture_script())
    ctrl <- stats::setNames(pipeline$targets$controller, pipeline$targets$target)

    # `resources = big` names the controller "large_mem_2x_interim", defined in
    # the sourced tiers.R.
    expect_equal(ctrl[["seurat_merged_lean"]], "large_mem_2x_interim")
    expect_equal(ctrl[["seurat_lean_path"]], "object")
    # No resources: the tar_option_set(resources = small) default.
    expect_equal(ctrl[["traditional_qc"]], "small_interim")
    expect_equal(pipeline$default_controller, "small_interim")
    expect_equal(
        pipeline$targets$deployment[pipeline$targets$target == "metadata_path"],
        "main"
    )

    object <- pipeline$controllers[pipeline$controllers$controller == "object", ]
    expect_equal(object$cpus, 2)
    expect_equal(object$memory_gb, 120)
    expect_equal(object$walltime_min, 90)
})

test_that("a script that cannot be manifested is an error, not 'unknown'", {
    dir <- withr::local_tempdir()
    writeLines(c("library(targets)", "stop('tiers file missing')"),
               file.path(dir, "_targets.R"))
    expect_error(
        summarize_resource_usage(fixture_logs(),
                                 targets_file = file.path(dir, "_targets.R"),
                                 sacct = FALSE),
        "Could not read the targets"
    )
    expect_error(
        summarize_resource_usage(fixture_logs(),
                                 targets_file = file.path(dir, "nope.R"),
                                 sacct = FALSE),
        "not found"
    )
})

# summarize_resource_usage() ---------------------------------------------------------

test_that("custom controllers are evaluated with their own specs and can be ok", {
    s <- summarize_resource_usage(fixture_logs(), targets_file = fixture_script(),
                                  sacct = FALSE)

    # Every logged target maps; none is "unknown".
    expect_setequal(s$target,
                    c("seurat_merged_lean", "doublet_tbl", "seurat_lean_path"))
    expect_false(any(s$status == "unknown"))

    # seurat_lean_path peaked at 36.2 GiB on the custom `object` tier (2 CPUs,
    # 120 GB, 90 min). 36.2 x 1.3 = 47 GB fits, and no smaller tier does.
    lean <- summary_row(s, "seurat_lean_path")
    expect_equal(lean$current_controller, "object")
    expect_equal(lean$controller_source, "script")
    expect_equal(c(lean$cpus, lean$memory_gb, lean$walltime_min), c(2, 120, 90))
    expect_equal(lean$status, "ok")
    expect_equal(lean$recommended_controller, "object")

    # doublet_tbl used 5.6 GiB and one core on medium_interim (4 CPUs, 40 GB):
    # the pipeline's own `tiny` (8 GB) holds 5.6 x 1.3 = 7.3 GB.
    dbl <- summary_row(s, "doublet_tbl")
    expect_equal(dbl$status, "overprovisioned")
    expect_equal(dbl$recommended_controller, "tiny")

    # The 2026-12-11 OOM peak (248.9 GiB) does not fit large_mem_2x_interim's
    # 250 GB with the margin; the pipeline's large_mem_3x does.
    merged <- summary_row(s, "seurat_merged_lean")
    expect_equal(merged$status, "underprovisioned")
    expect_equal(merged$recommended_controller, "large_mem_3x")
    expect_equal(merged$peak_job_id, "41714022")
    expect_equal(merged$n_jobs, 2L)

    # Main-process targets have no log, and say so.
    expect_equal(attr(s, "main_targets"), "metadata_path")
})

test_that("since separates the current run's peak from a historic OOM", {
    s <- summarize_resource_usage(fixture_logs(), targets_file = fixture_script(),
                                  since = "2026-12-20", sacct = FALSE)
    merged <- summary_row(s, "seurat_merged_lean")
    expect_equal(merged$n_jobs, 1L)
    expect_equal(merged$peak_job_id, "41923955")
    expect_equal(merged$peak_memory_gb, 191.92)
    expect_equal(merged$status, "ok")
})

test_that("sacct's record of the job wins over the script, with its state and MaxRSS", {
    local_mocked_bindings(sacct_worker_jobs = mock_sacct())
    s <- summarize_resource_usage(fixture_logs(), targets_file = fixture_script())

    # doublet_tbl ran on hprcc's preset `medium` (360 min), whatever the script
    # says now.
    dbl <- summary_row(s, "doublet_tbl")
    expect_equal(dbl$controller_source, "sacct")
    expect_equal(dbl$current_controller, "medium")
    expect_equal(dbl$script_controller, "medium_interim")
    expect_equal(dbl$walltime_min, 360)

    # The peak is reported as what it was: an OOM-killed job, at SLURM's
    # MaxRSS (250 GiB), above autometric's sample of the R process.
    merged <- summary_row(s, "seurat_merged_lean")
    expect_equal(merged$current_controller, "large_mem_2x_interim")
    expect_equal(merged$peak_job_id, "41714022")
    expect_equal(merged$peak_job_state, "OUT_OF_MEMORY")
    expect_equal(merged$peak_memory_gb, 250, tolerance = 1e-3)
    expect_equal(merged$autometric_peak_gb, 248.88)
})

test_that("parse_sacct_workers() reads real sacct output", {
    jobs <- parse_sacct_workers(readLines(fixture("sacct.txt")))
    # The tar_make job is not a crew worker.
    expect_setequal(jobs$slurm_job_id, c("41620445", "41644910", "41714022",
                                         "41923955", "41925068"))
    row <- jobs[jobs$slurm_job_id == "41923955", ]
    expect_equal(row$controller, "large_mem_2x_interim")
    expect_equal(row$memory_gb, 250)
    expect_equal(row$walltime_min, 240)
    expect_equal(row$maxrss_gb, 202688308 / 1024^2)
    expect_equal(jobs$state[jobs$slurm_job_id == "41714022"], "OUT_OF_MEMORY")
})

# prune_targets_logs() -------------------------------------------------------------

test_that("prune_targets_logs() is a dry run unless dry_run = FALSE", {
    dir <- copy_logs()
    # The real sessions around these jobs: tar_make runs 41620427 and 41692284,
    # an interactive session 41892916 that launched no worker, and a scRNA-seq
    # run 41922622 and a viz run 41922623 submitted back to back.
    sessions <- c("41620427", "41692284", "41892916", "41922622", "41922623")
    for (id in sessions) {
        writeLines("HPRCC Settings Log",
                   file.path(dir, sprintf("hprcc_settings_%s.txt", id)))
    }
    before <- sort(list.files(dir))

    # Last two runs: 41692284 and the back-to-back pair. Had the idle session
    # counted, the OOM run's log (41714022) would go.
    plan <- prune_targets_logs(dir, keep_last_runs = 2)
    expect_equal(sort(list.files(dir)), before)
    expect_setequal(plan$slurm_job_id[plan$action == "delete"],
                    c("41620445", "41644910"))

    done <- prune_targets_logs(dir, keep_last_runs = 1, dry_run = FALSE)
    expect_setequal(done$slurm_job_id[done$action == "deleted"],
                    c("41620445", "41644910", "41714022"))
    # Settings files are never touched.
    expect_setequal(
        list.files(dir),
        c("crew-41923955.out", "crew-41925068.out",
          sprintf("hprcc_settings_%s.txt", sessions))
    )
})

test_that("prune_targets_logs() dates a log by its content, not its mtime", {
    dir <- copy_logs()
    # Every copy has a fresh mtime, as after a scratch-refresh touch. The log
    # with no autometric data has nothing else to go on, so age it.
    Sys.setFileTime(file.path(dir, "crew-41620445.out"), as.POSIXct("2026-12-08"))
    days <- as.numeric(difftime(Sys.time(), as.POSIXct("2026-12-15"),
                                units = "days"))
    plan <- prune_targets_logs(dir, keep_days = days)
    expect_setequal(plan$slurm_job_id[plan$action == "keep"],
                    c("41923955", "41925068"))
    expect_length(list.files(dir), 5L)

    expect_error(prune_targets_logs(dir), "keep_days")
    expect_error(prune_targets_logs(dir, keep_last_runs = 1), "No runs found")
})

# explore_logs() ---------------------------------------------------------------

test_that("explore_logs() recommends from the controller the target ran on", {
    local_mocked_bindings(sacct_worker_jobs = mock_sacct())
    app <- explore_logs(fixture_logs(), targets_file = fixture_script(),
                        since = "2026-12-20")
    shiny::testServer(app, {
        session$setInputs(phase = "seurat_lean_path", time_window = c(0, 10),
                          normalize_time = FALSE)
        html <- as.character(output$recommendations$html)
        expect_match(html, "Ran on: </strong>\\s*object")
        expect_match(html, "Memory: 120 GB")
        expect_match(html, "job 41925068")
        expect_match(html, "Status: ok")
    })
})
