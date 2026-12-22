test_that("check_slurm_status handles NULL/NA/empty input", {
    expect_equal(check_slurm_status(NULL), "unknown")
    expect_equal(check_slurm_status(NA), "unknown")
    expect_equal(check_slurm_status(""), "unknown")
})

test_that("verify_completion_files passes for non-slurm_job_result", {
    expect_invisible(verify_completion_files("plain_string"))
    expect_invisible(verify_completion_files(list(a = 1)))
})

test_that("verify_completion_files passes when no completion_files", {
    result <- slurm_job_result(
        path = "/tmp/test.sh",
        job_id = "12345",
        status = "submitted",
        completion_files = NULL
    )
    expect_invisible(verify_completion_files(result))
})

test_that("verify_completion_files passes when no job_id", {
    result <- slurm_job_result(
        path = "/tmp/output.csv",
        job_id = NULL,
        status = "complete",
        completion_files = "/tmp/output.csv"
    )
    expect_invisible(verify_completion_files(result))
})

test_that("verify_completion_files handles list of results", {
    results <- list(
        slurm_job_result(path = "/tmp/a.csv", completion_files = NULL),
        slurm_job_result(path = "/tmp/b.csv", completion_files = NULL)
    )
    expect_invisible(verify_completion_files(results))
})

# ---------------------------------------------------------------------------
# The SLURM state mapping (haemProcessR #380, porting its #194 fix)
#
# Inputs below are real squeue/sacct output captured on gemini, 2026-12-18:
#   squeue -j <finished job> -h -o %T
#       -> "slurm_load_jobs error: Invalid job id specified", exit status 1
#   sacct -j <id> -n -o State -X       (default width: truncated, padded)
#       -> "OUT_OF_ME+ ", "CANCELLED+ ", "   TIMEOUT "
#   sacct -j <id> -n -X -P -o State    (what check_slurm_status() runs)
#       -> "OUT_OF_MEMORY", "CANCELLED by <uid>", "TIMEOUT"
#   sacct for an id it has never seen  -> no output, exit status 0
# ---------------------------------------------------------------------------

squeue_left_queue <- structure(
    "slurm_load_jobs error: Invalid job id specified", status = 1L
)

# A system2() stand-in answering squeue and sacct with canned output. Anything
# else (sbatch above all) is an error, so a test can never submit a real job.
fake_slurm <- function(squeue = squeue_left_queue, sacct = character(0)) {
    function(command, args = character(), ...) {
        switch(command,
            squeue = squeue,
            sacct  = sacct,
            stop("unexpected system2 call: ", command)
        )
    }
}

test_that("sacct's terminal states map to failed, not unknown", {
    # sacct reports these as their own strings, not FAILED. Unmapped, they were
    # "unknown", which get_result_path() polled until timeout and haemProcessR
    # read as success (#194; OOM is how its jobs actually die).
    for (state in c("OUT_OF_MEMORY", "NODE_FAIL", "BOOT_FAIL", "DEADLINE",
                    "PREEMPTED")) {
        expect_equal(map_slurm_state(state), "failed", info = state)
    }
})

test_that("sacct's default truncated and padded output maps", {
    expect_equal(
        map_slurm_state(c("OUT_OF_ME+ ", "CANCELLED+ ", "   TIMEOUT ",
                          "CANCELLED by 12345", "COMPLETED")),
        c("failed", "cancelled", "timeout", "cancelled", "complete")
    )
})

test_that("states squeue used to leak raw now map (#380)", {
    expect_equal(
        map_slurm_state(c("COMPLETING", "CONFIGURING", "COMPLETED",
                          "OUT_OF_MEMORY", "SUSPENDED", "REQUEUED")),
        c("running", "pending", "complete", "failed", "pending", "pending")
    )
})

test_that("an unrecognised state is unknown, with a warning naming it", {
    expect_warning(
        expect_equal(map_slurm_state("SOME_NEW_STATE"), "unknown"),
        "SOME_NEW_STATE"
    )
    # An ambiguous truncation is not guessed at.
    expect_warning(expect_equal(map_slurm_state("RE+"), "unknown"))
    # No answer at all is unknown without a warning.
    expect_no_warning(expect_equal(map_slurm_state(c("", NA)), c("unknown", "unknown")))
})

test_that("check_slurm_status maps squeue's answer", {
    local_mocked_bindings(system2 = fake_slurm(squeue = "COMPLETING"))
    expect_equal(check_slurm_status("41871383"), "running")

    # A job squeue still lists in its finished window.
    local_mocked_bindings(system2 = fake_slurm(squeue = "OUT_OF_MEMORY"))
    expect_equal(check_slurm_status("41871383"), "failed")
})

test_that("check_slurm_status falls back to sacct once the job has left squeue", {
    local_mocked_bindings(system2 = fake_slurm(sacct = "OUT_OF_MEMORY"))
    expect_equal(check_slurm_status("37876055_1"), "failed")

    local_mocked_bindings(system2 = fake_slurm(sacct = "CANCELLED by 12345"))
    expect_equal(check_slurm_status("37443948"), "cancelled")
})

test_that("no answer from SLURM is unknown, never a guess", {
    # sacct has never heard of the id.
    local_mocked_bindings(system2 = fake_slurm(sacct = character(0)))
    expect_equal(check_slurm_status("1"), "unknown")

    # Off the cluster: neither command exists.
    local_mocked_bindings(system2 = function(...) stop("error in running command"))
    expect_equal(check_slurm_status("1"), "unknown")
})

test_that("check_slurm_status_confirmed retries only an indeterminate answer", {
    answers <- c("unknown", "unknown", "running")
    calls <- 0L
    local_mocked_bindings(check_slurm_status = function(...) {
        calls <<- calls + 1L
        answers[calls]
    })
    expect_equal(
        suppressMessages(check_slurm_status_confirmed("1", retries = 2L, wait = 0)),
        "running"
    )
    expect_equal(calls, 3L)
})

test_that("check_slurm_status_confirmed returns a definite answer at once", {
    calls <- 0L
    local_mocked_bindings(check_slurm_status = function(...) {
        calls <<- calls + 1L
        "failed"
    })
    expect_equal(check_slurm_status_confirmed("1", wait = 0), "failed")
    expect_equal(calls, 1L)
})

test_that("a persistently unknown answer stays unknown", {
    local_mocked_bindings(check_slurm_status = function(...) "unknown")
    expect_equal(check_slurm_status_confirmed("1", retries = 2L, wait = 0), "unknown")
})

test_that("latest_slurm_job_id picks the newest job by number, not text", {
    dir <- withr::local_tempdir()
    file.create(file.path(dir, c("slurm-9999999.out", "slurm-10000000.out",
                                 "notes.out")))
    expect_equal(latest_slurm_job_id(dir), "10000000")
    expect_equal(latest_slurm_job_id(withr::local_tempdir()), NA_character_)
})
