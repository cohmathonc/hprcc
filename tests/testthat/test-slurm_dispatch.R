test_that("collect_job_ids handles NULL", {
    expect_equal(collect_job_ids(NULL), character(0))
})

test_that("collect_job_ids extracts from single result", {
    result <- slurm_job_result(
        path = "/tmp/test.sh",
        job_id = "12345",
        status = "submitted"
    )
    expect_equal(collect_job_ids(result), "12345")
})

test_that("collect_job_ids extracts from list of results", {
    results <- list(
        slurm_job_result(path = "/tmp/a.sh", job_id = "111", status = "submitted"),
        slurm_job_result(path = "/tmp/b.sh", job_id = "222", status = "submitted"),
        slurm_job_result(path = "/tmp/c.csv", job_id = NULL, status = "complete")
    )
    ids <- collect_job_ids(results)
    expect_equal(ids, c("111", "222"))
})

test_that("collect_job_ids returns empty for complete results", {
    result <- slurm_job_result(path = "/tmp/output.csv")
    expect_equal(collect_job_ids(result), character(0))
})

test_that("collect_job_ids handles plain string", {
    expect_equal(collect_job_ids("not_a_result"), character(0))
})

test_that("get_result_path returns path for complete result", {
    result <- slurm_job_result(path = "/tmp/output.csv", status = "complete")
    expect_equal(get_result_path(result, wait = FALSE), "/tmp/output.csv")
    expect_equal(get_result_path(result, wait = TRUE), "/tmp/output.csv")
})

test_that("get_result_path returns path for result without job_id", {
    result <- slurm_job_result(path = "/tmp/test.sh", status = "submitted")
    # job_id is NULL by default in this construction... but let's be explicit
    result_no_id <- slurm_job_result(path = "/tmp/done.csv", job_id = NULL, status = "complete")
    expect_equal(get_result_path(result_no_id), "/tmp/done.csv")
})

test_that("get_result_path passes through plain strings", {
    expect_equal(get_result_path("/tmp/file.csv"), "/tmp/file.csv")
    expect_equal(get_result_path("/tmp/file.csv", wait = TRUE), "/tmp/file.csv")
})

test_that("get_result_path returns immediately with wait=FALSE", {
    result <- slurm_job_result(
        path = "/tmp/test.sh",
        job_id = "99999",
        status = "submitted"
    )
    expect_equal(get_result_path(result, wait = FALSE), "/tmp/test.sh")
})

test_that("get_slurm_working_dir extracts from result", {
    result <- slurm_job_result(
        path = "/tmp/test.sh",
        working_dir = "/scratch/user/analysis"
    )
    expect_equal(get_slurm_working_dir(result), "/scratch/user/analysis")
})

test_that("get_slurm_working_dir infers from script path", {
    expect_equal(get_slurm_working_dir("/scratch/user/job.sh"), "/scratch/user")
})

test_that("get_slurm_working_dir walks up completion_depth levels", {
    path <- "/scratch/user/sample1/outs/filtered.h5"
    expect_equal(
        get_slurm_working_dir(path, completion_depth = 1L),
        "/scratch/user/sample1"
    )
})

test_that("get_slurm_working_dir handles NULL", {
    expect_null(get_slurm_working_dir(NULL))
})

# ---------------------------------------------------------------------------
# get_result_path(wait = TRUE) stops on a final answer (haemProcessR #380)
#
# It used to compare raw squeue states and an incomplete sacct mapping against
# "complete"/"failed"/..., so OUT_OF_MEMORY, or a finished job squeue still
# listed as COMPLETED, polled until `timeout` (172800 s in haemProcessR).
# timeout = 1 below: the old code fails these tests by timing out.
# ---------------------------------------------------------------------------

squeue_left_queue <- structure(
    "slurm_load_jobs error: Invalid job id specified", status = 1L
)
fake_slurm <- function(squeue = squeue_left_queue, sacct = character(0)) {
    function(command, args = character(), ...) {
        switch(command, squeue = squeue, sacct = sacct,
               stop("unexpected system2 call: ", command))
    }
}
waiting_result <- function(job_id = "37876055") {
    slurm_job_result(path = "/tmp/job.sh", job_id = job_id,
                     status = "submitted", working_dir = "/tmp")
}

test_that("get_result_path aborts at once on an OOM kill", {
    local_mocked_bindings(system2 = fake_slurm(sacct = "OUT_OF_MEMORY"))
    expect_error(
        suppressMessages(get_result_path(waiting_result(), poll_interval = 0,
                                         timeout = 1)),
        "failed"
    )
})

test_that("get_result_path returns when squeue still lists the job as COMPLETED", {
    local_mocked_bindings(system2 = fake_slurm(squeue = "COMPLETED"))
    expect_equal(
        suppressMessages(get_result_path(waiting_result(), poll_interval = 0,
                                         timeout = 1)),
        "/tmp/job.sh"
    )
})

test_that("get_result_path rides out a short unknown spell", {
    answers <- c("running", "unknown", "unknown", "complete")
    calls <- 0L
    local_mocked_bindings(check_slurm_status = function(...) {
        calls <<- calls + 1L
        answers[calls]
    })
    expect_equal(
        suppressMessages(get_result_path(waiting_result(), poll_interval = 0,
                                         unknown_timeout = 60)),
        "/tmp/job.sh"
    )
})

test_that("get_result_path aborts on a lasting unknown instead of waiting out timeout", {
    local_mocked_bindings(system2 = fake_slurm(sacct = character(0)))
    expect_error(
        suppressMessages(get_result_path(waiting_result(), poll_interval = 0,
                                         timeout = 1, unknown_timeout = 0)),
        "Cannot determine"
    )
})

test_that("get_result_path aborts when there is no job ID to wait on", {
    # haemProcessR returns job_id = NA when a script exists but no
    # slurm-<id>.out names its job; waiting on NA could only end at timeout.
    polled <- FALSE
    local_mocked_bindings(check_slurm_status = function(...) {
        polled <<- TRUE
        "unknown"
    })
    expect_error(get_result_path(waiting_result(NA_character_), timeout = 1),
                 "no SLURM job ID")
    expect_false(polled)
})

# ---------------------------------------------------------------------------
# dispatch_with_deps() on the mapped statuses
# ---------------------------------------------------------------------------

test_that("dispatch_with_deps depends on an upstream that is still completing", {
    # Raw "completing" matched none of its branches, so no dependency was added
    # and the downstream job was submitted unchained.
    local_mocked_bindings(system2 = fake_slurm(squeue = "COMPLETING"))
    seen <- NULL
    fn <- function(path) seen <<- getOption("slurm_job_dependency")
    suppressMessages(dispatch_with_deps(fn, waiting_result("123")))
    expect_equal(seen, "afterok:123")
})

test_that("dispatch_with_deps stops on an upstream SLURM cannot account for", {
    local_mocked_bindings(check_slurm_status_confirmed = function(...) "unknown")
    called <- FALSE
    fn <- function(path) called <<- TRUE
    expect_error(dispatch_with_deps(fn, waiting_result("123")), "Cannot determine")
    expect_false(called)
})

test_that("dispatch_with_deps stops on an OOM-killed upstream", {
    local_mocked_bindings(system2 = fake_slurm(sacct = "OUT_OF_MEMORY"))
    called <- FALSE
    fn <- function(path) called <<- TRUE
    expect_error(dispatch_with_deps(fn, waiting_result("123")), "failed")
    expect_false(called)
})
