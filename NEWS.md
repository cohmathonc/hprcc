# hprcc 0.3.0

## SLURM statuses are one finite, documented set (haemProcessR #380)

`check_slurm_status()` returned `squeue`'s state raw and lower-cased
(`"completing"`, `"configuring"`, `"completed"`, `"out_of_memory"`, ...),
outside its documented return set, and its `sacct` mapping did not know
`OUT_OF_MEMORY`, `NODE_FAIL`, `BOOT_FAIL`, `DEADLINE` or `PREEMPTED`, which
sacct reports as their own strings rather than `FAILED`. Callers matching the
documented set missed them: `get_result_path(wait = TRUE)` polled an
OOM-killed job, or a finished job squeue still listed as `COMPLETED`, until
`timeout`, and `dispatch_with_deps()` submitted downstream jobs with no
dependency on an upstream that was still completing.

* New `map_slurm_state()`: the one table from raw SLURM states to
  `"pending"`, `"running"`, `"complete"`, `"failed"`, `"cancelled"`,
  `"timeout"` or `"unknown"`, ported from haemProcessR's #194 fix. It handles
  sacct's `"CANCELLED by <uid>"` and its truncated `"OUT_OF_ME+"`. A state not
  in the table is `"unknown"` with a warning naming it, never a guess.
  `?map_slurm_state` shows the full table.
* `check_slurm_status()` maps both `squeue` and `sacct` answers through it,
  asks sacct with `-P` so states arrive untruncated, and returns `"unknown"`
  instead of erroring when the commands cannot run.
* New `check_slurm_status_confirmed()` retries an `"unknown"` answer before
  believing it, so a transient squeue/sacct failure is not read as a lost job.
* New `latest_slurm_job_id()`: the newest `slurm-<id>.out` in a directory by
  numeric ID. `run_slurm_job()` took the maximum as text, which picks
  `slurm-9999999` over `slurm-10000000`.

## Behaviour changes

* `get_result_path(wait = TRUE)` aborts at once on `"failed"`, `"cancelled"`
  or `"timeout"`, which now include OOM and the other terminal states. It
  rides out `"unknown"` but aborts once it has lasted `unknown_timeout`
  seconds (new argument, default 600) rather than waiting out `timeout`. A
  result with an `NA` or empty `job_id` aborts at once, since there is no job
  to poll.
* `dispatch_with_deps()` checks upstream jobs with
  `check_slurm_status_confirmed()` and aborts if one is still `"unknown"`.
  Before, an unknown upstream matched no branch, so the downstream function
  ran at once with no dependency.
* `run_slurm_job()` confirms an existing job's status before deciding whether
  to resubmit.

## Coverage is reported in CI, not by Codecov

The `test-coverage` check failed on every pull request: Codecov refused the
upload ("Token required because branch is protected") and the repo has no
token. The workflow now writes the coverage total and a per-file table to the
job summary and keeps the HTML report as the `coverage-report` artifact; it
fails only when a test fails. On each push to `main` the README coverage badge
is refreshed from a `badges` branch, using the workflow's own token, so no
secret is needed.

## The default worker image is rbiocverse (#35)

On apollo and gemini, with no `hprcc.singularity_container` option and no
`SINGULARITY_CONTAINER`, the worker image is now
`rbiocverse_$BIOCONDUCTOR_VERSION.sif`, the current standard image. It used to
be `vscode-rbioc_$BIOCONDUCTOR_VERSION.sif`, a distinct and older image, so
projects had to override the container to get the standard environment. The
legacy name remains the fallback for versions with no rbiocverse image
(3.17-3.19 on gemini), and a version with neither now warns. The option and
environment variable keep their precedence.

## `inst/AGENTS.md` (#32)

A short orientation file for agents that installs with the package, at
`system.file("AGENTS.md", package = "hprcc")`. It lists the entry points and
the gotchas that cost hours, and explains how to pin a version.

## `choose_gpu_partition()` warns when it cannot compare queues (#46)

If `sinfo` or `squeue` failed, it returned `"gpu-a100"` without a word, so a
fallback looked exactly like a decision. It now warns, naming the command that
failed, before falling back. A non-zero exit counts as a failure; an empty
pending queue does not.

Its choice is otherwise unchanged. Six months of our GPU jobs (sacct) were too
thin to judge it: the jobs it routed never overlapped in time with our own A100
jobs, so there is nothing like-for-like to compare. See `?choose_gpu_partition`
for the measurements.

## `gpu_medium` and `gpu_large` can start workers (#46)

Both tiers named the partition `"gpu-a100,gpu-v100"`, which gemini rejects
("Submitting to multiple partitions simultaneously is not allowed"), so neither
could ever start a worker; sacct shows none did between 2026-06 and 2026-12. They
now use `gpu-a100`.

## Log tooling serves custom controllers (#52)

`summarize_resource_usage()`, `print_resource_recommendations()` and
`explore_logs()` reported most targets of a real pipeline as `unknown` (52 of
63 in haemProcessR), because the target-to-controller mapping regex-parsed one
targets file. They now:

* **Map each target to the controller it ran on**, from SLURM's record of the
  worker job (`crew-worker-<controller>-<hash>`, via `sacct`), falling back to
  what `targets::tar_manifest()` resolves from the script: custom controllers
  from `add_controller()`, tiers in a sourced file, variables named differently
  from their controller, and the `tar_option_set(resources = )` default. A
  script that cannot be manifested is now an error, not a column of `unknown`.
* **Evaluate custom controllers with their real resources** (sacct's CPUs,
  memory and time limit for the job, or the controller group's definition), and
  recommend from every controller the pipeline defines, not a hard-coded list
  of presets. That list was stale (it gave `large_mem` 800 GB; the tier has
  100 GB) and is gone.
* Count **child-process memory**: autometric sees only the worker's R process,
  so a job's peak is now the larger of autometric's and SLURM's MaxRSS (a
  4-process target measured 4.6 GB by autometric and 24 GB by MaxRSS).
* Report **where each peak came from**: `peak_job_id`, `peak_time` and
  `peak_job_state` (e.g. `OUT_OF_MEMORY`), plus `n_jobs`, `script_controller`
  and `controller_source`.
* Take **`since`, `until` and `job_ids`**, as does `read_targets_logs()`, so a
  summary can cover one run instead of every log in the directory.
* Say which targets run on the main process: `deployment = "main"` targets
  have no autometric log, now documented and listed in
  `attr(x, "main_targets")`.

New `prune_targets_logs()` deletes old worker logs by age (`keep_days`, dated
by the log's content, not its mtime) or by run (`keep_last_runs`). It is a dry
run unless `dry_run = FALSE`.

`read_targets_logs()` parses all logs in one pass, skips a truncated
autometric line instead of failing (and silently dropping) the whole file, and
adds a `timestamp` column (absolute time). `time` is still relative to each
file's first sample.

### Breaking changes

* `peak_memory_gb` is now GiB (bytes / 1024^3, SLURM's `G`), so it compares
  directly with a controller's memory. It was bytes / 1.024e9, about 4.6%
  higher: haemProcessR's `seurat_merged_lean` OOM peak read 261 "GB" and is
  249 GiB.
* `peak_cpu_pct` is now load relative to ONE core (autometric's `core`: 200 =
  two cores busy), as its documentation always said. It used `cpu`, relative to
  every core on the node, so it was near 2% for a busy single-threaded target
  and could never ask for more than one CPU. `explore_logs()`'s CPU plot and
  tables use `core` too.
* `peak_cpu_pct` is taken from the jobs on the current controller only (CPU is
  capped by each job's allocation), while memory and run time use every job in
  the window.
* `summarize_resource_usage()` gains columns; the old ones keep their names.
  `print_resource_recommendations()` passes `...` to it.
* The `callr` package is now imported (it was already a dependency of
  `targets`).

# hprcc 0.2.6

## `slurm_tiers()` (#31)

Lists the resource tiers as a data frame, read from the live controllers, so
it shows the values actually in effect on this cluster. Filter by name, or by
`min_memory_gb` to find which tiers can hold a given amount of memory.

## Worker-library check (#31)

At load, hprcc warns if the worker library (`R_LIBS_SITE` /
`hprcc.r_libs_site`) has no `crew`. Without it every crew worker dies at
startup and `tar_make()` waits with no output.

## `add_controller()` accepts `slurm_workers` (#36)

Custom controllers are no longer fixed at 350 workers.

# hprcc 0.2.5

## `crashes_max` defaults to 2, not crew's 5 (#38)

`create_controller()` and `add_controller()` take a new `crashes_max`
argument, passed to `crew.cluster::crew_controller_slurm()`. It defaults to
`2L`. crew changes no resources between attempts, so a retry only helps a
transient SLURM or network blip; against a deterministic failure such as OOM,
each of crew's default 5 retries was a wasted allocation. All built-in tiers
now use 2.

# hprcc 0.2.4

## `run_slurm_job()` asks SLURM before resubmitting (#39)

`run_slurm_job()` used to decide whether a job was already live from the
files in its working directory alone. If the script was missing, or a pending
job had not yet written its `slurm-<id>.out`, it submitted a second copy of a
running job. It now asks SLURM first, via the new `find_live_slurm_job()`,
for a live job with the same name AND the same working directory. A name only
has to be unique per directory, as before. Scripts now set
`#SBATCH --chdir=<working_dir>` so SLURM records that directory. The file checks remain as the fallback, and still
handle finished and failed jobs. Off-cluster, where `squeue` does not exist,
behaviour is unchanged.

# hprcc 0.2.3

## `work_dir()` and `nf_workdir()`

Cluster-aware path helpers, so downstream packages stop hardcoding
`/scratch/someone/...` into function defaults (which makes them usable only by
the account that wrote them).

Deliberately **not** named `scratch_dir()`: the two clusters do not share that
concept. gemini's working root is genuinely per-user (`/scratch/{user}`), while
apollo's is a shared lab directory with no per-user component. A function
promising "per-user scratch" would be wrong on apollo, so the name describes what
it actually is - the cluster's working-data root.

`nf_workdir()` returns Nextflow's `workDir` as a **sibling** of the nf-core run
directory. gemini already worked that way and its path is unchanged, so in-flight
runs and `-resume` are unaffected. apollo previously nested it inside the run
directory with a redundant `/net/nfs-irwrsrchnas01` NFS prefix; that is now
harmonised to the sibling arrangement.

Both honour an option then an env var (`hprcc.work_dir` / `HPRCC_WORK_DIR`)
before falling back to the cluster default.

# hprcc 0.2.2

## `extra_long` (4 CPUs, 100 GB, 72h, `compute`)

`long` with three days instead of one. Added after a single SCTransform branch
ran 23h+ at 99% CPU and was killed at `long`'s 24h ceiling, discarding the whole
branch (haemProcessR#136).

`long` was sized from a measured peak of 712 min. That sample missed the tail:
the killed branch reached 1387 min and had not finished.

The 24h ceiling was never a cluster limit - `compute` has
`MaxTime=14-00:00:00`, and no QOS caps it lower. It was a tier gap.

4320 min is deliberately loose rather than a tight fit around the 1387 min
observed, because **runtime here is not predictable from data size**. Across 15
libraries from one cohort, cell count against runtime gave Pearson r = -0.167
(Spearman -0.082): 12,197 cells took 1h48m while 12,386 cells took 11h51m, and
the largest library at 19,127 cells finished in 3h. Output object size was
likewise uninformative (1.8x spread against >12x runtime spread, and
non-monotonic). Until a real cost driver is identified (haemProcessR#135),
headroom is the only defence available.

Same shape as `long` otherwise - 4 CPUs and 100 GB - because the work this
targets is single-threaded and modest in memory; it needs hours, not resources.

## `add_controller()` gains `tasks_max`

0.2.0 added `tasks_max = 1L` to `create_controller()` but not to
`add_controller()`, which wraps it. Custom controllers therefore inherited the
safe default and behaved correctly, but callers could not override it and
nothing in `add_controller()`'s documentation said so - leaving the impression
that custom controllers could not set it at all. Now an explicit argument,
defaulting to `1L`, and documented with the reason it matters.

# hprcc 0.2.1

- **`large_mem_3x`** (8 CPUs, 550 GB gemini / 450 GB apollo, 12h, `compute`).
  Added after a second pipeline (`DCD.umass_kent.2025`) reported measured peaks
  of 437.4 GB and 252 GB - real demand between `large_mem_2x`'s 250 GB and
  `large_mem_xl`'s 600 GB, which only the bigmem tier spanned. Their cost was
  concrete: bigmem fully allocated with 10+ queued and a six-day estimated
  start, for work that would have run immediately on `compute`.

  0.2.0's notes claimed nothing needed more than 250 GB. That was true of the
  pipeline it was measured on and wrong as a generalisation.

# hprcc 0.2.0

## Breaking: one task per worker by default (`tasks_max = 1L`)

`create_controller()` gains a `tasks_max` argument, defaulting to `1L`. It was
previously unset, so it took `crew`'s default of `Inf` and a worker kept
accepting targets until it idled out or SLURM killed it at the walltime.

That silently discarded work. A worker would finish target A, start target B, and
be killed mid-B - so B's hours were lost and it had to be redone on a later
worker. Observed on a scRNA-seq pipeline where **all 6 workers** on a 12-hour
SCTransform step ended `FAILED` rather than `COMPLETED`, each part-way through a
second task. It also makes `slurm_walltime_minutes` mean what it says: a
*per-task* limit rather than a per-worker budget shared across an unknown number
of tasks.

Raise it explicitly for many short targets, where process startup dominates and
no single target approaches the walltime.

## Also in this release

`create_controller()`'s singularity invocation now sets `R_LIBS` alongside the
existing `R_LIBS_SITE`, putting the bioc library ahead of the container's baked-in
`/usr/local/lib/R/site-library`. That library ships a stale `rlang` (1.1.6) which
otherwise shadows the newer one and breaks packages requiring >= 1.1.7 with
`namespace 'rlang' 1.1.6 is already loaded`.

## New resource tiers (closes #33)

Two gaps in the catalogue, both sized from measured `MaxRSS` across 1082 crew
workers rather than estimated:

- **`large_mem_2x`** (8 CPUs, 250 GB gemini / 200 GB apollo, 12h) - fills the
  100 GB to 600 GB hole. Measured p99 was 220 GB and the highest per-target peak
  139 GB, so this covers the real tail without leaving the general partition.
  Previously any target over 100 GB had to jump 6x *and* move to `bigmem`.
- **`long`** (4 CPUs, 100 GB, 24h) - for long-running targets that are not
  memory-hungry. Stock walltimes topped out at 480 min on `compute`, so a
  12-hour step was forced onto `large_mem_xl` purely for its duration, dragging a
  600 GB `bigmem` reservation with it and triggering `MaxMemoryPerAccount`
  throttling for the rest of the pipeline. 4 CPUs because the motivating workload
  measured 49.8% of *one* core; many Seurat/Bioconductor steps are effectively
  single-threaded, and over-requesting CPUs inflates the billing weight that
  drives account limits.

`large_mem_2x` is cluster-gated, following the precedent of the GPU checks: node
memory differs between clusters, so a tier that schedules widely on one can be a
scarcity trap on the other. On apollo's `all` partition, 250 GB would exclude the
20 nodes at 239 GB and leave only 10 candidates; 200 GB keeps all 30.

# hprcc 0.1.0

- Add `large_mem_xl` controller (8 CPUs, 600 GB, 12h, bigmem) for very large scRNA-seq objects
- Tune `large_mem`: 8 CPUs, 100 GB RAM, 8h wall on compute — uses all cores for glmGamPoi parallelism; drops explicit bigmem since 100 GB fits compute nodes
- Extend wall time for `xlarge` (6→12h) and `huge` (2→12h) on compute partition
- Add Partition column to resource table in README and docs

# hprcc 0.0.4

- Fix SLURM log paths: respect `options(hprcc.slurm_logs = TRUE)` set before `library(hprcc)`
- Fix SLURM log paths: use `getwd()` instead of `here::here()` to avoid wrong project root detection
- Fix SLURM log paths: handle absolute and tilde paths from `tar_path_store()` correctly

# hprcc 0.0.3

- cd to folder containing target store in SLURM script

# hprcc 0.0.2

- bug fixes

# hprcc 0.0.1

- explore_logs() Shiny app with controller recommendations
- moved to <https://cgt.coh.org/hprcc>

# hprcc 0.0.0.9008

- multiple bug fixes

# hprcc 0.0.0.9007

- multiple bug fixes

# hprcc 0.0.0.9006

- update to new crew.cluster syntax

# hprcc 0.0.0.9005

- add support for gpu queue on _Gemini_

# hprcc 0.0.0.9004

- Use .onAttach() instead of .onLoad() by @drejom in <https://github.com/cohmathonc/hprcc/pull/8>
- Fix for gemini login nodes by @drejom in <https://github.com/cohmathonc/hprcc/pull/7>
- added template scripts for Apollo and Gemini in `extdata`

# hprcc 0.0.0.9003

- refactored package options: can be set via options() in _targets.R, environment variables or cluster specific defaults.

# hprcc 0.0.0.9002

- Moved to cohmathonc/hprcc
- package website published (<http://hprcc.coh.org/user-guide/rbioc/hprcc/>)
