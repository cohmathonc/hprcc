# hprcc: orientation for agents

hprcc runs R `targets` pipelines on City of Hope's SLURM clusters, Gemini and
Apollo. Each target runs on a crew worker, a SLURM job inside the cluster's
R/Bioconductor Singularity image. hprcc also submits and tracks plain SLURM
jobs for tools outside R. This file installs with the package:
`system.file("AGENTS.md", package = "hprcc")`. Help pages are reachable with
`?topic`, but the R sources are not: an install is binary, so there is
nothing to grep.

## Main entry points

- **Resource tiers.** `library(hprcc)` in `_targets.R` sets up the controllers.
  Use a tier as a target's resources: `tar_target(x, f(), resources = large_mem)`.
  Untiered targets run on `small`.
  - `slurm_tiers()` lists every tier with the CPUs, memory, walltime and
    partition actually in effect on this cluster. Use it, not a table. Tier
    objects are opaque, and `str()` or `deparse()` will not show the memory.
  - Memory and CPUs are separate tiers. After an OOM, go up the memory ladder:
    `large_mem` (100 GB), `large_mem_2x`, `large_mem_3x`, then `large_mem_xl`.
    `xlarge` and `huge` add CPUs, not memory, so they do not fix an OOM.
  - `large_mem_xl` is the only tier on `bigmem`, a handful of nodes, where jobs
    can queue for days. Reach for it last.
  - `long` and `extra_long` are for slow targets that need little memory.
- **Custom controllers.** `add_controller(name, slurm_cpus, slurm_mem_gigabytes,
  slurm_walltime_minutes, ...)` adds a tier when none fits.
- **Tools outside R.** `run_singularity_job()` and `run_slurm_job()` submit a
  SLURM job and return at once with a `slurm_job_result` ("fire and track").
  Give them `deployment = "main"` and `cue = tar_cue(mode = "always")`.
  - `get_result_path(result, wait = TRUE)` is the barrier target. It polls
    SLURM until the job completes, and aborts when the job fails.
  - `dispatch_with_deps()` chains jobs with `--dependency=afterok`.
  - `check_slurm_status()` returns one of a fixed set of statuses. See its
    help page for the set.
- **Paths.** `work_dir()` is the cluster's working root (per-user scratch on
  Gemini). `nf_workdir()` is the Nextflow work directory.
- **Configuration.** `?"package-options"` lists every option, its environment
  variable and its per-cluster default.

## Gotchas that cost hours

- **The `_targets.R` session's environment variables and options do not
  reach workers.** `Sys.setenv()` and `options()` in `_targets.R`, or before
  `tar_make()`, change only the main R process. Workers are fresh R processes
  started by SLURM. On Gemini, sbatch also goes over ssh, so the submitting
  process's environment does not cross either.
  - Set what workers need where they read it: inside the target's command, in a
    `tar_hook_before()`, or in the project's `.Renviron`. Worker jobs `cd` into
    the project directory before starting R, so that file is read.
  - Only the variables hprcc passes explicitly reach the container: `R_LIBS`,
    `R_LIBS_SITE`, `R_PARALLELLY_AVAILABLECORES_METHODS` and
    `HPRCC_TARGETS_STORE_BASE`.
- **Workers need `crew` in the worker library.** That library is `R_LIBS_SITE`,
  or the `hprcc.r_libs_site` option. Without `crew`, every worker dies at
  startup and `tar_make()` waits with no output and no failed targets. hprcc
  warns about this at load.
- **`inst/extdata/*_crew.R` are examples, not the live configuration.** The
  live tiers are built at load, and `slurm_tiers()` reads them.

## Pinning a version

Releases change defaults, including tiers, images and status handling, so
pipelines should pin the version they were validated with. Read `NEWS.md` (or
`news(package = "hprcc")`) before bumping.

```r
pak::pak("cohmathonc/hprcc@v0.2.1")    # a release tag
pak::pak("cohmathonc/hprcc@<commit>")  # any commit, when the version is untagged
renv::install("cohmathonc/hprcc@v0.2.1")
```

Check what is loaded with `packageVersion("hprcc")`.
