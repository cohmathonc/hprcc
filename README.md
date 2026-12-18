<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/cohmathonc/hprcc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cohmathonc/hprcc/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

# hprcc <img src="man/figures/logo.png" align="right" height="120" alt="" />
  
An R Package to simplify running analyses on City of Hope clusters _Apollo_ and _Gemini_

## Features

**hprcc** configures [targets](https://books.ropensci.org/targets/) pipelines for COH clusters _Apollo_ and _Gemini_. Targets provides a simple but powerful framework for running R code. It avoids unnecessary computation for tasks that are up to date, natively supports parallel computing and abstracts R objects as files or cloud objects. The [autometric](https://wlandau.github.io/autometric/) package is used to gather resource usage metrics on the SLURM cluster.

Use a pre-configured tier when it fits the job, or build your own controller with `add_controller()` when it doesn't (see [Presets or a custom controller](#presets-or-a-custom-controller)). The presets:

| Job Type          | CPUs | Memory (GB) | Time (minutes) | Partition         |
|-------------------|------|-------------|----------------|-------------------|
| tiny              | 2    | 8           | 30             | compute           |
| small             | 2    | 20          | 120            | compute           |
| medium            | 4    | 40          | 120            | compute           |
| large             | 8    | 80          | 120            | compute           |
| large_mem         | 8    | 100         | 120            | compute           |
| large_mem_2x^‡^   | 8    | 250 / 200   | 480            | compute           |
| large_mem_3x^‡^   | 8    | 550 / 450   | 480            | compute           |
| long              | 4    | 100         | 1440           | compute           |
| extra_long        | 4    | 100         | 4320           | compute           |
| large_mem_xl      | 8    | 600         | 2160           | bigmem            |
| xlarge            | 20   | 200         | 120            | compute           |
| huge              | 40   | 200         | 120            | compute           |
| gpu_medium^†^     | 4    | 60          | 120            | gpu-a100,gpu-v100 |
| gpu_large^†^      | 8    | 120         | 240            | gpu-a100,gpu-v100 |

^†^ GPUs only available on _Gemini_

^‡^ Memory differs per cluster to stay inside each one's node sizes.
`large_mem_2x` is 250 GB on _Gemini_ / 200 GB on _Apollo_ (apollo has 20 nodes at
239 GB a 250 GB request would exclude); `large_mem_3x` is 550 GB / 450 GB
(apollo has only 10 nodes at >=488 GB).

Use `large_mem_2x` up to ~250 GB, `large_mem_3x` up to ~550 GB, and `long` for targets running
longer than their tier allows without needing much memory. Reserve `large_mem_xl` for work
genuinely above 550 GB — it is the only tier that leaves the general partition
(`bigmem` has 5 nodes against `compute`'s 85), so jobs there can queue for days.

Every crew worker is its own SLURM job and reserves its tier's whole walltime,
so walltimes are sized from measurement rather than rounded up: six months of
workers (#45) showed most targets on the 6 h tiers finishing in about a minute.
The general tiers are now 2 h and the 250/550 GB tiers 8 h, which also keeps
them in gemini's `cshort` QOS (jobs over 8 h move to `cmedium`, which has
per-account caps). Call `slurm_tiers()` for the values in effect.

### Presets or a custom controller

The presets are a convenience, not a catalogue: a small set of general shapes.
When a target doesn't fit one, build a controller for it in `_targets.R`, after
`library(hprcc)`, rather than stretching a preset:

```r
library(hprcc)

# A project-specific controller, sized from the target's measured runtime
singler <- add_controller(
    "singler",
    slurm_cpus = 8L,
    slurm_mem_gigabytes = 80L,
    slurm_walltime_minutes = 960L    # ~3x the slowest branch (5.3 h)
)

# Override a preset: anything not given keeps the preset's value, and every
# target with `resources = small` uses the new walltime
add_controller("small", slurm_walltime_minutes = 60L, replace = TRUE)

list(
    tar_target(labels, annotate(sce), pattern = map(sce), resources = singler),
    tar_target(summary, summarise(labels), resources = small)
)
```

`add_controller()` takes CPUs, memory, walltime, partition, `slurm_workers`,
`tasks_max` and `seconds_idle`, with the presets' defaults for anything you leave
out. Keep `tasks_max = 1` (one target per worker, so the walltime is a per-target
limit) unless you have many short targets: then `tasks_max > 1` with a lower
`slurm_workers` lets workers share them, and hprcc stops each worker taking new
targets after a third of its walltime so none is started too late to finish.

For a complete list of configurable settings refer to the [package options](reference/package-options.html).

## Usage

Load the library via `_targets.R` and set resources within `targets::tar_target()` steps. By default, all targets will run on the cluster with a `small` allocation.

```
library(targets)
tar_script({
    options(hprcc.slurm_log=TRUE)
    library(hprcc)
    list(
        tar_target(y1, 1 + 1, deployment = "main"),
        tar_target(y2, 1 + 1, resources = tiny),
        tar_target(z, y1 + y2, resources = small)
    )}, ask = FALSE)
tar_make()
```

## Installation

To install this package, you can use the `remotes` package in R:

```r
if (!require("remotes")) install.packages("remotes")
remotes::install_github("cohmathonc/hprcc")
```

Or the development version:

```r
remotes::install_github("cohmathonc/hprcc", ref = "dev")
```

## Contributing

Contributions are welcome! If you have any suggestions for improvements or new features, please feel free to open an issue or submit a pull request.
