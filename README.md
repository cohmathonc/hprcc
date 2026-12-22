<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/cohmathonc/hprcc/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cohmathonc/hprcc/actions/workflows/R-CMD-check.yaml)
[![coverage](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/cohmathonc/hprcc/badges/coverage.json)](https://github.com/cohmathonc/hprcc/actions/workflows/test-coverage.yaml)
<!-- badges: end -->

# hprcc <img src="man/figures/logo.png" align="right" height="120" alt="" />
  
An R Package to simplify running analyses on City of Hope clusters _Apollo_ and _Gemini_

## Features

**hprcc** configures [targets](https://books.ropensci.org/targets/) pipelines for COH clusters _Apollo_ and _Gemini_. Targets provides a simple but powerful framework for running R code. It avoids unnecessary computation for tasks that are up to date, natively supports parallel computing and abstracts R objects as files or cloud objects. The [autometric](https://wlandau.github.io/autometric/) package is used to gather resource usage metrics on the SLURM cluster.

You can easily configure your own SLURM resource requests (CPU, RAM, walltime) to run multiprocessor jobs on cluster nodes with `create_controller()` or use pre-configured shortcuts according to the job type:

| Job Type          | CPUs | Memory (GB) | Time (minutes) | Partition         |
|-------------------|------|-------------|----------------|-------------------|
| tiny              | 2    | 8           | 60             | compute           |
| small             | 2    | 20          | 360            | compute           |
| medium            | 4    | 40          | 360            | compute           |
| large             | 8    | 80          | 360            | compute           |
| large_mem         | 8    | 100         | 480            | compute           |
| large_mem_2x^‡^   | 8    | 250 / 200   | 720            | compute           |
| large_mem_3x^‡^   | 8    | 550 / 450   | 720            | compute           |
| long              | 4    | 100         | 1440           | compute           |
| large_mem_xl      | 8    | 600         | 2160           | bigmem            |
| xlarge            | 20   | 200         | 720            | compute           |
| huge              | 40   | 200         | 720            | compute           |
| gpu_medium^†^     | 4    | 60          | 120            | gpu-a100,gpu-v100 |
| gpu_large^†^      | 8    | 120         | 240            | gpu-a100,gpu-v100 |

^†^ GPUs only available on _Gemini_

^‡^ Memory differs per cluster to stay inside each one's node sizes.
`large_mem_2x` is 250 GB on _Gemini_ / 200 GB on _Apollo_ (apollo has 20 nodes at
239 GB a 250 GB request would exclude); `large_mem_3x` is 550 GB / 450 GB
(apollo has only 10 nodes at >=488 GB).

Use `large_mem_2x` up to ~250 GB, `large_mem_3x` up to ~550 GB, and `long` for targets running more
than 8 hours without needing much memory. Reserve `large_mem_xl` for work
genuinely above 550 GB — it is the only tier that leaves the general partition
(`bigmem` has 5 nodes against `compute`'s 85), so jobs there can queue for days.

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
