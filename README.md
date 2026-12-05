
<!-- README.md is generated from README.Rmd. Please edit that file -->

# amltargets

<!-- badges: start -->

![lifecycle](https://img.shields.io/badge/lifecycle-experimental-orange)
<!-- badges: end -->

`amltargets` extends `targets` with a single high-leverage factory,
`tar_aml_job()`, to offload expensive targets to Azure Machine Learning
(Azure ML) compute clusters.

The package keeps your normal `targets` workflow while adding:

  - Asynchronous Azure ML command job submission
  - Polling and status tracking from your local R session
  - Resume after interruption using JSON run tokens in
    `_targets/azure_tokens/`
  - Hybrid execution where only selected targets run in Azure ML

## Why amltargets?

If your pipeline has a few targets that are too heavy for a laptop but
the rest is fast locally, `amltargets` gives you a clean split:

  - Keep lightweight orchestration local with `targets`
  - Send expensive compute to Azure ML clusters
  - Preserve static dependency analysis and normal `targets` ergonomics

## Installation

Install from GitHub with `pak` (recommended):

``` r
# install.packages("pak")
pak::pak("jeffery-leirness/amltargets")
```

## Prerequisites

Before running `tar_aml_job()`, make sure you have:

  - Azure CLI installed and authenticated (`az login`)
  - An Azure ML workspace and compute cluster
  - A registered Azure ML environment containing R and your dependencies
  - A datastore folder holding one targets store per project, for
    example: `azureml://datastores/workspaceblobstore/paths/pipeline/`
    (the `TAR_PROJECT` name, default `main`, is appended)

Set job settings once in `.Renviron`. They are read when targets run, so
changing them does not invalidate targets:

``` ini
AZURE_RESOURCE_GROUP=my-resource-group
AZURE_ML_WORKSPACE=my-ml-workspace
AMLTARGETS_CLUSTER=gpu-cluster
AMLTARGETS_DATASTORE_URI=azureml://datastores/workspaceblobstore/paths/pipeline/
```

### Shared `_targets` store

Use `tar_aml_setup()` instead of a manual `az ml datastore mount` +
symlink step. It mounts blob storage, establishes parity symlinks, and
downloads cloud metadata into your local session in one call. See
[Sharing the `_targets`
store](https://jeffery-leirness.github.io/amltargets/articles/amltargets-run.html#sharing-the-_targets-store-between-local-and-cluster)
in the vignette for the full workflow.

## Usage

Use `tar_aml_job()` anywhere you would normally use
`targets::tar_target()` for compute-heavy steps.

``` r
library(targets)
library(amltargets)

list(
  tar_target(raw_data, mtcars),

  tar_target(
    splits,
    {
      set.seed(123)
      train_idx <- sample(seq_len(nrow(raw_data)), floor(0.8 * nrow(raw_data)))
      list(
        train = raw_data[train_idx, ],
        test = raw_data[-train_idx, ]
      )
    }
  ),

  tar_aml_job(
    model_fit,
    lm(mpg ~ wt + cyl, data = splits$train),
    environment = "azureml:r-tidyverse@latest"
  ),

  tar_target(
    mse,
    {
      preds <- predict(model_fit, newdata = splits$test)
      mean((splits$test$mpg - preds)^2)
    }
  )
)
```

Run as usual:

``` r
tar_make()
```

## Execution modes

At runtime, the orchestrator automatically selects one mode:

  - Hybrid (default): submit to Azure ML and poll until terminal state
  - Cluster mode: if `AZUREML_RUN_ID` is set, evaluate directly
    on-cluster
  - Forced local mode: if `TAR_AZURE_ML_LOCAL=true` or
    `options(amltargets.local = TRUE)`

Hybrid polling waits indefinitely by default. Set `max_wait` (or
`AMLTARGETS_MAX_WAIT`) to limit how long one local `tar_make()` call
waits; a timeout retains the run token so a later call can resume
polling the same job; it does not cancel the remote Azure ML job.

For rapid local tests without cloud submission:

``` r
Sys.setenv(TAR_AZURE_ML_LOCAL = "true")
tar_make()
Sys.unsetenv("TAR_AZURE_ML_LOCAL")
```

## How resilience works

When an Azure ML job is submitted, `amltargets` writes a token file
containing the run ID and a fingerprint of the command, environment, and
upstream values. If `tar_make()` is interrupted (sleep, reboot, session
exit), the next run resumes tracking the existing Azure ML job instead
of creating a duplicate submission. If the command or inputs changed in
the meantime, the old job is canceled and a new one submitted. Branches
of a `pattern` each get their own job and token.

Results are kept in `azure_transfers/` after a job completes, so a
failed local store write can be retried without a new job. Run
`tar_aml_clean_transfers()` after a successful `tar_make()` to free blob
storage.

## Shared `_targets` store

`tar_aml_job()` writes results into the blob-backed `_targets/` cache on
the cluster. The `tar_aml_*()` store helpers, named after
`targets::tar_meta_download()` and friends, keep your local session in
sync with it.

`tar_aml_setup()` replaces any manual mount step — it detects the
environment, mounts blob storage, records the storage settings as
`amltargets.*` options, and downloads cloud metadata locally. Call it
once at the top of your session, then upload metadata after each
`tar_make()`:

``` r
tar_aml_setup(
  account_name     = "mystorageacct",
  container_name   = "mycontainer",
  cloud_store_path = "pipeline/_targets"
)

tar_make()
tar_aml_meta_upload()
```

After cluster jobs land, call `tar_aml_refresh()` to remount and
download fresh metadata. `tar_aml_validate_store()` repairs a broken
local store; `tar_aml_destroy_local()` clears it without touching cloud
objects or Azure ML resume tokens. Helpers refuse to overwrite local
metadata that was never uploaded unless you pass `force = TRUE`.

The older `aml_init()`, `aml_parity()`, and `aml_store_*()` names still
work but are deprecated.

See the [store lifecycle vignette
section](https://jeffery-leirness.github.io/amltargets/articles/amltargets-run.html#sharing-the-_targets-store-between-local-and-cluster)
for full details.

## Learn more

  - Package vignette: `vignette("amltargets-run", package =
    "amltargets")`
  - `targets` documentation: <https://docs.ropensci.org/targets/>

## Disclaimer

This repository is a scientific product and is not official
communication of the National Oceanic and Atmospheric Administration, or
the United States Department of Commerce. All NOAA GitHub project code
is provided on an ‘as is’ basis and the user assumes responsibility for
its use. Any claims against the Department of Commerce or Department of
Commerce bureaus stemming from the use of this GitHub project will be
governed by all applicable Federal law. Any reference to specific
commercial products, processes, or services by service mark, trademark,
manufacturer, or otherwise, does not constitute or imply their
endorsement, recommendation or favoring by the Department of Commerce.
The Department of Commerce seal and logo, or the seal and logo of a DOC
bureau, shall not be used in any manner to imply endorsement of any
commercial product or activity by DOC or the United States Government.

## License

This software is in the public domain in the United States and is
released internationally under a royalty-free, nonexclusive license. See
the [LICENSE](LICENSE) file for full details.
