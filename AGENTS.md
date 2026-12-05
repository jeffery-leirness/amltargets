# Repository guide

- This is an R package. Runtime code lives in `R/`; tests use testthat under `tests/testthat/`.
- `NAMESPACE` and `man/*.Rd` are roxygen2-generated: change roxygen comments in `R/`, then regenerate rather than editing generated files by hand. `README.md` is generated from `README.Rmd`; edit the Rmd source.
- `tar_aml_job()` creates a `targets` target whose runtime submits/polls an Azure ML command job; its JSON resume tokens live under the active targets store at `azure_tokens/` (keyed by `targets::tar_name()`, so branches are separate), and job inputs/results are `qs2` files in `azure_transfers/`, which `tar_aml_meta_download()` links to the cloud store. Job settings other than `environment` are resolved at run time (argument, `amltargets.*` option, env var) so they stay out of the target command hash. Local-only execution is available with `TAR_AZURE_ML_LOCAL=true` or `options(amltargets.local = TRUE)`.
- Store helpers intentionally split storage: target objects are symlinked to blob storage, while metadata is copied/synced. Only one local session or job should update a project's metadata store at a time. `tar_aml_destroy_local()` removes only configured package parity links and the local targets store (keeping `azure_tokens/` and `azure_transfers/`); preserve its symlink-detach behavior so cleanup cannot recurse into cloud objects or remove user links. Store helpers are named after `targets::tar_meta_*()`; old `aml_*` names are deprecated wrappers in `R/deprecated.R`.

## Verification

- Run all tests: `R -q -e 'testthat::test_local()'`
- Run a focused test file group, e.g. store tests: `R -q -e 'testthat::test_local(filter = "meta")'`
- Run package checks from a built source tarball: `R CMD build .`, then `R CMD check --no-manual amltargets_*.tar.gz`.
- Azure CLI calls are wrapped in `processx` and mocked in unit tests. Keep tests from submitting real cloud jobs; integration with Azure requires a configured workspace, compute cluster, environment, and datastore.

When asked to write a commit message, follow `.github/commit-instructions.md`.
