# Repository guide

- This is an R package. Runtime code lives in `R/`; tests use testthat under `tests/testthat/`.
- `NAMESPACE` and `man/*.Rd` are roxygen2-generated: change roxygen comments in `R/`, then regenerate rather than editing generated files by hand. `README.md` is generated from `README.Rmd`; edit the Rmd source.
- `tar_aml_job()` creates a `targets` target whose runtime submits/polls an Azure ML command job; its JSON resume tokens live under the active targets store at `azure_tokens/`. Local-only execution is available with `TAR_AZURE_ML_LOCAL=true` or `options(tar_azure_ml_local = TRUE)`.
- Store helpers intentionally split storage: target objects are symlinked to blob storage, while metadata is copied/synced. Only one local session or job should update a project's metadata store at a time. `aml_store_reset()` removes only configured package parity links and the local targets store; preserve its symlink-detach behavior so cleanup cannot recurse into cloud objects or remove user links.

## Verification

- Run all tests: `R -q -e 'testthat::test_local()'`
- Run a focused test file group, e.g. store tests: `R -q -e 'testthat::test_local(filter = "store")'`
- Run package checks from a built source tarball: `R CMD build .`, then `R CMD check --no-manual amltargets_*.tar.gz`.
- Azure CLI calls are wrapped in `processx` and mocked in unit tests. Keep tests from submitting real cloud jobs; integration with Azure requires a configured workspace, compute cluster, environment, and datastore.

When asked to write a commit message, follow `.github/commit-instructions.md`.
