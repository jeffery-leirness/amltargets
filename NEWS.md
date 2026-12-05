# amltargets (development version)

## Breaking changes and renames

* Store helpers are renamed after `targets::tar_meta_*()`. The old names are
  deprecated wrappers:
  `aml_init()` → `tar_aml_setup()`, `aml_parity()` → `aml_mount()`,
  `aml_store_pull()` → `tar_aml_meta_download()`,
  `aml_store_push()` → `tar_aml_meta_upload()`,
  `aml_store_sync()` → `tar_aml_refresh()`,
  `aml_store_reset()` → `tar_aml_destroy_local()`,
  `aml_store_verify()` → `tar_aml_validate_store()`.
* `tar_aml_setup()` records storage settings as `amltargets.*` options, so the
  other helpers no longer need them repeated.
* Forced local mode is now `options(amltargets.local = TRUE)`; the
  `tar_azure_ml_local` option still works.
* Azure ML jobs share one experiment (the project directory name) and use the
  target name as `display_name`.

## `tar_aml_job()`

* Job results now reach the local session: `tar_aml_meta_download()` links
  `azure_transfers/` to the cloud store, where the cluster writes them.
* The command and upstream values are sent to the cluster in
  `azure_transfers/<target>-inputs.qs2`. The cluster no longer reads pipeline
  metadata, so upstream targets built earlier in the same `tar_make()` are used
  even before their metadata is uploaded. Globals are loaded with
  `targets::tar_load_globals()`.
* Branches of a `pattern` each get their own job, token, and transfer files
  (keyed by `targets::tar_name()`). `pattern` is now captured correctly.
* Tokens record a fingerprint of the command, environment, and upstream
  values; if these change while a job runs, the old job is canceled and a new
  one submitted.
* `cluster`, `resource_group`, `workspace`, `poll_interval`, `max_wait`, and the
  new `datastore_uri` are read when the target runs (argument, then
  `amltargets.*` option, then environment variable), so changing them no
  longer invalidates targets. `datastore_path` is deprecated in favour of
  `datastore_uri`, to which the `TAR_PROJECT` name is appended.
* Supports `tidy_eval` like `targets::tar_target()`. The target command now
  calls the exported internal `amltargets::tar_aml_job_run()`.
* Jobs receive `TAR_PROJECT`, so the cluster resolves the same store and
  script.
* Results use `qs2` instead of RDS. Result files are kept after completion so a
  failed local store write can be retried without a new job; remove them with
  the new `tar_aml_clean_transfers()`.
* Status checks retry transient Azure CLI errors, a missing result after
  completion is retried for a few polls, and `poll_interval` is validated.

## Bug fixes

* Resetting or refreshing the local store keeps `azure_tokens/` and
  `azure_transfers/`, so running `tar_aml_job()` targets are not resubmitted.
* Resetting, refreshing, or downloading refuses to discard local metadata that
  was never uploaded unless `force = TRUE`.
* Downloading no longer deletes a real local `objects/` directory, and re-links
  an `objects/` symlink that points to the wrong place.
* Uploading copies to a temporary file and moves it into place, uses a lock
  file, and refuses to overwrite cloud metadata changed since the last sync.
* `project` defaults to `"main"` when `TAR_PROJECT` is unset.
* The cluster job links the project's configured store (not always
  `_targets`) and replaces any store copied into the code snapshot.
* The snapshot check also reads `.gitignore` and glob patterns such as
  `_targets/**`.
* `aml_mount()` errors clearly when cluster mount variables are missing.
* `tar_aml_refresh()` mounts once and warns if unmounting fails.
* `tar_aml_validate_store()` checks the metadata header and downloads the store
  again after repair.
* Azure CLI calls check that `az` is installed and use a timeout.
