#' Download cloud targets metadata into the local store
#'
#' Copies target metadata from the cloud store and symlinks the local
#' `objects/` directory to the cloud object store, so [targets::tar_read()]
#' and [targets::tar_make()] resolve cloud-built targets locally. Mirrors
#' [targets::tar_meta_download()] for a blobfuse-mounted store.
#'
#' @param cloud_store_base Character scalar. Parent directory of the per-project
#'   targets stores on mounted blob storage. Defaults to the
#'   `amltargets.cloud_store_base` option set by [tar_aml_setup()].
#' @param project Character scalar. targets project (see
#'   [targets::tar_config_set()]). Defaults to the `TAR_PROJECT` environment
#'   variable, or `"main"`.
#' @param force Logical scalar. If `FALSE` (default), abort when the local
#'   metadata has changes that were never uploaded, instead of overwriting
#'   them.
#'
#' @return Invisibly, the character path to the local targets store.
#' @export
tar_aml_meta_download <- function(
  cloud_store_base = aml_setting("cloud_store_base"),
  project = Sys.getenv("TAR_PROJECT", "main"),
  force = FALSE
) {
  require_setting(cloud_store_base, "cloud_store_base")
  targets_store <- local_store_path(project)
  cloud_store_dir <- fs::path(cloud_store_base, project)
  cloud_meta_dir <- fs::path(cloud_store_dir, "meta")
  cloud_objects_dir <- fs::path(cloud_store_dir, "objects")
  local_meta_dir <- fs::path(targets_store, "meta")
  local_objects_dir <- fs::path(targets_store, "objects")

  if (!force) {
    abort_if_unpushed(targets_store, cloud_store_base, project, "download")
  }

  keep_anchor(cloud_store_dir)
  keep_anchor(cloud_meta_dir)
  ensure_anchored_dir(cloud_objects_dir)

  fs::dir_create(local_meta_dir)

  cli::cli_inform("Downloading metadata from cloud store...")
  cloud_meta_files <- dir_ls_no_anchor(cloud_meta_dir, type = "file")
  if (length(cloud_meta_files) > 0L) {
    fs::file_copy(cloud_meta_files, local_meta_dir, overwrite = TRUE)
  }

  local_meta_file <- fs::path(local_meta_dir, "meta")
  if (
    fs::file_exists(fs::path(cloud_meta_dir, "meta")) &&
      !fs::file_exists(local_meta_file)
  ) {
    cli::cli_abort(
      "Failed to download targets metadata file from cloud store: {.path {local_meta_file}}"
    )
  }

  link_store_dir(local_objects_dir, cloud_objects_dir)
  link_transfers_dir(
    fs::path(targets_store, "azure_transfers"),
    fs::path(cloud_store_dir, "azure_transfers")
  )
  write_sync_record(targets_store)

  invisible(targets_store)
}


#' Upload local targets metadata to the cloud store
#'
#' Mirrors [targets::tar_meta_upload()] for a blobfuse-mounted store. Each file
#' is copied to a temporary name and then moved into place so an interrupted
#' upload never leaves the cloud store without metadata. A lock file in the
#' cloud project directory prevents two sessions uploading at once.
#'
#' @inheritParams tar_aml_meta_download
#' @param force Logical scalar. If `FALSE` (default), abort when the cloud
#'   metadata changed since the last download/upload (for example, a cluster
#'   job ran `tar_make()`), instead of overwriting it.
#'
#' @return Invisibly, `TRUE` on success.
#' @export
tar_aml_meta_upload <- function(
  cloud_store_base = aml_setting("cloud_store_base"),
  project = Sys.getenv("TAR_PROJECT", "main"),
  force = FALSE
) {
  require_setting(cloud_store_base, "cloud_store_base")
  targets_store <- local_store_path(project)
  local_meta_dir <- fs::path(targets_store, "meta")
  cloud_store_dir <- fs::path(cloud_store_base, project)
  cloud_meta_dir <- fs::path(cloud_store_dir, "meta")

  if (!fs::dir_exists(local_meta_dir)) {
    cli::cli_abort("No local metadata to upload at {.path {local_meta_dir}}.")
  }

  fs::dir_create(cloud_meta_dir)
  lock <- acquire_lock(cloud_store_dir)
  on.exit(release_lock(lock), add = TRUE)

  if (!force) {
    record <- read_sync_record(targets_store)
    cloud_md5 <- file_md5(fs::path(cloud_meta_dir, "meta"))
    local_md5 <- file_md5(fs::path(local_meta_dir, "meta"))
    cloud_changed <- !is.na(record) &&
      !is.na(cloud_md5) &&
      cloud_md5 != record &&
      !identical(cloud_md5, local_md5)
    if (cloud_changed) {
      cli::cli_abort(
        c(
          "Cloud metadata changed since this session last synced it.",
          "i" = "Run {.fn tar_aml_refresh} to pick up the remote results, or use {.code force = TRUE} to overwrite them."
        )
      )
    }
  }

  cli::cli_inform("Uploading metadata to cloud store...")
  local_meta_files <- fs::dir_ls(local_meta_dir, type = "file")
  purrr::walk(local_meta_files, \(src_file) {
    replace_file(src_file, fs::path(cloud_meta_dir, fs::path_file(src_file)))
  })

  keep_anchor(cloud_meta_dir)
  ensure_anchored_dir(fs::path(cloud_store_dir, "objects"))
  write_sync_record(targets_store)

  cli::cli_inform("Metadata upload complete.")
  invisible(TRUE)
}


#' Refresh the local store with remote cluster results
#'
#' Clears the local store (keeping Azure ML resume tokens), cycle-refreshes the
#' blobfuse mount to invalidate stale attribute caches (local compute
#' instances only), re-creates the parity symlinks, and downloads the cloud
#' metadata again.
#'
#' @inheritParams aml_mount
#' @inheritParams tar_aml_meta_download
#' @param force Logical scalar. If `FALSE` (default), abort when local metadata
#'   has changes that were never uploaded.
#'
#' @return Invisibly, the character path to the updated local targets store.
#' @export
tar_aml_refresh <- function(
  cloud_store_base = aml_setting("cloud_store_base"),
  project = Sys.getenv("TAR_PROJECT", "main"),
  account_name = aml_setting("account_name"),
  container_name = aml_setting("container_name"),
  link_dir = aml_setting("link_dir", "data"),
  blob_link_name = aml_setting("blob_link_name", "blob_storage"),
  workspace_link_name = aml_setting("workspace_link_name", "workspace"),
  force = FALSE
) {
  require_setting(cloud_store_base, "cloud_store_base")
  cli::cli_inform(
    "Synchronizing remote cluster results to local environment..."
  )

  tar_aml_destroy_local(
    project = project,
    cloud_store_base = cloud_store_base,
    link_dir = link_dir,
    blob_link_name = blob_link_name,
    workspace_link_name = workspace_link_name,
    force = force
  )

  if (is_aml_job()) {
    cli::cli_alert_info(
      "Inside Azure ML compute job; skipping storage remount."
    )
  } else {
    cli::cli_inform(
      "Local compute instance: cycle-refreshing blobfuse mount..."
    )
    tryCatch(
      amltools::unmount_blob_storage(
        account_name = account_name,
        container_name = container_name
      ),
      error = \(e) {
        cli::cli_warn(
          c(
            "Unmounting blob storage failed; remounting anyway.",
            "x" = "{conditionMessage(e)}"
          )
        )
      }
    )
  }

  # aml_mount() performs the (re)mount on local compute instances.
  aml_mount(
    account_name = account_name,
    container_name = container_name,
    link_dir = link_dir,
    blob_link_name = blob_link_name,
    workspace_link_name = workspace_link_name
  )
  targets_store <- tar_aml_meta_download(
    cloud_store_base = cloud_store_base,
    project = project,
    force = TRUE
  )

  cli::cli_alert_success(
    "Remote cluster result sync complete. Local store updated."
  )
  invisible(targets_store)
}


#' Remove the local targets store and parity symlinks
#'
#' Deletes the local targets store for `project` and the package-managed
#' parity symlinks. Cloud objects are never touched: the `objects/` symlink is
#' detached before anything is deleted. Azure ML resume tokens
#' (`azure_tokens/`) and result transfers (`azure_transfers/`) are kept so
#' running [tar_aml_job()] targets are not resubmitted. Unrelated links in
#' `link_dir` are preserved.
#'
#' @inheritParams aml_mount
#' @inheritParams tar_aml_meta_download
#' @param force Logical scalar. If `FALSE` (default), abort when local metadata
#'   has changes that were never uploaded (or when that cannot be determined).
#'
#' @return Invisibly, `TRUE`.
#' @export
tar_aml_destroy_local <- function(
  project = Sys.getenv("TAR_PROJECT", "main"),
  cloud_store_base = aml_setting("cloud_store_base"),
  link_dir = aml_setting("link_dir", "data"),
  blob_link_name = aml_setting("blob_link_name", "blob_storage"),
  workspace_link_name = aml_setting("workspace_link_name", "workspace"),
  force = FALSE
) {
  cli::cli_inform(
    "Clearing local cache and symlinks for project {.val {project}}..."
  )
  targets_store <- local_store_path(project)

  if (!force) {
    abort_if_unpushed(targets_store, cloud_store_base, project, "destroy")
  }
  clear_local_store(targets_store)

  parity_links <- fs::path(link_dir, c(blob_link_name, workspace_link_name))
  symlinks <- parity_links[fs::link_exists(parity_links)]
  if (length(symlinks) > 0L) {
    fs::link_delete(symlinks)
    cli::cli_alert_success(
      "Deleted parity symlinks: {.val {fs::path_file(symlinks)}}"
    )
  } else {
    cli::cli_alert_info("No package parity symlinks found to delete.")
  }

  invisible(TRUE)
}


#' Validate the local store and repair it if corrupted
#'
#' Checks that the local `objects/` symlink resolves and that the metadata file
#' is non-empty with a valid targets header. If either check fails, the local
#' store is cleared (keeping resume tokens) and, when `cloud_store_base` is
#' available, downloaded again.
#'
#' @inheritParams tar_aml_meta_download
#'
#' @return Invisibly, `TRUE` if the store was valid; `FALSE` if it was
#'   repaired.
#' @export
tar_aml_validate_store <- function(
  project = Sys.getenv("TAR_PROJECT", "main"),
  cloud_store_base = aml_setting("cloud_store_base")
) {
  targets_store <- local_store_path(project)
  local_objects_dir <- fs::path(targets_store, "objects")
  local_meta_file <- fs::path(targets_store, "meta", "meta")

  symlink_broken <- fs::link_exists(local_objects_dir) &&
    !dir.exists(local_objects_dir)
  meta_corrupted <- fs::file_exists(local_meta_file) &&
    !is_valid_meta_file(local_meta_file)

  if (!symlink_broken && !meta_corrupted) {
    cli::cli_alert_success("Local target store integrity verified.")
    return(invisible(TRUE))
  }

  cli::cli_alert_warning(
    "Corrupted local target state or broken symlink; repairing store..."
  )
  clear_local_store(targets_store)
  if (!is.null(cloud_store_base)) {
    tar_aml_meta_download(
      cloud_store_base = cloud_store_base,
      project = project,
      force = TRUE
    )
  } else {
    cli::cli_alert_info(
      "No {.arg cloud_store_base}; run {.fn tar_aml_meta_download} to restore the store."
    )
  }
  invisible(FALSE)
}


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

# Store subdirectories owned by tar_aml_job() that must survive a local reset.
preserved_store_dirs <- c("azure_tokens", "azure_transfers")

sync_record_name <- ".amltargets-sync"

lock_name <- ".amltargets-lock"


#' Delete a local store without following the cloud objects symlink
#' @param targets_store Character scalar. Local store path.
#' @return Invisibly, `targets_store`.
#' @keywords internal
clear_local_store <- function(targets_store) {
  if (!fs::dir_exists(targets_store)) {
    cli::cli_alert_info("No targets store found at {.path {targets_store}}.")
    return(invisible(targets_store))
  }

  # Detach the cloud-backed objects/ symlink first so deletion can never
  # recurse into blob storage.
  objects_link <- fs::path(targets_store, "objects")
  if (fs::link_exists(objects_link)) {
    fs::link_delete(objects_link)
  }

  entries <- fs::dir_ls(targets_store, all = TRUE)
  kept <- fs::path_file(entries) %in% preserved_store_dirs
  purrr::walk(entries[!kept], \(entry) {
    if (fs::link_exists(entry)) {
      fs::link_delete(entry)
    } else if (fs::dir_exists(entry)) {
      fs::dir_delete(entry)
    } else {
      fs::file_delete(entry)
    }
  })

  if (any(kept)) {
    cli::cli_alert_success(
      "Cleared targets store {.path {targets_store}} (kept {.val {fs::path_file(entries[kept])}})."
    )
  } else {
    fs::dir_delete(targets_store)
    cli::cli_alert_success("Deleted targets store: {.path {targets_store}}")
  }
  invisible(targets_store)
}


#' Point a local store directory at its cloud counterpart
#' @param local_objects_dir,cloud_objects_dir Character scalars.
#' @return Invisibly, `local_objects_dir`.
#' @keywords internal
link_store_dir <- function(local_objects_dir, cloud_objects_dir) {
  target <- fs::path_abs(cloud_objects_dir)

  if (fs::link_exists(local_objects_dir)) {
    current <- fs::path_abs(fs::link_path(local_objects_dir))
    if (identical(current, target) && dir.exists(local_objects_dir)) {
      return(invisible(local_objects_dir))
    }
    fs::link_delete(local_objects_dir)
  } else if (fs::dir_exists(local_objects_dir)) {
    cli::cli_abort(
      c(
        "{.path {local_objects_dir}} is a real directory, not a link to the cloud store.",
        "i" = "Move its contents to {.path {target}} (or delete it) and try again."
      )
    )
  }

  fs::link_create(target, local_objects_dir)
  invisible(local_objects_dir)
}


#' Link the local `azure_transfers/` to the cloud store
#'
#' The cluster writes job results into the cloud store, so the local session
#' must read them from there. Files in an existing local directory (for
#' example from an older version) are copied to the cloud first.
#'
#' @param local_dir,cloud_dir Character scalars.
#' @return Invisibly, `local_dir`.
#' @keywords internal
link_transfers_dir <- function(local_dir, cloud_dir) {
  ensure_anchored_dir(cloud_dir)
  if (!fs::link_exists(local_dir) && fs::dir_exists(local_dir)) {
    files <- dir_ls_no_anchor(local_dir, all = TRUE, type = "file")
    if (length(files) > 0L) {
      fs::file_copy(files, cloud_dir, overwrite = TRUE)
    }
    fs::dir_delete(local_dir)
  }
  link_store_dir(local_dir, cloud_dir)
}


#' Copy a file into place via a temporary name
#'
#' The destination is only replaced after the copy succeeds. Blobfuse can
#' refuse to rename over a locked file; in that case the destination is
#' deleted and the move retried, while the complete copy is still on disk.
#'
#' @param src,dest Character scalars.
#' @return Invisibly, `dest`.
#' @keywords internal
replace_file <- function(src, dest) {
  tmp <- paste0(dest, ".tmp-", Sys.getpid())
  fs::file_copy(src, tmp, overwrite = TRUE)
  moved <- tryCatch(
    {
      fs::file_move(tmp, dest)
      TRUE
    },
    error = \(e) FALSE
  )
  if (!moved) {
    if (fs::file_exists(dest)) {
      fs::file_delete(dest)
    }
    fs::file_move(tmp, dest)
  }
  invisible(dest)
}


#' Create a lock file in the cloud project directory
#' @param dir Character scalar. Directory to lock.
#' @param stale_after Numeric scalar. Seconds after which an existing lock is
#'   treated as abandoned.
#' @return Character path of the lock file.
#' @keywords internal
acquire_lock <- function(dir, stale_after = 3600) {
  lock <- fs::path(dir, lock_name)
  if (fs::file_exists(lock)) {
    age <- as.numeric(difftime(
      Sys.time(),
      fs::file_info(lock)$modification_time,
      units = "secs"
    ))
    holder <- paste(readLines(lock, warn = FALSE), collapse = ", ")
    if (age < stale_after) {
      cli::cli_abort(
        c(
          "Another session is updating the cloud store ({holder}).",
          "i" = "Wait for it to finish, or delete {.path {lock}} if it is abandoned."
        )
      )
    }
    cli::cli_warn("Replacing stale lock file {.path {lock}} ({holder}).")
  }
  writeLines(
    c(Sys.info()[["nodename"]], Sys.getpid(), format(Sys.time())),
    lock
  )
  lock
}


#' Remove a lock file
#' @param lock Character scalar. Lock file path.
#' @return Invisibly, `lock`.
#' @keywords internal
release_lock <- function(lock) {
  if (fs::file_exists(lock)) {
    fs::file_delete(lock)
  }
  invisible(lock)
}


#' MD5 hash of a file, or `NA` if it does not exist
#' @param path Character scalar.
#' @return Character scalar.
#' @keywords internal
file_md5 <- function(path) {
  if (!fs::file_exists(path)) {
    return(NA_character_)
  }
  unname(tools::md5sum(path))
}


#' Record the metadata hash at the last download/upload
#' @param targets_store Character scalar. Local store path.
#' @return Invisibly, the record path.
#' @keywords internal
write_sync_record <- function(targets_store) {
  record <- fs::path(targets_store, sync_record_name)
  hash <- file_md5(fs::path(targets_store, "meta", "meta"))
  writeLines(if (is.na(hash)) character() else hash, record)
  invisible(record)
}


#' Read the metadata hash recorded at the last download/upload
#' @param targets_store Character scalar. Local store path.
#' @return Character scalar, or `NA` if unknown.
#' @keywords internal
read_sync_record <- function(targets_store) {
  record <- fs::path(targets_store, sync_record_name)
  if (!fs::file_exists(record)) {
    return(NA_character_)
  }
  hash <- readLines(record, warn = FALSE)
  if (length(hash) == 0L) NA_character_ else hash[[1L]]
}


#' Whether local metadata has changes that were never uploaded
#' @inheritParams tar_aml_meta_download
#' @param targets_store Character scalar. Local store path.
#' @return `TRUE`, `FALSE`, or `NA` when it cannot be determined.
#' @keywords internal
meta_unpushed <- function(targets_store, cloud_store_base, project) {
  local_md5 <- file_md5(fs::path(targets_store, "meta", "meta"))
  if (is.na(local_md5)) {
    return(FALSE)
  }
  record <- read_sync_record(targets_store)
  if (!is.na(record)) {
    return(local_md5 != record)
  }
  if (is.null(cloud_store_base)) {
    return(NA)
  }
  cloud_md5 <- file_md5(fs::path(cloud_store_base, project, "meta", "meta"))
  !identical(local_md5, cloud_md5)
}


#' Abort if local metadata may hold unuploaded changes
#' @inheritParams meta_unpushed
#' @param action Character scalar. Action name for the message.
#' @return Invisibly, `NULL`.
#' @keywords internal
abort_if_unpushed <- function(
  targets_store,
  cloud_store_base,
  project,
  action
) {
  unpushed <- meta_unpushed(targets_store, cloud_store_base, project)
  if (isFALSE(unpushed)) {
    return(invisible(NULL))
  }
  reason <- if (is.na(unpushed)) {
    "may have changes that were never uploaded (no sync record or cloud store to compare)"
  } else {
    "has changes that were never uploaded"
  }
  cli::cli_abort(
    c(
      "Refusing to {action}: local metadata in {.path {targets_store}} {reason}.",
      "i" = "Run {.fn tar_aml_meta_upload} first, or use {.code force = TRUE} to discard them."
    )
  )
}


#' Check that a targets metadata file looks valid
#' @param path Character scalar. Path to `meta/meta`.
#' @return Logical scalar.
#' @keywords internal
is_valid_meta_file <- function(path) {
  if (fs::file_size(path) == 0) {
    return(FALSE)
  }
  header <- tryCatch(readLines(path, n = 1L, warn = FALSE), error = \(e) "")
  length(header) == 1L && startsWith(header, "name|")
}


#' List directory entries, excluding the `.keep` anchor
#' @param path Character. Directory to list.
#' @param ... Passed to [fs::dir_ls()].
#' @return Character vector of paths.
#' @keywords internal
dir_ls_no_anchor <- function(path, ...) {
  fs::dir_ls(path, ...) |> purrr::discard(\(p) fs::path_file(p) == ".keep")
}


#' Maintain a `.keep` anchor so empty directories persist on blob storage
#' @param dir_path Character. Directory to anchor.
#' @return Invisibly, `dir_path`.
#' @keywords internal
keep_anchor <- function(dir_path) {
  if (!fs::dir_exists(dir_path)) {
    fs::dir_create(dir_path)
  }
  keep_file <- fs::path(dir_path, ".keep")

  if (length(dir_ls_no_anchor(dir_path)) == 0L) {
    if (!fs::file_exists(keep_file)) fs::file_touch(keep_file)
  } else if (fs::file_exists(keep_file)) {
    fs::file_delete(keep_file)
  }

  invisible(dir_path)
}


#' Create and anchor a directory without listing its contents
#'
#' Used for the cloud `objects/` directory, which can hold thousands of files;
#' listing it on every call is slow over blobfuse.
#'
#' @param dir_path Character. Directory to create.
#' @return Invisibly, `dir_path`.
#' @keywords internal
ensure_anchored_dir <- function(dir_path) {
  if (!fs::dir_exists(dir_path)) {
    fs::dir_create(dir_path)
    fs::file_touch(fs::path(dir_path, ".keep"))
  }
  invisible(dir_path)
}
