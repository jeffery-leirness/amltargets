#' Mount Azure Blob Storage and create parity symlinks
#'
#' Detects whether the session is running inside an Azure ML compute job or on
#' a local compute instance, resolves the blob storage and workspace paths for
#' that environment, and creates stable parity symlinks so both environments
#' reference the same locations. Local sessions mount the blob container via
#' \pkg{amltools}; cluster sessions use the native datastore mounts exposed
#' through the `BLOB_STORAGE_PATH` and `WORKSPACE_PATH` environment variables.
#'
#' Side effects: sets the `BLOB_STORAGE_PARITY_PATH` and
#' `WORKSPACE_PARITY_PATH` environment variables for the rest of the session.
#'
#' @param account_name Character scalar. Azure storage account name. Defaults
#'   to the `amltargets.account_name` option.
#' @param container_name Character scalar. Azure storage container name.
#'   Defaults to the `amltargets.container_name` option.
#' @param link_dir Character scalar. Parent directory for the parity symlinks.
#'   Defaults to the `amltargets.link_dir` option, or `"data"`.
#' @param blob_link_name Character scalar. Name for the blob storage symlink
#'   inside `link_dir` and the key in the returned `link_path` list. Defaults
#'   to the `amltargets.blob_link_name` option, or `"blob_storage"`.
#' @param workspace_link_name Character scalar. Name for the workspace symlink
#'   inside `link_dir` and the key in the returned `link_path` list. Defaults
#'   to the `amltargets.workspace_link_name` option, or `"workspace"`.
#'
#' @return Invisibly, a named list with elements `is_azure` (logical) and
#'   `link_path` (named list of created symlink paths, keyed by
#'   `blob_link_name` and `workspace_link_name`).
#' @export
aml_mount <- function(
  account_name = aml_setting("account_name"),
  container_name = aml_setting("container_name"),
  link_dir = aml_setting("link_dir", "data"),
  blob_link_name = aml_setting("blob_link_name", "blob_storage"),
  workspace_link_name = aml_setting("workspace_link_name", "workspace")
) {
  is_azure <- is_aml_job()

  if (is_azure) {
    cli::cli_inform("Azure ML compute: using native datastore mounts.")
    blob_path <- Sys.getenv("BLOB_STORAGE_PATH")
    workspace_path <- Sys.getenv("WORKSPACE_PATH")
    missing_vars <- c("BLOB_STORAGE_PATH", "WORKSPACE_PATH")[
      !nzchar(c(blob_path, workspace_path))
    ]
    if (length(missing_vars) > 0L) {
      cli::cli_abort(
        "Inside an Azure ML job but {.envvar {missing_vars}} {?is/are} not set."
      )
    }
  } else {
    require_setting(account_name, "account_name")
    require_setting(container_name, "container_name")
    cli::cli_inform("Local environment: mounting Azure Blob Storage...")
    blob_path <- amltools::mount_blob_storage(
      account_name = account_name,
      container_name = container_name
    )
    workspace_path <- fs::path_abs(".")
  }

  link_path <- amltools::set_symlink(
    source_paths = stats::setNames(
      list(blob_path, workspace_path),
      c(blob_link_name, workspace_link_name)
    ),
    link_dir = link_dir
  )

  Sys.setenv(
    BLOB_STORAGE_PARITY_PATH = link_path[[blob_link_name]],
    WORKSPACE_PARITY_PATH = link_path[[workspace_link_name]]
  )

  invisible(list(is_azure = is_azure, link_path = link_path))
}
