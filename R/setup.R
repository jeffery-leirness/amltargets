#' Set up an Azure ML-backed targets session
#'
#' Top-level entry point. Records the storage settings as `amltargets.*`
#' options so later helpers ([tar_aml_meta_upload()], [tar_aml_refresh()],
#' [tar_aml_destroy_local()], ...) can be called without repeating them, mounts
#' blob storage with parity symlinks (see [aml_mount()]), and downloads the
#' cloud targets metadata into the local store (see [tar_aml_meta_download()]).
#'
#' @inheritParams aml_mount
#' @param cloud_store_path Character scalar. Path under the blob storage root
#'   to the directory holding one targets store per project.
#' @param project Character scalar. targets project (see
#'   [targets::tar_config_set()]). Defaults to the `TAR_PROJECT` environment
#'   variable, or `"main"`.
#'
#' @return Invisibly, a named list with elements `is_azure` and
#'   `cloud_store_base`.
#' @export
tar_aml_setup <- function(
  account_name,
  container_name,
  cloud_store_path,
  project = Sys.getenv("TAR_PROJECT", "main"),
  link_dir = "data",
  blob_link_name = "blob_storage",
  workspace_link_name = "workspace"
) {
  mount <- aml_mount(
    account_name = account_name,
    container_name = container_name,
    link_dir = link_dir,
    blob_link_name = blob_link_name,
    workspace_link_name = workspace_link_name
  )
  cloud_store_base <- fs::path(
    mount$link_path[[blob_link_name]],
    cloud_store_path
  )

  options(
    amltargets.account_name = account_name,
    amltargets.container_name = container_name,
    amltargets.cloud_store_base = cloud_store_base,
    amltargets.link_dir = link_dir,
    amltargets.blob_link_name = blob_link_name,
    amltargets.workspace_link_name = workspace_link_name
  )

  tar_aml_meta_download(cloud_store_base = cloud_store_base, project = project)

  invisible(list(
    is_azure = mount$is_azure,
    cloud_store_base = cloud_store_base
  ))
}
