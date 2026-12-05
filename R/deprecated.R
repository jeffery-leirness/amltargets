#' Deprecated functions
#'
#' These functions were renamed to match the naming of
#' [targets::tar_meta_download()] and related \pkg{targets} functions:
#'
#' * `aml_init()` → [tar_aml_setup()]
#' * `aml_parity()` → [aml_mount()]
#' * `aml_store_pull()` → [tar_aml_meta_download()]
#' * `aml_store_push()` → [tar_aml_meta_upload()]
#' * `aml_store_sync()` → [tar_aml_refresh()]
#' * `aml_store_reset()` → [tar_aml_destroy_local()]
#' * `aml_store_verify()` → [tar_aml_validate_store()]
#'
#' @param ... Arguments passed to the replacement function. Old link
#'   arguments to `aml_store_verify()` are ignored.
#' @param account_name,container_name,cloud_store_base,project,link_dir,blob_link_name,workspace_link_name
#'   See the replacement function.
#' @return The value of the replacement function.
#' @name amltargets-deprecated
#' @keywords internal
NULL


#' @rdname amltargets-deprecated
#' @export
aml_init <- function(...) {
  lifecycle::deprecate_soft("0.4.0", "aml_init()", "tar_aml_setup()")
  tar_aml_setup(...)
}


#' @rdname amltargets-deprecated
#' @export
aml_parity <- function(...) {
  lifecycle::deprecate_soft("0.4.0", "aml_parity()", "aml_mount()")
  aml_mount(...)
}


#' @rdname amltargets-deprecated
#' @export
aml_store_pull <- function(...) {
  lifecycle::deprecate_soft(
    "0.4.0",
    "aml_store_pull()",
    "tar_aml_meta_download()"
  )
  tar_aml_meta_download(...)
}


#' @rdname amltargets-deprecated
#' @export
aml_store_push <- function(...) {
  lifecycle::deprecate_soft(
    "0.4.0",
    "aml_store_push()",
    "tar_aml_meta_upload()"
  )
  tar_aml_meta_upload(...)
}


#' @rdname amltargets-deprecated
#' @export
aml_store_sync <- function(
  account_name,
  container_name,
  cloud_store_base,
  project = Sys.getenv("TAR_PROJECT", "main"),
  ...
) {
  lifecycle::deprecate_soft("0.4.0", "aml_store_sync()", "tar_aml_refresh()")
  tar_aml_refresh(
    cloud_store_base = cloud_store_base,
    project = project,
    account_name = account_name,
    container_name = container_name,
    ...
  )
}


#' @rdname amltargets-deprecated
#' @export
aml_store_reset <- function(
  project = Sys.getenv("TAR_PROJECT", "main"),
  link_dir = "data",
  blob_link_name = "blob_storage",
  workspace_link_name = "workspace"
) {
  lifecycle::deprecate_soft(
    "0.4.0",
    "aml_store_reset()",
    "tar_aml_destroy_local()"
  )
  tar_aml_destroy_local(
    project = project,
    link_dir = link_dir,
    blob_link_name = blob_link_name,
    workspace_link_name = workspace_link_name
  )
}


#' @rdname amltargets-deprecated
#' @export
aml_store_verify <- function(
  project = Sys.getenv("TAR_PROJECT", "main"),
  ...
) {
  lifecycle::deprecate_soft(
    "0.4.0",
    "aml_store_verify()",
    "tar_aml_validate_store()"
  )
  tar_aml_validate_store(project = project)
}
