#' Path to the JSON token file for a target
#' @param key Character. Target or branch name.
#' @param store Character. targets store path.
#' @return Character file path inside the targets store.
#' @keywords internal
token_path <- function(key, store = targets::tar_path_store()) {
  fs::path(store, "azure_tokens", paste0(key, ".json"))
}


#' Write a job token file
#'
#' The token is written to a temporary file and moved into place so an
#' interrupted write never leaves a truncated token.
#'
#' @param key Character. Target or branch name.
#' @param run_id Character. Azure ML Run ID.
#' @param fingerprint Character. Hash of the command, environment, and inputs,
#'   or `NULL`.
#' @param status Character. `"submitted"` or `"completed"`.
#' @return Invisibly, the path written.
#' @keywords internal
write_token <- function(
  key,
  run_id,
  fingerprint = NULL,
  status = "submitted"
) {
  path <- token_path(key)
  fs::dir_create(fs::path_dir(path))
  tmp <- paste0(path, ".tmp-", Sys.getpid())
  token <- list(
    run_id = run_id,
    fingerprint = fingerprint,
    status = status,
    updated = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  ) |>
    purrr::compact()
  jsonlite::write_json(token, tmp, auto_unbox = TRUE)
  fs::file_move(tmp, path)
  invisible(path)
}


#' Read a token file
#' @param key Character. Target or branch name.
#' @return Named list with `run_id`, `status`, and (if recorded)
#'   `fingerprint`.
#' @keywords internal
read_token <- function(key) {
  path <- token_path(key)
  token <- tryCatch(jsonlite::fromJSON(path), error = \(e) NULL)
  run_id <- token$run_id
  if (!is.character(run_id) || length(run_id) != 1L || !nzchar(run_id)) {
    cli::cli_abort(
      c(
        "Azure ML resume token for target {.val {key}} is unreadable: {.path {path}}.",
        "i" = "Check the job in Azure ML Studio, then delete the token to resubmit."
      )
    )
  }
  if (is.null(token$status)) {
    token$status <- "submitted"
  }
  token
}


#' Check whether a token file exists
#' @param key Character. Target or branch name.
#' @return Logical scalar.
#' @keywords internal
token_exists <- function(key) {
  fs::file_exists(token_path(key)) |> unname()
}


#' Delete a token file
#' @param key Character. Target or branch name.
#' @return Invisibly, the deleted path.
#' @keywords internal
delete_token <- function(key) {
  path <- token_path(key)
  if (fs::file_exists(path)) {
    fs::file_delete(path)
  }
  delete_if_empty(fs::path_dir(path))
  invisible(path)
}


#' Delete a directory if it exists and is empty
#' @param dir Character scalar.
#' @return Invisibly, `dir`.
#' @keywords internal
delete_if_empty <- function(dir) {
  if (
    !fs::link_exists(dir) &&
      fs::dir_exists(dir) &&
      length(fs::dir_ls(dir, all = TRUE)) == 0L
  ) {
    fs::dir_delete(dir)
  }
  invisible(dir)
}
