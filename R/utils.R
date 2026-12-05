#' Read a package setting
#'
#' Settings are stored as `amltargets.<name>` options, typically by
#' [tar_aml_setup()], so the storage helpers do not need the same arguments
#' repeated on every call.
#'
#' @param name Character scalar. Setting name without the `amltargets.` prefix.
#' @param default Value returned when the option is unset.
#' @return The option value or `default`.
#' @keywords internal
aml_setting <- function(name, default = NULL) {
  getOption(paste0("amltargets.", name), default)
}


#' Abort when a required setting is missing
#' @param value Value to check.
#' @param arg_name Character scalar. Argument name for the error message.
#' @return Invisibly, `value`.
#' @keywords internal
require_setting <- function(value, arg_name) {
  if (is.null(value) || !nzchar(value)) {
    cli::cli_abort(
      c(
        "Argument {.arg {arg_name}} is not set.",
        "i" = "Supply it directly or call {.fn tar_aml_setup} first, which sets {.code options(amltargets.{arg_name} = ...)}."
      )
    )
  }
  invisible(value)
}


#' Whether the session is running inside an Azure ML job
#' @return Logical scalar.
#' @keywords internal
is_aml_job <- function() {
  nzchar(Sys.getenv("AZUREML_RUN_ID"))
}


#' Local targets store path for a project
#' @param project Character scalar. targets project.
#' @return Character scalar.
#' @keywords internal
local_store_path <- function(project) {
  targets::tar_config_get("store", project = project)
}
