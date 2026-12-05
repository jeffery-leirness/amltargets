#' Resolve an Azure configuration argument with an env var fallback
#'
#' Returns `value` if non-NULL and non-empty, otherwise reads `env_var`.
#' Stops with an informative message if neither is available.
#'
#' @param value The argument value supplied by the user (or `NULL`).
#' @param env_var Character. Environment variable name to check as fallback.
#' @param arg_name Character. Argument name used in the error message.
#'
#' @return Character scalar.
#' @keywords internal
resolve_azure_arg <- function(value, env_var, arg_name) {
  if (!is.null(value) && nzchar(value)) {
    return(value)
  }

  env_val <- Sys.getenv(env_var, unset = "")
  if (nzchar(env_val)) {
    return(env_val)
  }

  cli::cli_abort(
    c(
      "Argument {.arg {arg_name}} is not set and environment variable {.envvar {env_var}} is not defined.",
      "i" = "Supply the argument directly or set {.envvar {env_var}} in your environment."
    )
  )
}


# Azure ML job statuses after which the job will not change again.
az_job_terminal_statuses <- c("Completed", "Failed", "Canceled")

# Azure ML job statuses while the job is queued or running.
az_job_active_statuses <- c(
  "NotStarted",
  "Queued",
  "Preparing",
  "Provisioning",
  "Starting",
  "Running",
  "Finalizing",
  "CancelRequested",
  "NotResponding",
  "Paused"
)


#' Whether an `.amlignore`/`.gitignore` excludes the targets store
#'
#' Azure ML uses `.amlignore` when present and falls back to `.gitignore`.
#'
#' @param code_dir Character scalar. Directory uploaded as the code snapshot.
#' @param store Character scalar. targets store path relative to `code_dir`.
#' @return Logical scalar.
#' @keywords internal
store_is_ignored <- function(code_dir, store) {
  ignore_file <- fs::path(code_dir, c(".amlignore", ".gitignore"))
  ignore_file <- ignore_file[fs::file_exists(ignore_file)]
  if (length(ignore_file) == 0L) {
    return(FALSE)
  }

  rules <- trimws(readLines(ignore_file[[1L]], warn = FALSE))
  rules <- sub("\\s+#.*$", "", rules)
  rules <- rules[nzchar(rules) & !startsWith(rules, "#")]
  rules <- sub("^/", "", rules)
  rules <- sub("(/\\*\\*?|/)$", "", rules)

  store <- sub("^\\./", "", sub("/$", "", as.character(store)))
  store %in% rules
}


#' Warn if the code snapshot would include the targets store
#' @param code_dir Character scalar. Directory uploaded as the code snapshot.
#' @param store Character scalar. targets store path relative to `code_dir`.
#' @return Invisibly, whether the store is ignored.
#' @keywords internal
warn_if_targets_not_ignored <- function(
  code_dir = getwd(),
  store = targets::tar_config_get("store")
) {
  store_path <- fs::path(code_dir, store)
  if (!fs::dir_exists(store_path) && !fs::link_exists(store_path)) {
    return(invisible(FALSE))
  }

  ignored <- store_is_ignored(code_dir, store)
  if (!ignored) {
    cli::cli_warn(
      "The Azure ML code snapshot contains {.path {store}}, but neither {.path .amlignore} nor {.path .gitignore} excludes it. Add a line containing {.val {paste0(store, '/')}} to avoid uploading the pipeline cache."
    )
  }
  invisible(ignored)
}


#' Write an Azure ML Command Job spec
#'
#' Assembles an Azure ML Command Job YAML with split-storage support and writes
#' it to a temporary file. The generated job mounts a blob datastore as a
#' read-write output (`cluster_targets_dir`) and symlinks it to the project's
#' targets store path in the cluster container before running R.
#'
#' @param target_name Character. The targets target name (used as display name).
#' @param cluster_command Character. Shell command run on the cluster.
#' @param cluster Character. Azure ML compute cluster name.
#' @param datastore_path Character. Azure ML datastore URI for the targets
#'   store.
#' @param environment Character. Pre-formed Azure ML environment reference, e.g.
#'   `"azureml:r-tidyverse@latest"`.
#' @param store Character. targets store path, relative to the project root.
#'   Defaults to the store for the active `TAR_PROJECT`.
#' @param experiment_name Character. Azure ML experiment grouping the jobs.
#'   Defaults to the project directory name.
#' @param project Character. targets project, passed to the job as
#'   `TAR_PROJECT` so it resolves the same store and script.
#'
#' @return Path to the written YAML file (character scalar).
#' @keywords internal
az_job_spec <- function(
  target_name,
  cluster_command,
  cluster,
  datastore_path,
  environment,
  store = targets::tar_config_get("store"),
  experiment_name = fs::path_file(getwd()),
  project = Sys.getenv("TAR_PROJECT", "main")
) {
  warn_if_targets_not_ignored(store = store)
  store_q <- shQuote(store)

  job <- list(
    `$schema` = "https://azuremlschemas.azureedge.net/latest/commandJob.schema.json",
    type = "command",
    experiment_name = experiment_name,
    display_name = target_name,
    code = getwd(),
    environment = environment,
    compute = cluster,
    environment_variables = list(TAR_PROJECT = project),
    outputs = list(
      cluster_targets_dir = list(
        type = "uri_folder",
        path = datastore_path,
        mode = "rw_mount"
      )
    ),
    # Remove any store copied into the snapshot so the link can be created.
    command = paste0(
      "rm -rf ",
      store_q,
      " && ",
      "mkdir -p \"$(dirname ",
      store_q,
      ")\" && ",
      "ln -sfn ${{outputs.cluster_targets_dir}} ",
      store_q,
      " && ",
      cluster_command
    )
  )

  yaml_path <- tempfile(fileext = ".yaml")
  yaml::write_yaml(job, yaml_path)
  yaml_path
}


#' Whether the Azure CLI is on the PATH
#' @return Logical scalar.
#' @keywords internal
az_available <- function() {
  nzchar(Sys.which("az"))
}


#' Run an Azure CLI command
#' @param args Character vector of arguments to `az`.
#' @param timeout Numeric scalar. Seconds before the call is killed.
#' @return The [processx::run()] result.
#' @keywords internal
az_run <- function(args, timeout = 300) {
  if (!az_available()) {
    cli::cli_abort(
      "The Azure CLI ({.code az}) was not found on the PATH."
    )
  }
  result <- processx::run(
    command = "az",
    args = args,
    error_on_status = FALSE,
    timeout = timeout
  )
  if (!identical(result$status, 0L)) {
    az_command <- paste(c("az", args[1:3]), collapse = " ")
    stderr <- trimws(result$stderr)
    cli::cli_abort(
      c(
        "{az_command} failed (exit {result$status}).",
        "x" = "{stderr}"
      )
    )
  }
  result
}


#' Submit an Azure ML Command Job
#'
#' Calls `az ml job create` and returns the resulting Run ID.
#'
#' @param yaml_path Character. Path to the job YAML file.
#' @param resource_group Character. Azure resource group name.
#' @param workspace Character. Azure ML workspace name.
#'
#' @return Run ID (character scalar).
#' @keywords internal
az_job_submit <- function(yaml_path, resource_group, workspace) {
  result <- az_run(c(
    "ml",
    "job",
    "create",
    "--file",
    yaml_path,
    "--resource-group",
    resource_group,
    "--workspace-name",
    workspace,
    "--query",
    "name",
    "--output",
    "tsv"
  ))
  trimws(result$stdout)
}


#' Get the status of an Azure ML job
#'
#' Calls `az ml job show` and returns the job status string.
#'
#' @param run_id Character. The Azure ML Run ID.
#' @param resource_group Character. Azure resource group name.
#' @param workspace Character. Azure ML workspace name.
#'
#' @return One of the Azure ML job statuses (`az_job_terminal_statuses`:
#'   `"Completed"`, `"Failed"`, `"Canceled"`; or `az_job_active_statuses`, such
#'   as `"Queued"` or `"Running"`), or `"Unknown"` (character scalar).
#' @keywords internal
az_job_status <- function(run_id, resource_group, workspace) {
  result <- az_run(c(
    "ml",
    "job",
    "show",
    "--name",
    run_id,
    "--resource-group",
    resource_group,
    "--workspace-name",
    workspace,
    "--output",
    "json"
  ))

  parsed <- jsonlite::fromJSON(result$stdout)
  status <- parsed[["status"]]

  if (is.null(status) || !nzchar(status)) "Unknown" else status
}


#' Cancel an Azure ML job
#' @inheritParams az_job_status
#' @return Invisibly, `run_id`.
#' @keywords internal
az_job_cancel <- function(run_id, resource_group, workspace) {
  az_run(c(
    "ml",
    "job",
    "cancel",
    "--name",
    run_id,
    "--resource-group",
    resource_group,
    "--workspace-name",
    workspace
  ))
  invisible(run_id)
}
