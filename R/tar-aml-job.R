#' Azure ML Target Factory for targets
#'
#' A drop-in replacement for [targets::tar_target()] that offloads the target's
#' computation to an Azure ML compute cluster as an asynchronous command job.
#' Job state is tracked via a JSON token file so the pipeline survives local
#' sleep and reboot cycles.
#'
#' The command is captured with non-standard evaluation so \pkg{targets} can
#' detect upstream dependencies, and supports `!!` when `tidy_eval = TRUE`.
#'
#' @section Storage architecture:
#' This package assumes a split-storage deployment:
#' * **Code** lives on `workspacefileshare` (Azure Files). The project
#'   directory is uploaded as the job's code snapshot.
#' * **Pipeline cache** lives on `workspaceblobstore` (Azure Blob Storage) at
#'   `<datastore_uri>/<project>/`. The cluster links it to the project's
#'   targets store path before R runs. Locally, [tar_aml_meta_download()]
#'   links `objects/` and `azure_transfers/` to the same blob folder.
#'
#' Upstream values are sent to the cluster in
#' `azure_transfers/<target>-inputs.qs2`, together with the command. The
#' cluster loads the pipeline's packages and functions with
#' [targets::tar_load_globals()], evaluates the command, and writes
#' `azure_transfers/<target>-result.qs2`. Result files are kept after
#' completion so a failed local store write can be retried without a new job;
#' remove them with [tar_aml_clean_transfers()].
#'
#' @section Execution modes:
#' * **Cluster mode** — `AZUREML_RUN_ID` is set (the code is already running
#'   inside an Azure ML job). The command is evaluated directly.
#' * **Forced local mode** — `getOption("amltargets.local")` (or the older
#'   `tar_azure_ml_local` option) is `TRUE`, or `TAR_AZURE_ML_LOCAL=true`.
#' * **Hybrid mode** (default) — the target is submitted as an Azure ML
#'   command job and the R process running the target polls until it finishes.
#'   With the default `deployment = "main"` this blocks the main process; use a
#'   \pkg{crew} controller with `deployment = "worker"` to poll several jobs at
#'   once.
#'
#' @section Job settings:
#' Settings that do not change the result are read when the target runs, so
#' changing them does not invalidate the target. Each is resolved from the
#' argument, then the option, then the environment variable:
#'
#' | Argument | Option | Environment variable |
#' |---|---|---|
#' | `cluster` | `amltargets.cluster` | `AMLTARGETS_CLUSTER` |
#' | `datastore_uri` | `amltargets.datastore_uri` | `AMLTARGETS_DATASTORE_URI` |
#' | `resource_group` | `amltargets.resource_group` | `AZURE_RESOURCE_GROUP` |
#' | `workspace` | `amltargets.workspace` | `AZURE_ML_WORKSPACE` |
#' | `poll_interval` | `amltargets.poll_interval` | `AMLTARGETS_POLL_INTERVAL` |
#' | `max_wait` | `amltargets.max_wait` | `AMLTARGETS_MAX_WAIT` |
#'
#' Arguments supplied directly are written into the target's command, so
#' changing them reruns the target; prefer options or environment variables.
#' Environment variables also reach \pkg{crew} workers, options do not.
#'
#' A resume token records a fingerprint of the command, environment, and
#' upstream values. If these change while a job is running, the old job is
#' canceled and a new one submitted.
#'
#' @param name Symbol. The name of the target.
#' @param command Expression. The R expression to compute the target value.
#' @param cluster Character scalar. Azure ML compute cluster name.
#' @param datastore_path `r lifecycle::badge("deprecated")` Full datastore URI
#'   of the project's targets store. Use `datastore_uri` instead.
#' @param environment Character scalar. Azure ML environment reference, e.g.
#'   `"azureml:r-tidyverse@latest"`. Part of the command, since it can change
#'   the result.
#' @param resource_group Character scalar. Azure resource group name.
#' @param workspace Character scalar. Azure ML workspace name.
#' @param poll_interval Numeric scalar. Seconds between status polls. Defaults
#'   to `60`.
#' @param max_wait Numeric scalar. Maximum seconds to poll before giving up
#'   (the job keeps running and the token is retained). Defaults to `Inf`.
#' @param datastore_uri Character scalar. Azure ML datastore URI of the folder
#'   holding one targets store per project, e.g.
#'   `"azureml://datastores/workspaceblobstore/paths/pipeline/"`. The
#'   `TAR_PROJECT` name (default `"main"`) is appended.
#' @param tidy_eval Logical scalar. Whether to apply tidy evaluation (`!!`) to
#'   `command` and `pattern`, as in [targets::tar_target()].
#' @param pattern Language to define branching, as in [targets::tar_target()].
#' @param ... Additional arguments forwarded to [targets::tar_target_raw()],
#'   e.g. `format`, `packages`, `deployment`.
#'
#' @return A target object, as returned by [targets::tar_target()].
#'
#' @examples
#' \dontrun{
#' # Usually set once, e.g. in .Renviron:
#' # AZURE_RESOURCE_GROUP=my-rg
#' # AZURE_ML_WORKSPACE=my-ws
#' # AMLTARGETS_CLUSTER=cpu-cluster
#' # AMLTARGETS_DATASTORE_URI=azureml://datastores/workspaceblobstore/paths/pipeline/
#' list(
#'   tar_aml_job(
#'     heavy_model,
#'     train_model(data),
#'     environment = "azureml:r-tidyverse@latest"
#'   ),
#'   tar_aml_job(
#'     predictions,
#'     predict_model(heavy_model, region),
#'     environment = "azureml:r-tidyverse@latest",
#'     cluster = "gpu-cluster",
#'     pattern = map(region)
#'   )
#' )
#' }
#'
#' @export
tar_aml_job <- function(
  name,
  command,
  cluster = NULL,
  datastore_path = NULL,
  environment,
  resource_group = NULL,
  workspace = NULL,
  poll_interval = NULL,
  max_wait = NULL,
  datastore_uri = NULL,
  tidy_eval = targets::tar_option_get("tidy_eval"),
  pattern = NULL,
  ...
) {
  name <- targets::tar_deparse_language(substitute(name))
  envir <- targets::tar_option_get("envir")
  command <- targets::tar_tidy_eval(substitute(command), envir, tidy_eval)
  pattern <- substitute(pattern)
  if (!is.null(pattern)) {
    pattern <- targets::tar_tidy_eval(pattern, envir, tidy_eval)
  }

  if (!is.character(environment) || length(environment) != 1L) {
    cli::cli_abort(
      "{.arg environment} must be a single Azure ML environment reference."
    )
  }
  if (!is.null(datastore_path)) {
    lifecycle::deprecate_soft(
      "0.4.0",
      "tar_aml_job(datastore_path)",
      "tar_aml_job(datastore_uri)"
    )
  }
  if (!is.null(poll_interval)) {
    validate_seconds(poll_interval, "poll_interval", allow_inf = FALSE)
  }
  if (!is.null(max_wait)) {
    validate_seconds(max_wait, "max_wait")
  }

  # The `~` keeps the command visible to targets' dependency detection without
  # evaluating it. Only settings supplied directly enter the command.
  run_args <- list(
    deps = call("~", command),
    name = name,
    environment = environment,
    cluster = cluster,
    datastore_uri = datastore_uri,
    datastore_path = datastore_path,
    resource_group = resource_group,
    workspace = workspace,
    poll_interval = poll_interval,
    max_wait = max_wait
  ) |>
    purrr::compact()

  targets::tar_target_raw(
    name = name,
    command = as.call(c(quote(amltargets::tar_aml_job_run), run_args)),
    pattern = pattern,
    ...
  )
}


#' Run an Azure ML target
#'
#' Called by targets created with [tar_aml_job()] while the pipeline runs.
#' Not intended to be called directly.
#'
#' @param deps One-sided formula wrapping the target command. Its environment
#'   is the target's evaluation environment.
#' @param name Character scalar. Target name, used when not running inside a
#'   pipeline.
#' @inheritParams tar_aml_job
#'
#' @return The target value.
#' @keywords internal
#' @export
tar_aml_job_run <- function(
  deps,
  name,
  environment,
  cluster = NULL,
  datastore_uri = NULL,
  datastore_path = NULL,
  resource_group = NULL,
  workspace = NULL,
  poll_interval = NULL,
  max_wait = NULL
) {
  command <- deps[[2L]]
  envir <- base::environment(deps)

  if (is_aml_job() || is_local_mode()) {
    return(eval(command, envir = envir))
  }

  settings <- resolve_job_settings(
    cluster = cluster,
    datastore_uri = datastore_uri,
    datastore_path = datastore_path,
    resource_group = resource_group,
    workspace = workspace,
    poll_interval = poll_interval,
    max_wait = max_wait
  )
  key <- targets::tar_name(default = name)
  inputs <- collect_job_inputs(command, envir)
  fingerprint <- rlang::hash(list(deparse(command), environment, inputs))

  token <- if (token_exists(key)) read_token(key) else NULL
  if (!is.null(token) && !token_matches(token, fingerprint)) {
    discard_stale_job(key, token, settings)
    token <- NULL
  }

  if (!is.null(token) && identical(token$status, "completed")) {
    result_path <- job_result_path(key)
    if (fs::file_exists(result_path)) {
      cli::cli_inform(
        "Reusing completed Azure ML job {token$run_id} for target {.val {key}}."
      )
      return(qs2::qs_read(result_path))
    }
    delete_token(key)
    token <- NULL
  }

  if (is.null(token)) {
    run_id <- submit_aml_job(key, command, inputs, environment, settings)
    write_token(key, run_id, fingerprint)
    cli::cli_inform(
      "Submitted Azure ML job for target {.val {key}}. Run ID: {run_id}"
    )
  } else {
    run_id <- token$run_id
    cli::cli_inform(
      "Resuming Azure ML job for target {.val {key}}. Run ID: {run_id}"
    )
  }

  result <- await_aml_job(key, run_id, settings)
  write_token(key, run_id, fingerprint, status = "completed")
  delete_job_inputs(key)
  result
}


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

#' Whether forced local mode is on
#' @return Logical scalar.
#' @keywords internal
is_local_mode <- function() {
  isTRUE(getOption("amltargets.local")) ||
    isTRUE(getOption("tar_azure_ml_local")) ||
    identical(Sys.getenv("TAR_AZURE_ML_LOCAL"), "true")
}


#' Check a duration in seconds
#' @param x Value to check.
#' @param arg Character scalar. Argument name.
#' @param allow_inf Logical scalar. Whether `Inf` is allowed.
#' @return Invisibly, `x`.
#' @keywords internal
validate_seconds <- function(x, arg, allow_inf = TRUE) {
  ok <- is.numeric(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    x >= 0 &&
    (allow_inf || is.finite(x))
  if (!ok) {
    cli::cli_abort(
      "{.arg {arg}} must be a non-negative number of seconds{if (allow_inf) ' or `Inf`' else ''}."
    )
  }
  invisible(x)
}


#' Resolve a job setting from argument, option, or environment variable
#' @param value Argument value or `NULL`.
#' @param name Character scalar. Setting name (option `amltargets.<name>`).
#' @param env_var Character scalar. Environment variable name.
#' @param default Value used when nothing is set; `NULL` makes it required.
#' @return The resolved value.
#' @keywords internal
resolve_job_setting <- function(value, name, env_var, default = NULL) {
  if (!is.null(value)) {
    return(value)
  }
  value <- aml_setting(name)
  if (!is.null(value)) {
    return(value)
  }
  value <- Sys.getenv(env_var)
  if (nzchar(value)) {
    return(value)
  }
  if (!is.null(default)) {
    return(default)
  }
  cli::cli_abort(
    c(
      "Azure ML job setting {.arg {name}} is not set.",
      "i" = "Supply it to {.fn tar_aml_job}, set {.code options(amltargets.{name} = ...)}, or set {.envvar {env_var}}."
    )
  )
}


#' Resolve all job settings at run time
#' @inheritParams tar_aml_job
#' @return Named list.
#' @keywords internal
resolve_job_settings <- function(
  cluster,
  datastore_uri,
  datastore_path,
  resource_group,
  workspace,
  poll_interval,
  max_wait
) {
  if (is.null(datastore_path)) {
    datastore_uri <- resolve_job_setting(
      datastore_uri,
      "datastore_uri",
      "AMLTARGETS_DATASTORE_URI"
    )
    project <- Sys.getenv("TAR_PROJECT", "main")
    datastore_path <- paste0(sub("/+$", "", datastore_uri), "/", project, "/")
  }
  poll_interval <- as.numeric(resolve_job_setting(
    poll_interval,
    "poll_interval",
    "AMLTARGETS_POLL_INTERVAL",
    default = 60
  ))
  max_wait <- as.numeric(resolve_job_setting(
    max_wait,
    "max_wait",
    "AMLTARGETS_MAX_WAIT",
    default = Inf
  ))
  validate_seconds(poll_interval, "poll_interval", allow_inf = FALSE)
  validate_seconds(max_wait, "max_wait")

  list(
    cluster = resolve_job_setting(cluster, "cluster", "AMLTARGETS_CLUSTER"),
    datastore_path = datastore_path,
    resource_group = resolve_job_setting(
      resource_group,
      "resource_group",
      "AZURE_RESOURCE_GROUP"
    ),
    workspace = resolve_job_setting(
      workspace,
      "workspace",
      "AZURE_ML_WORKSPACE"
    ),
    poll_interval = poll_interval,
    max_wait = max_wait
  )
}


#' Collect the upstream values a command needs
#'
#' Functions are excluded: the cluster loads them with
#' [targets::tar_load_globals()].
#'
#' @param command Language object.
#' @param envir Environment the command is evaluated in.
#' @return Named list of values.
#' @keywords internal
collect_job_inputs <- function(command, envir) {
  symbols <- targets::tar_deps_raw(command)
  found <- symbols[purrr::map_lgl(symbols, \(s) exists(s, envir = envir))]
  mget(found, envir = envir, inherits = TRUE) |> purrr::discard(is.function)
}


#' Whether a token belongs to the current command and inputs
#' @param token List from [read_token()].
#' @param fingerprint Character scalar.
#' @return Logical scalar.
#' @keywords internal
token_matches <- function(token, fingerprint) {
  is.null(token$fingerprint) || identical(token$fingerprint, fingerprint)
}


#' Cancel and forget a job whose command or inputs changed
#' @param key Character scalar. Target or branch name.
#' @param token List from [read_token()].
#' @param settings List from [resolve_job_settings()].
#' @return Invisibly, `NULL`.
#' @keywords internal
discard_stale_job <- function(key, token, settings) {
  cli::cli_warn(
    "Command or inputs of target {.val {key}} changed since Azure ML job {token$run_id} was submitted; submitting a new job."
  )
  if (!identical(token$status, "completed")) {
    tryCatch(
      az_job_cancel(token$run_id, settings$resource_group, settings$workspace),
      error = \(e) {
        cli::cli_warn(
          c(
            "Could not cancel Azure ML job {token$run_id}.",
            "x" = "{conditionMessage(e)}"
          )
        )
      }
    )
  }
  delete_job_files(key)
  delete_token(key)
  invisible(NULL)
}


#' Write the job payload and submit an Azure ML job
#' @param key Character scalar. Target or branch name.
#' @param command Language object.
#' @param inputs Named list of upstream values.
#' @param environment Character scalar. Azure ML environment.
#' @param settings List from [resolve_job_settings()].
#' @return Run ID (character scalar).
#' @keywords internal
submit_aml_job <- function(key, command, inputs, environment, settings) {
  delete_job_files(key)
  write_job_inputs(key, command, inputs)
  submitted <- FALSE
  on.exit(if (!submitted) delete_job_files(key), add = TRUE)

  script_file <- fs::path(paste0("_amltargets_", fs::path_sanitize(key), ".R"))
  writeLines(job_script(key), script_file)
  on.exit(fs::file_delete(script_file), add = TRUE)

  yaml_path <- az_job_spec(
    target_name = key,
    cluster_command = paste("Rscript", shQuote(script_file)),
    cluster = settings$cluster,
    datastore_path = settings$datastore_path,
    environment = environment
  )
  on.exit(
    if (fs::file_exists(yaml_path)) fs::file_delete(yaml_path),
    add = TRUE
  )

  run_id <- az_job_submit(
    yaml_path,
    settings$resource_group,
    settings$workspace
  )
  submitted <- TRUE
  run_id
}


#' Get a job status, retrying transient Azure CLI errors
#' @param run_id,resource_group,workspace Character scalars.
#' @param attempts Integer scalar. Number of tries.
#' @return Character scalar status.
#' @keywords internal
poll_job_status <- function(run_id, resource_group, workspace, attempts = 3L) {
  for (attempt in seq_len(attempts)) {
    status <- tryCatch(
      az_job_status(run_id, resource_group, workspace),
      error = \(e) e
    )
    if (!inherits(status, "error")) {
      return(status)
    }
    if (attempt == attempts) {
      cli::cli_abort(
        "Could not get the status of Azure ML job {run_id}; the resume token was retained.",
        parent = status
      )
    }
    cli::cli_warn(
      c(
        "Azure CLI status check failed (attempt {attempt} of {attempts}); retrying.",
        "x" = "{conditionMessage(status)}"
      )
    )
    Sys.sleep(5 * 2^(attempt - 1L))
  }
}


#' Poll an Azure ML job until it finishes and read its result
#' @param key Character scalar. Target or branch name.
#' @param run_id Character scalar.
#' @param settings List from [resolve_job_settings()].
#' @param result_attempts Integer scalar. Polls to wait for the result file
#'   after the job completes, to allow for blobfuse caching.
#' @return The target value.
#' @keywords internal
await_aml_job <- function(key, run_id, settings, result_attempts = 3L) {
  started <- proc.time()[["elapsed"]]
  missing_result <- 0L

  repeat {
    waited <- proc.time()[["elapsed"]] - started
    if (waited >= settings$max_wait) {
      cli::cli_abort(
        "Wait limit of {settings$max_wait} seconds reached for Azure ML job {run_id}; polling stopped, the remote job continues, and the resume token was retained."
      )
    }

    status <- poll_job_status(
      run_id,
      settings$resource_group,
      settings$workspace
    )

    if (identical(status, "Completed")) {
      result_path <- job_result_path(key)
      if (fs::file_exists(result_path)) {
        return(qs2::qs_read(result_path))
      }
      missing_result <- missing_result + 1L
      if (missing_result >= result_attempts) {
        cli::cli_abort(
          "Azure ML job {run_id} completed, but its result file is missing: {.path {result_path}}. The resume token was retained."
        )
      }
    } else if (status %in% az_job_terminal_statuses) {
      delete_job_files(key)
      delete_token(key)
      cli::cli_abort(
        "Azure ML job {run_id} for target {.val {key}} ended with status: {status}."
      )
    }

    sleep_for <- min(settings$poll_interval, settings$max_wait - waited)
    cli::cli_inform(
      "{format(Sys.time(), '%Y-%m-%d %H:%M:%S')} Job {run_id} status: {status}. Polling again in {round(sleep_for)}s..."
    )
    Sys.sleep(sleep_for)
  }
}
