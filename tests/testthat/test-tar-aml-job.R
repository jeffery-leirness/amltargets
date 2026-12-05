ENV_REF <- "azureml:r-base:1"

local_job_settings <- function(env = parent.frame()) {
  withr::local_envvar(
    c(
      AZURE_RESOURCE_GROUP = "my-rg",
      AZURE_ML_WORKSPACE = "my-ws",
      AMLTARGETS_CLUSTER = "cpu-cluster",
      AMLTARGETS_DATASTORE_URI = "azureml://datastores/blob/paths/pipeline/",
      AMLTARGETS_POLL_INTERVAL = "1",
      AMLTARGETS_MAX_WAIT = "",
      AZUREML_RUN_ID = "",
      TAR_AZURE_ML_LOCAL = "",
      TAR_PROJECT = NA
    ),
    .local_envir = env
  )
  local_mocked_bindings(
    Sys.sleep = function(x) invisible(NULL),
    .package = "base",
    .env = env
  )
}

write_result <- function(key, value) {
  path <- amltargets:::job_result_path(key)
  fs::dir_create(fs::path_dir(path))
  qs2::qs_save(value, path)
}

run_job <- function(
  command = quote(1 + 1),
  name = "t",
  envir = globalenv(),
  ...
) {
  deps <- stats::as.formula(call("~", command), env = envir)
  amltargets::tar_aml_job_run(
    deps = deps,
    name = name,
    environment = ENV_REF,
    ...
  )
}


# ---------------------------------------------------------------------------
# Target factory: tar_aml_job()
# ---------------------------------------------------------------------------

test_that("tar_aml_job returns a target with the captured name", {
  t <- tar_aml_job(heavy_model, train_model(data), environment = ENV_REF)
  expect_s3_class(t, "tar_target")
  expect_equal(t$settings$name, "heavy_model")
})


test_that("tar_aml_job command calls tar_aml_job_run and keeps dependencies", {
  t <- tar_aml_job(result_target, sqrt(x) + y, environment = ENV_REF)
  expect_match(
    paste(deparse(t$command$expr), collapse = " "),
    "amltargets::tar_aml_job_run"
  )
  expect_true(all(c("x", "y") %in% targets::tar_deps_raw(t$command$expr)))
})


test_that("runtime-only settings stay out of the command unless supplied", {
  withr::local_envvar(c(AZURE_RESOURCE_GROUP = "rg-a"))
  a <- tar_aml_job(t, f(x), environment = ENV_REF)
  withr::local_envvar(c(AZURE_RESOURCE_GROUP = "rg-b"))
  b <- tar_aml_job(t, f(x), environment = ENV_REF)
  expect_identical(a$command$hash, b$command$hash)
  expect_no_match(paste(deparse(a$command$expr), collapse = " "), "rg-a")

  c <- tar_aml_job(t, f(x), environment = ENV_REF, max_wait = 120)
  expect_match(paste(deparse(c$command$expr), collapse = " "), "max_wait = 120")
})


test_that("the environment is part of the command", {
  a <- tar_aml_job(t, f(x), environment = "azureml:a:1")
  b <- tar_aml_job(t, f(x), environment = "azureml:b:1")
  expect_false(identical(a$command$hash, b$command$hash))
})


test_that("tar_aml_job validates durations", {
  expect_error(
    tar_aml_job(t, 1, environment = ENV_REF, max_wait = -1),
    "non-negative"
  )
  expect_error(
    tar_aml_job(t, 1, environment = ENV_REF, poll_interval = Inf),
    "non-negative"
  )
})


test_that("tar_aml_job supports pattern, tidy eval, and ... passthrough", {
  # tidy eval uses tar_option_get("envir"), the global environment by default
  assign("value", 5, envir = globalenv())
  withr::defer(rm("value", envir = globalenv()))
  t <- tar_aml_job(
    branched,
    f(x, !!value),
    environment = ENV_REF,
    pattern = map(x),
    format = "rds"
  )
  expect_equal(t$settings$format, "rds")
  expect_equal(t$settings$pattern[[1L]], quote(map(x)))
  expect_match(
    paste(deparse(t$command$expr), collapse = " "),
    "f(x, 5)",
    fixed = TRUE
  )
})


test_that("datastore_path is deprecated but still used", {
  withr::local_options(lifecycle_verbosity = "warning")
  expect_warning(
    t <- tar_aml_job(
      t,
      1,
      environment = ENV_REF,
      datastore_path = "azureml://x/"
    ),
    "deprecated"
  )
  expect_match(paste(deparse(t$command$expr), collapse = " "), "azureml://x/")
})


# ---------------------------------------------------------------------------
# Runtime: tar_aml_job_run()
# ---------------------------------------------------------------------------

test_that("evaluates directly on the cluster or in forced local mode", {
  withr::with_envvar(
    c(AZUREML_RUN_ID = "run"),
    expect_equal(run_job(quote(40 + 2)), 42)
  )
  withr::with_options(
    list(amltargets.local = TRUE),
    expect_equal(run_job(quote(100)), 100)
  )
  withr::with_options(
    list(tar_azure_ml_local = TRUE),
    expect_equal(run_job(quote(1)), 1)
  )
  withr::with_envvar(
    c(TAR_AZURE_ML_LOCAL = "true"),
    expect_equal(run_job(quote(2 + 2)), 4)
  )
})


test_that("missing settings are reported at run time", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  withr::local_envvar(c(AZURE_RESOURCE_GROUP = ""))
  expect_error(run_job(), "AZURE_RESOURCE_GROUP")
})


test_that("submits a job, sends inputs, and reads the result", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  spec_args <- NULL
  local_mocked_bindings(
    az_job_spec = function(...) {
      spec_args <<- list(...)
      "fake.yml"
    },
    az_job_submit = function(...) {
      write_result("t", "target_result")
      "run-001"
    },
    az_job_status = function(...) "Completed"
  )
  envir <- new.env()
  envir$x <- 10

  expect_equal(run_job(quote(sqrt(x)), envir = envir), "target_result")
  expect_equal(
    spec_args$datastore_path,
    "azureml://datastores/blob/paths/pipeline/main/"
  )
  expect_equal(spec_args$cluster, "cpu-cluster")
  token <- amltargets:::read_token("t")
  expect_equal(token$status, "completed")
  expect_false(fs::file_exists(amltargets:::job_inputs_path("t")))
  expect_true(fs::file_exists(amltargets:::job_result_path("t")))
  expect_length(fs::dir_ls(".", regexp = "_amltargets_"), 0L)
})


test_that("job inputs contain the command and upstream values only", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  payload <- NULL
  local_mocked_bindings(
    az_job_spec = function(...) "fake.yml",
    az_job_submit = function(...) {
      payload <<- qs2::qs_read(amltargets:::job_inputs_path("t"))
      stop("stop after submit")
    }
  )
  envir <- new.env()
  envir$x <- 1:3
  envir$helper <- function(v) v

  expect_error(run_job(quote(helper(x)), envir = envir), "stop after submit")
  expect_equal(payload$command, quote(helper(x)))
  expect_equal(payload$inputs, list(x = 1:3))
})


test_that("temporary job files are removed when submission fails", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  local_mocked_bindings(
    az_job_spec = function(...) {
      writeLines("temporary yaml", "job.yaml")
      "job.yaml"
    },
    az_job_submit = function(...) stop("submission failed")
  )

  expect_error(run_job(), "submission failed")
  expect_length(fs::dir_ls(".", regexp = "_amltargets_"), 0L)
  expect_false(fs::file_exists("job.yaml"))
  expect_false(fs::file_exists(amltargets:::job_inputs_path("t")))
  expect_false(amltargets:::token_exists("t"))
})


test_that("branches use separate keys", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  local_mocked_bindings(
    tar_name = function(default) "t_abc123",
    .package = "targets"
  )
  local_mocked_bindings(
    az_job_spec = function(target_name, ...) {
      expect_equal(target_name, "t_abc123")
      "fake.yml"
    },
    az_job_submit = function(...) {
      write_result("t_abc123", "branch")
      "run-b"
    },
    az_job_status = function(...) "Completed"
  )

  expect_equal(run_job(), "branch")
  expect_true(amltargets:::token_exists("t_abc123"))
  expect_false(amltargets:::token_exists("t"))
})


test_that("resumes a running job without resubmitting", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  amltargets:::write_token("t", "run-existing")
  write_result("t", "resumed")
  local_mocked_bindings(
    az_job_spec = function(...) stop("must not build a spec"),
    az_job_submit = function(...) stop("must not submit"),
    az_job_status = function(run_id, ...) {
      expect_equal(run_id, "run-existing")
      "Completed"
    }
  )

  expect_equal(run_job(), "resumed")
})


test_that("a changed command cancels the old job and resubmits", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  amltargets:::write_token("t", "run-old", fingerprint = "stale")
  canceled <- NULL
  local_mocked_bindings(
    az_job_cancel = function(run_id, ...) canceled <<- run_id,
    az_job_spec = function(...) "fake.yml",
    az_job_submit = function(...) {
      write_result("t", "fresh")
      "run-new"
    },
    az_job_status = function(...) "Completed"
  )

  expect_warning(result <- run_job(), "changed")
  expect_equal(result, "fresh")
  expect_equal(canceled, "run-old")
  expect_equal(amltargets:::read_token("t")$run_id, "run-new")
})


test_that("a completed job with the same fingerprint is reused", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  local_mocked_bindings(
    az_job_spec = function(...) "fake.yml",
    az_job_submit = function(...) {
      write_result("t", "first")
      "run-1"
    },
    az_job_status = function(...) "Completed"
  )
  run_job()

  local_mocked_bindings(
    az_job_submit = function(...) stop("must not resubmit"),
    az_job_status = function(...) stop("must not poll")
  )
  expect_equal(run_job(), "first")
})


test_that("wait limit retains the token", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  local_mocked_bindings(
    az_job_spec = function(...) "fake.yml",
    az_job_submit = function(...) "run-timeout",
    az_job_status = function(...) stop("must not poll after zero wait")
  )

  expect_error(run_job(max_wait = 0), "resume token was retained")
  expect_true(amltargets:::token_exists("t"))
})


test_that("a completed job with a missing result retries, then keeps the token", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  polls <- 0L
  local_mocked_bindings(
    az_job_spec = function(...) "fake.yml",
    az_job_submit = function(...) "run-missing",
    az_job_status = function(...) {
      polls <<- polls + 1L
      "Completed"
    }
  )

  expect_error(run_job(), "resume token was retained")
  expect_equal(polls, 3L)
  expect_true(amltargets:::token_exists("t"))
})


test_that("failed and canceled jobs delete the token and inputs", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  for (status in c("Failed", "Canceled")) {
    local_mocked_bindings(
      az_job_spec = function(...) "fake.yml",
      az_job_submit = function(...) "run-x",
      az_job_status = function(...) status
    )
    expect_error(run_job(), status)
    expect_false(amltargets:::token_exists("t"))
    expect_false(fs::file_exists(amltargets:::job_inputs_path("t")))
  }
})


test_that("polls while running and retries transient status errors", {
  withr::local_dir(withr::local_tempdir())
  local_job_settings()
  calls <- 0L
  local_mocked_bindings(
    az_job_spec = function(...) "fake.yml",
    az_job_submit = function(...) "run-poll",
    az_job_status = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        stop("network blip")
      }
      if (calls == 2L) {
        return("Running")
      }
      write_result("t", "polled")
      "Completed"
    }
  )

  expect_warning(result <- run_job(), "retrying")
  expect_equal(result, "polled")
  expect_equal(calls, 3L)
})


test_that("job_script loads globals and does not read pipeline metadata", {
  script <- amltargets:::job_script("t_abc")
  expect_true(any(grepl("tar_load_globals", script, fixed = TRUE)))
  expect_false(any(grepl("tar_network|tar_load\\(", script)))
  expect_true(any(grepl("t_abc-inputs.qs2", script, fixed = TRUE)))
})


test_that("job_script evaluates the payload and writes the result", {
  tmp <- withr::local_tempdir()
  withr::local_dir(tmp)
  writeLines("double <- function(v) v * 2", "_targets.R")
  fs::dir_create("_targets/azure_transfers")
  qs2::qs_save(
    list(command = quote(double(x)), inputs = list(x = 21)),
    "_targets/azure_transfers/k-inputs.qs2"
  )
  writeLines(amltargets:::job_script("k"), "job.R")
  callr::rscript("job.R", show = FALSE)
  expect_equal(qs2::qs_read("_targets/azure_transfers/k-result.qs2"), 42)
})


test_that("tar_aml_clean_transfers removes completed jobs only", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(TAR_PROJECT = NA))
  amltargets:::write_token("done", "run-1", status = "completed")
  write_result("done", 1)
  amltargets:::write_token("running", "run-2")

  expect_equal(tar_aml_clean_transfers(), "done")
  expect_false(amltargets:::token_exists("done"))
  expect_false(fs::file_exists(amltargets:::job_result_path("done")))
  expect_true(amltargets:::token_exists("running"))
})
