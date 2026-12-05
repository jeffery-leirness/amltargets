test_that("resolve_azure_arg returns supplied value when non-NULL", {
  result <- amltargets:::resolve_azure_arg(
    "my-rg",
    "AZURE_RESOURCE_GROUP",
    "resource_group"
  )
  expect_equal(result, "my-rg")
})

test_that("resolve_azure_arg falls back to env var when value is NULL", {
  withr::with_envvar(c(AZURE_RESOURCE_GROUP = "env-rg"), {
    result <- amltargets:::resolve_azure_arg(
      NULL,
      "AZURE_RESOURCE_GROUP",
      "resource_group"
    )
    expect_equal(result, "env-rg")
  })
})

test_that("resolve_azure_arg stops when neither value nor env var is set", {
  withr::with_envvar(c(AZURE_RESOURCE_GROUP = ""), {
    expect_error(
      amltargets:::resolve_azure_arg(
        NULL,
        "AZURE_RESOURCE_GROUP",
        "resource_group"
      ),
      regexp = "AZURE_RESOURCE_GROUP"
    )
  })
})

test_that("Azure code snapshot warns if the targets cache is not ignored", {
  tmp <- withr::local_tempdir()
  fs::dir_create(fs::path(tmp, "_targets"))

  expect_warning(
    amltargets:::warn_if_targets_not_ignored(tmp, "_targets"),
    regexp = "excludes it"
  )

  writeLines("_targets/", fs::path(tmp, ".amlignore"))
  expect_invisible(amltargets:::warn_if_targets_not_ignored(tmp, "_targets"))
})


test_that("store_is_ignored handles .gitignore fallback and glob variants", {
  tmp <- withr::local_tempdir()
  expect_false(amltargets:::store_is_ignored(tmp, "_targets"))

  writeLines(c("# cache", "/_targets/**"), fs::path(tmp, ".gitignore"))
  expect_true(amltargets:::store_is_ignored(tmp, "_targets"))

  writeLines("stores/region_a/*", fs::path(tmp, ".gitignore"))
  expect_true(amltargets:::store_is_ignored(tmp, "stores/region_a"))

  # .amlignore takes precedence over .gitignore
  writeLines("other/", fs::path(tmp, ".amlignore"))
  expect_false(amltargets:::store_is_ignored(tmp, "stores/region_a"))
})


test_that("az_job_spec links the configured project store", {
  path <- amltargets:::az_job_spec(
    target_name = "t",
    cluster_command = "Rscript x.R",
    cluster = "cpu",
    datastore_path = "azureml://x/",
    environment = "azureml:r:1",
    store = "stores/region_a"
  )
  on.exit(unlink(path))
  parsed <- yaml::read_yaml(path)
  expect_match(parsed$command, "rm -rf 'stores/region_a'", fixed = TRUE)
  expect_match(
    parsed$command,
    "ln -sfn ${{outputs.cluster_targets_dir}} 'stores/region_a'",
    fixed = TRUE
  )
})


test_that("az errors keep braces from stderr intact", {
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(...) {
      list(status = 1L, stdout = "", stderr = '{"error": "x"}')
    },
    .package = "processx"
  )
  expect_error(
    amltargets:::az_job_submit("f.yml", "rg", "ws"),
    regexp = "\\{\"error\""
  )
})


test_that("az_run aborts when the Azure CLI is missing", {
  local_mocked_bindings(az_available = function() FALSE)
  expect_error(
    amltargets:::az_job_status("r", "rg", "ws"),
    regexp = "Azure CLI"
  )
})


test_that("az_job_spec sets outputs$cluster_targets_dir$mode to rw_mount", {
  path <- amltargets:::az_job_spec(
    target_name = "my_target",
    cluster_command = "1 + 1",
    cluster = "cpu-cluster",
    datastore_path = "azureml://datastores/workspaceblobstore/paths/targets/",
    environment = "azureml:r-base:1"
  )
  on.exit(unlink(path))

  parsed <- yaml::read_yaml(path)
  expect_equal(parsed$outputs$cluster_targets_dir$mode, "rw_mount")
  expect_equal(parsed$outputs$cluster_targets_dir$type, "uri_folder")
  expect_equal(
    parsed$outputs$cluster_targets_dir$path,
    "azureml://datastores/workspaceblobstore/paths/targets/"
  )
})


test_that("az_job_spec command string replaces the store with the datastore link", {
  path <- amltargets:::az_job_spec(
    target_name = "cmd_target",
    cluster_command = "targets::tar_make()",
    cluster = "cpu-cluster",
    datastore_path = "azureml://datastores/workspaceblobstore/paths/targets/",
    environment = "azureml:r-base:1"
  )
  on.exit(unlink(path))

  parsed <- yaml::read_yaml(path)
  expect_match(
    parsed$command,
    "ln -sfn ${{outputs.cluster_targets_dir}} '_targets' &&",
    fixed = TRUE
  )
  expect_match(parsed$command, "targets::tar_make()", fixed = TRUE)
})


test_that("az_job_spec sets code field to current working directory", {
  path <- amltargets:::az_job_spec(
    target_name = "code_target",
    cluster_command = "1 + 1",
    cluster = "cpu-cluster",
    datastore_path = "azureml://datastores/workspaceblobstore/paths/targets/",
    environment = "azureml:r-base:1"
  )
  on.exit(unlink(path))

  parsed <- yaml::read_yaml(path)
  expect_equal(parsed$code, getwd())
})


test_that("az_job_spec sets environment, compute, and display name from arguments", {
  path <- amltargets:::az_job_spec(
    target_name = "struct_target",
    cluster_command = "1 + 1",
    cluster = "gpu-cluster",
    datastore_path = "azureml://datastores/workspaceblobstore/paths/targets/",
    environment = "azureml:r-tidymodels:2"
  )
  on.exit(unlink(path))

  parsed <- yaml::read_yaml(path)
  expect_equal(parsed$environment, "azureml:r-tidymodels:2")
  expect_equal(parsed$compute, "gpu-cluster")
  expect_equal(parsed$display_name, "struct_target")
  expect_equal(parsed$experiment_name, fs::path_file(getwd()))
})


test_that("az_job_submit returns the run ID on success", {
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(...) {
      list(status = 0L, stdout = "run-abc-123\n", stderr = "")
    },
    .package = "processx"
  )
  run_id <- amltargets:::az_job_submit("fake.yml", "my-rg", "my-ws")
  expect_equal(run_id, "run-abc-123")
})


test_that("az_job_submit stops on non-zero exit code", {
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(...) list(status = 1L, stdout = "", stderr = "auth error"),
    .package = "processx"
  )
  expect_error(
    amltargets:::az_job_submit("fake.yml", "my-rg", "my-ws"),
    regexp = "az ml job create failed"
  )
})


test_that("az_job_status parses Completed correctly", {
  json_out <- jsonlite::toJSON(list(status = "Completed"), auto_unbox = TRUE)
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(...) list(status = 0L, stdout = json_out, stderr = ""),
    .package = "processx"
  )
  status <- amltargets:::az_job_status("run-abc-123", "my-rg", "my-ws")
  expect_equal(status, "Completed")
})


test_that("az_job_status parses Failed correctly", {
  json_out <- jsonlite::toJSON(list(status = "Failed"), auto_unbox = TRUE)
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(...) list(status = 0L, stdout = json_out, stderr = ""),
    .package = "processx"
  )
  status <- amltargets:::az_job_status("run-abc-123", "my-rg", "my-ws")
  expect_equal(status, "Failed")
})


test_that("az_job_status stops on non-zero exit code", {
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(...) list(status = 1L, stdout = "", stderr = "not found"),
    .package = "processx"
  )
  expect_error(
    amltargets:::az_job_status("run-abc-123", "my-rg", "my-ws"),
    regexp = "az ml job show failed"
  )
})


test_that("az_job_spec passes TAR_PROJECT to the job", {
  path <- amltargets:::az_job_spec(
    target_name = "t",
    cluster_command = "Rscript x.R",
    cluster = "cpu",
    datastore_path = "azureml://x/",
    environment = "azureml:r:1",
    project = "region_a"
  )
  on.exit(unlink(path))
  expect_equal(
    yaml::read_yaml(path)$environment_variables$TAR_PROJECT,
    "region_a"
  )
})


test_that("az_job_cancel calls az ml job cancel", {
  seen <- NULL
  local_mocked_bindings(az_available = function() TRUE)
  local_mocked_bindings(
    run = function(command, args, ...) {
      seen <<- args
      list(status = 0L, stdout = "", stderr = "")
    },
    .package = "processx"
  )
  amltargets:::az_job_cancel("run-1", "rg", "ws")
  expect_equal(seen[1:5], c("ml", "job", "cancel", "--name", "run-1"))
})
