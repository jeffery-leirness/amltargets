local_store_mock <- function(local_store, env = parent.frame()) {
  local_mocked_bindings(
    tar_config_get = function(...) as.character(local_store),
    .package = "targets",
    .env = env
  )
}


test_that("dir_ls_no_anchor excludes the .keep anchor", {
  tmp <- withr::local_tempdir()
  fs::file_touch(fs::path(tmp, ".keep"))
  fs::file_touch(fs::path(tmp, "real.txt"))

  result <- amltargets:::dir_ls_no_anchor(tmp)
  expect_equal(fs::path_file(result), "real.txt")
})


test_that("keep_anchor adds .keep to an empty directory", {
  tmp <- withr::local_tempdir()
  empty <- fs::path(tmp, "empty")

  amltargets:::keep_anchor(empty)
  expect_true(fs::file_exists(fs::path(empty, ".keep")))
})


test_that("keep_anchor removes .keep once a directory is non-empty", {
  tmp <- withr::local_tempdir()
  fs::file_touch(fs::path(tmp, ".keep"))
  fs::file_touch(fs::path(tmp, "data.rds"))

  amltargets:::keep_anchor(tmp)
  expect_false(fs::file_exists(fs::path(tmp, ".keep")))
})


test_that("tar_aml_meta_download copies metadata and repairs a broken link", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  project <- "region_a"

  cloud_meta <- fs::path(cloud_base, project, "meta")
  cloud_objects <- fs::path(cloud_base, project, "objects")
  fs::dir_create(c(cloud_meta, cloud_objects, local_store))
  fs::link_create(
    fs::path(tmp, "missing_objects"),
    fs::path(local_store, "objects")
  )
  writeLines("meta-contents", fs::path(cloud_meta, "meta"))
  local_store_mock(local_store)

  result <- tar_aml_meta_download(
    cloud_store_base = cloud_base,
    project = project
  )

  expect_equal(fs::path_abs(result), fs::path_abs(local_store))
  expect_true(fs::file_exists(fs::path(local_store, "meta", "meta")))
  local_objects <- fs::path(local_store, "objects")
  expect_true(fs::link_exists(local_objects))
  expect_equal(
    fs::path_abs(fs::link_path(local_objects)),
    fs::path_abs(cloud_objects)
  )
})


test_that("tar_aml_meta_download re-links objects pointing elsewhere", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  other <- fs::path(tmp, "other_objects")
  fs::dir_create(c(local_store, other))
  fs::link_create(other, fs::path(local_store, "objects"))
  local_store_mock(local_store)

  tar_aml_meta_download(cloud_store_base = cloud_base, project = "a")

  expect_equal(
    fs::path_abs(fs::link_path(fs::path(local_store, "objects"))),
    fs::path_abs(fs::path(cloud_base, "a", "objects"))
  )
})


test_that("tar_aml_meta_download refuses to replace a real objects dir", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  fs::dir_create(fs::path(local_store, "objects"))
  writeLines("x", fs::path(local_store, "objects", "obj"))
  local_store_mock(local_store)

  expect_error(
    tar_aml_meta_download(cloud_store_base = fs::path(tmp, "c"), project = "a"),
    regexp = "real directory"
  )
  expect_true(fs::file_exists(fs::path(local_store, "objects", "obj")))
})


test_that("tar_aml_meta_download refuses to overwrite unuploaded metadata", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  fs::dir_create(c(
    fs::path(local_store, "meta"),
    fs::path(cloud_base, "a", "meta")
  ))
  writeLines("cloud", fs::path(cloud_base, "a", "meta", "meta"))
  writeLines("local", fs::path(local_store, "meta", "meta"))
  local_store_mock(local_store)

  expect_error(
    tar_aml_meta_download(cloud_store_base = cloud_base, project = "a"),
    regexp = "never uploaded"
  )
  tar_aml_meta_download(
    cloud_store_base = cloud_base,
    project = "a",
    force = TRUE
  )
  expect_equal(readLines(fs::path(local_store, "meta", "meta")), "cloud")
})


test_that("tar_aml_meta_upload copies metadata and releases the lock", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  project <- "region_a"

  fs::dir_create(fs::path(local_store, "meta"))
  writeLines("m", fs::path(local_store, "meta", "meta"))
  fs::dir_create(fs::path(cloud_base, project, "meta"))
  writeLines("old", fs::path(cloud_base, project, "meta", "meta"))
  local_store_mock(local_store)

  expect_true(tar_aml_meta_upload(
    cloud_store_base = cloud_base,
    project = project
  ))
  cloud_meta <- fs::path(cloud_base, project, "meta")
  expect_equal(readLines(fs::path(cloud_meta, "meta")), "m")
  expect_length(fs::dir_ls(cloud_meta, regexp = "tmp-"), 0L)
  expect_false(fs::file_exists(fs::path(
    cloud_base,
    project,
    ".amltargets-lock"
  )))
})


test_that("tar_aml_meta_upload aborts while another session holds the lock", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  fs::dir_create(c(fs::path(local_store, "meta"), fs::path(cloud_base, "a")))
  writeLines("m", fs::path(local_store, "meta", "meta"))
  writeLines("other-host", fs::path(cloud_base, "a", ".amltargets-lock"))
  local_store_mock(local_store)

  expect_error(
    tar_aml_meta_upload(cloud_store_base = cloud_base, project = "a"),
    regexp = "Another session"
  )
})


test_that("tar_aml_meta_upload aborts when the cloud changed since last sync", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  cloud_meta <- fs::path(cloud_base, "a", "meta")
  fs::dir_create(cloud_meta)
  writeLines("v1", fs::path(cloud_meta, "meta"))
  local_store_mock(local_store)

  tar_aml_meta_download(cloud_store_base = cloud_base, project = "a")
  writeLines("cluster-v2", fs::path(cloud_meta, "meta"))
  writeLines("local-v2", fs::path(local_store, "meta", "meta"))

  expect_error(
    tar_aml_meta_upload(cloud_store_base = cloud_base, project = "a"),
    regexp = "changed since"
  )
  tar_aml_meta_upload(
    cloud_store_base = cloud_base,
    project = "a",
    force = TRUE
  )
  expect_equal(readLines(fs::path(cloud_meta, "meta")), "local-v2")
})


test_that("tar_aml_destroy_local removes parity links but preserves user links", {
  tmp <- withr::local_tempdir()

  withr::with_dir(tmp, {
    local_store <- fs::path(tmp, "_targets")
    fs::dir_create(local_store)
    fs::dir_create("data")
    target <- fs::path(tmp, "target")
    fs::dir_create(target)
    fs::link_create(target, fs::path("data", "blob_storage"))
    fs::link_create(target, fs::path("data", "workspace"))
    fs::link_create(target, fs::path("data", "user_data"))
    local_store_mock(local_store)

    expect_true(tar_aml_destroy_local(project = "region_a", link_dir = "data"))
    expect_false(fs::dir_exists(local_store))
    expect_false(fs::link_exists(fs::path("data", "blob_storage")))
    expect_false(fs::link_exists(fs::path("data", "workspace")))
    expect_true(fs::link_exists(fs::path("data", "user_data")))
  })
})


test_that("tar_aml_destroy_local supports custom parity link names", {
  tmp <- withr::local_tempdir()

  withr::with_dir(tmp, {
    local_store <- fs::path(tmp, "_targets")
    fs::dir_create(local_store)
    fs::dir_create("data")
    target <- fs::path(tmp, "target")
    fs::dir_create(target)
    fs::link_create(target, fs::path("data", "blob_mount"))
    fs::link_create(target, fs::path("data", "workspace_mount"))
    fs::link_create(target, fs::path("data", "user_link"))
    local_store_mock(local_store)

    tar_aml_destroy_local(
      project = "region_a",
      link_dir = "data",
      blob_link_name = "blob_mount",
      workspace_link_name = "workspace_mount"
    )

    expect_false(fs::link_exists(fs::path("data", "blob_mount")))
    expect_false(fs::link_exists(fs::path("data", "workspace_mount")))
    expect_true(fs::link_exists(fs::path("data", "user_link")))
  })
})


test_that("tar_aml_destroy_local preserves cloud objects behind the symlink", {
  tmp <- withr::local_tempdir()

  withr::with_dir(tmp, {
    cloud_objects <- fs::path(tmp, "cloud_objects")
    fs::dir_create(cloud_objects)
    writeLines("precious", fs::path(cloud_objects, "obj1.rds"))

    local_store <- fs::path(tmp, "_targets")
    fs::dir_create(local_store)
    fs::link_create(cloud_objects, fs::path(local_store, "objects"))
    local_store_mock(local_store)

    tar_aml_destroy_local(project = "region_a", link_dir = "data")

    expect_false(fs::dir_exists(local_store))
    expect_true(fs::file_exists(fs::path(cloud_objects, "obj1.rds")))
  })
})


test_that("tar_aml_destroy_local keeps resume tokens and transfers", {
  tmp <- withr::local_tempdir()

  withr::with_dir(tmp, {
    local_store <- fs::path(tmp, "_targets")
    fs::dir_create(fs::path(
      local_store,
      c("azure_tokens", "azure_transfers", "user")
    ))
    writeLines("{}", fs::path(local_store, "azure_tokens", "t.json"))
    local_store_mock(local_store)

    tar_aml_destroy_local(project = "a", link_dir = "data")

    expect_true(fs::file_exists(fs::path(
      local_store,
      "azure_tokens",
      "t.json"
    )))
    expect_true(fs::dir_exists(fs::path(local_store, "azure_transfers")))
    expect_false(fs::dir_exists(fs::path(local_store, "user")))
  })
})


test_that("tar_aml_destroy_local refuses to drop unuploaded metadata", {
  tmp <- withr::local_tempdir()

  withr::with_dir(tmp, {
    local_store <- fs::path(tmp, "_targets")
    fs::dir_create(fs::path(local_store, "meta"))
    writeLines("local-only", fs::path(local_store, "meta", "meta"))
    local_store_mock(local_store)

    expect_error(
      tar_aml_destroy_local(project = "a", cloud_store_base = NULL),
      regexp = "never uploaded"
    )
    expect_true(fs::dir_exists(local_store))

    tar_aml_destroy_local(project = "a", cloud_store_base = NULL, force = TRUE)
    expect_false(fs::dir_exists(local_store))
  })
})


test_that("tar_aml_validate_store returns TRUE for an intact store", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  fs::dir_create(fs::path(local_store, "meta"))
  writeLines(
    c("name|type|data", "x|stem|abc"),
    fs::path(local_store, "meta", "meta")
  )
  local_store_mock(local_store)

  expect_true(tar_aml_validate_store(project = "region_a"))
})


test_that("tar_aml_validate_store repairs a broken link and re-downloads", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  fs::dir_create(fs::path(local_store, "azure_tokens"))
  fs::link_create(
    fs::path(tmp, "does_not_exist"),
    fs::path(local_store, "objects")
  )
  local_store_mock(local_store)

  downloaded <- FALSE
  local_mocked_bindings(
    tar_aml_meta_download = function(...) {
      downloaded <<- TRUE
      invisible(local_store)
    }
  )

  expect_false(
    tar_aml_validate_store(project = "a", cloud_store_base = "/cloud")
  )
  expect_true(downloaded)
  expect_false(fs::link_exists(fs::path(local_store, "objects")))
  expect_true(fs::dir_exists(fs::path(local_store, "azure_tokens")))
})


test_that("tar_aml_validate_store detects truncated metadata", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  fs::dir_create(fs::path(local_store, "meta"))
  fs::file_touch(fs::path(local_store, "meta", "meta"))
  local_store_mock(local_store)

  expect_false(tar_aml_validate_store(project = "a", cloud_store_base = NULL))
  expect_false(fs::dir_exists(local_store))
})


test_that("tar_aml_refresh remounts locally and re-downloads the store", {
  unmounted <- FALSE
  mounted <- FALSE

  withr::local_envvar(c(AZUREML_RUN_ID = ""))
  local_mocked_bindings(
    tar_aml_destroy_local = function(...) invisible(TRUE),
    aml_mount = function(...) {
      mounted <<- TRUE
      invisible(NULL)
    },
    tar_aml_meta_download = function(...) invisible("/local/_targets")
  )
  local_mocked_bindings(
    unmount_blob_storage = function(...) {
      unmounted <<- TRUE
      invisible(NULL)
    },
    .package = "amltools"
  )

  result <- tar_aml_refresh(
    cloud_store_base = "/mnt/blob/pipeline",
    project = "region_a",
    account_name = "acct",
    container_name = "cont"
  )

  expect_equal(result, "/local/_targets")
  expect_true(unmounted)
  expect_true(mounted)
})


test_that("tar_aml_refresh warns, then remounts, when unmount fails", {
  withr::local_envvar(c(AZUREML_RUN_ID = ""))
  local_mocked_bindings(
    tar_aml_destroy_local = function(...) invisible(TRUE),
    aml_mount = function(...) invisible(NULL),
    tar_aml_meta_download = function(...) invisible("/local/_targets")
  )
  local_mocked_bindings(
    unmount_blob_storage = function(...) stop("busy"),
    .package = "amltools"
  )

  expect_warning(
    tar_aml_refresh(
      cloud_store_base = "/mnt/blob/pipeline",
      project = "a",
      account_name = "acct",
      container_name = "cont"
    ),
    regexp = "Unmounting"
  )
})


test_that("tar_aml_refresh skips unmounting inside an Azure ML job", {
  unmounted <- FALSE

  withr::local_envvar(c(AZUREML_RUN_ID = "run-123"))
  local_mocked_bindings(
    tar_aml_destroy_local = function(...) invisible(TRUE),
    aml_mount = function(...) invisible(NULL),
    tar_aml_meta_download = function(...) invisible("/local/_targets")
  )
  local_mocked_bindings(
    unmount_blob_storage = function(...) {
      unmounted <<- TRUE
    },
    .package = "amltools"
  )

  tar_aml_refresh(cloud_store_base = "/mnt/blob/pipeline", project = "a")

  expect_false(unmounted)
})


test_that("project defaults to main when TAR_PROJECT is unset", {
  withr::local_envvar(c(TAR_PROJECT = NA))
  seen <- NULL
  local_mocked_bindings(
    tar_config_get = function(name, project) {
      seen <<- project
      "_targets_missing"
    },
    .package = "targets"
  )
  withr::with_dir(withr::local_tempdir(), {
    tar_aml_destroy_local(cloud_store_base = NULL, link_dir = "data")
  })
  expect_equal(seen, "main")
})


test_that("deprecated aml_store_* wrappers forward to the new functions", {
  withr::local_options(lifecycle_verbosity = "quiet")
  called <- NULL
  local_mocked_bindings(
    tar_aml_meta_upload = function(...) called <<- list(...)
  )
  aml_store_push("/cloud", project = "a")
  expect_equal(called, list("/cloud", project = "a"))
})


test_that("tar_aml_meta_download links azure_transfers to the cloud store", {
  tmp <- withr::local_tempdir()
  local_store <- fs::path(tmp, "_targets")
  cloud_base <- fs::path(tmp, "cloud")
  fs::dir_create(fs::path(local_store, "azure_transfers"))
  writeLines("old", fs::path(local_store, "azure_transfers", "k-result.qs2"))
  local_store_mock(local_store)

  tar_aml_meta_download(cloud_store_base = cloud_base, project = "a")

  local_transfers <- fs::path(local_store, "azure_transfers")
  cloud_transfers <- fs::path(cloud_base, "a", "azure_transfers")
  expect_true(fs::link_exists(local_transfers))
  expect_equal(
    fs::path_abs(fs::link_path(local_transfers)),
    fs::path_abs(cloud_transfers)
  )
  expect_true(fs::file_exists(fs::path(cloud_transfers, "k-result.qs2")))
})
