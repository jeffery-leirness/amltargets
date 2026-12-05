test_that("tar_aml_setup mounts, records settings, and downloads metadata", {
  withr::local_options(list(
    amltargets.cloud_store_base = NULL,
    amltargets.account_name = NULL,
    amltargets.container_name = NULL,
    amltargets.link_dir = NULL,
    amltargets.blob_link_name = NULL,
    amltargets.workspace_link_name = NULL
  ))
  local_mocked_bindings(
    aml_mount = function(...) {
      list(
        is_azure = FALSE,
        link_path = list(blob_storage = "/mnt/blob")
      )
    },
    tar_aml_meta_download = function(cloud_store_base, project) {
      invisible(cloud_store_base)
    }
  )

  result <- tar_aml_setup(
    account_name = "acct",
    container_name = "cont",
    cloud_store_path = "pipeline/_targets",
    project = "region_a"
  )

  expected <- as.character(fs::path("/mnt/blob", "pipeline/_targets"))
  expect_false(result$is_azure)
  expect_equal(as.character(result$cloud_store_base), expected)
  expect_equal(as.character(getOption("amltargets.cloud_store_base")), expected)
  expect_equal(getOption("amltargets.account_name"), "acct")
})
