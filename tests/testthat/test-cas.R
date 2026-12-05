test_that("cas_config errors on missing environment variables", {
  withr::local_envvar(
    TARGETS_ENDPOINT = "",
    TARGETS_CONTAINER = "c",
    TARGETS_AUTH_TOKEN = "t"
  )
  expect_error(cas_config(), "TARGETS_ENDPOINT")
})

test_that("cas_url strips trailing slashes from the endpoint", {
  withr::local_envvar(
    TARGETS_ENDPOINT = "https://acct.blob.core.windows.net/",
    TARGETS_CONTAINER = "cont",
    TARGETS_AUTH_TOKEN = "t"
  )
  expect_equal(
    cas_url("abc"),
    stringr::str_c(
      "https://acct.blob.core.windows.net/cont/",
      targets::tar_path_store(),
      "/abc"
    )
  )
})

test_that("cas_upload rejects directories", {
  expect_error(cas_upload("k", withr::local_tempdir()), "directory")
})

test_that("tar_repository_azure returns a repository definition", {
  expect_type(tar_repository_azure(), "character")
})
