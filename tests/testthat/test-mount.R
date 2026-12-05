test_that("blob_mount returns FALSE when blobfuse2 fails", {
  mount_point <- fs::path(withr::local_tempdir(), "mnt")
  local_mocked_bindings(
    run = function(command, ...) {
      list(status = if (command == "mountpoint") 1L else 3L, stderr = "boom")
    },
    .package = "processx"
  )
  expect_warning(
    res <- blob_mount("acct", "cont", mount_point = mount_point),
    "exit code 3"
  )
  expect_false(res)
})

test_that("blob_mount returns TRUE when already mounted", {
  local_mocked_bindings(
    run = function(...) list(status = 0L),
    .package = "processx"
  )
  expect_message(res <- blob_mount("acct", "cont", mount_point = "/x"))
  expect_true(res)
})

test_that("get_storage_key trims CLI output", {
  local_mocked_bindings(
    run = function(...) list(stdout = "secret\n"),
    .package = "processx"
  )
  expect_equal(get_storage_key("rg", "acct"), "secret")
})
