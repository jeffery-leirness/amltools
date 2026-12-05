test_that("link_stable_paths links directories and replaces existing links", {
  src <- withr::local_tempdir()
  link_dir <- fs::path(withr::local_tempdir(), "links")

  out <- link_stable_paths(list(data = src), link_dir = link_dir)
  expect_equal(unname(out$data), fs::path(link_dir, "data"))
  expect_true(fs::link_exists(out$data))

  out2 <- link_stable_paths(c(data = src), link_dir = link_dir)
  expect_equal(fs::link_path(out2$data), fs::path(src))
})

test_that("link_stable_paths warns and passes through non-directories", {
  link_dir <- withr::local_tempdir()
  expect_warning(
    out <- link_stable_paths(list(x = "does/not/exist"), link_dir = link_dir),
    "not an existing directory"
  )
  expect_equal(out$x, "does/not/exist")
})

test_that("link_stable_paths requires names", {
  expect_error(link_stable_paths(list("a")), "named")
  expect_error(link_stable_paths(1), "named list")
})
