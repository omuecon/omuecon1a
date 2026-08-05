test_that("path_exists returns the path when it exists", {
  f <- tempfile(fileext = ".rds")
  file.create(f)
  on.exit(unlink(f), add = TRUE)

  expect_identical(path_exists(f), f)
})


test_that("path_exists warns for a missing path by default", {
  missing <- file.path(tempdir(), "no-such-file.rds")

  expect_warning(path_exists(missing), "does not exist")
})


test_that("path_exists stays quiet when warn = FALSE", {
  missing <- file.path(tempdir(), "no-such-file.rds")

  expect_no_warning(res <- path_exists(missing, warn = FALSE))
  expect_null(res)
})
