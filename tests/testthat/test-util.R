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


test_that("xlsx_files skips Excel lock files", {
  d <- tempfile("xlsx-files-")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  file.create(file.path(d, c("STIDst1.xlsx", "~$STIDst1.xlsx", "memo.txt")))

  expect_identical(xlsx_files(d), "STIDst1.xlsx")
  expect_identical(xlsx_files(d, full.names = TRUE), file.path(d, "STIDst1.xlsx"))
})


test_that("the seed record has a report file name", {
  expect_identical(get_report(2, "seed"), "1次_乱数シード.txt")
})
