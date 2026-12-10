test_that("save_config rewrites only the values and keeps comments and order", {
  path <- tempfile(fileext = ".yml")
  writeLines(c(
    "# Page 0",
    "\"root-dir\": /old/matching26",
    "",
    "# Page Option",
    "slots: 10",
    "\"random-seed\": 12345"
  ), path)

  save_config(path, list(`root-dir` = "L:/ゼミマッチング/matching26",
                         slots = 12L, `random-seed` = 777L))

  expect_identical(readLines(path, encoding = "UTF-8"), c(
    "# Page 0",
    "\"root-dir\": L:/ゼミマッチング/matching26",
    "",
    "# Page Option",
    "slots: 12",
    "\"random-seed\": 777"
  ))
  cfg <- yaml::read_yaml(path)
  expect_identical(cfg[["root-dir"]], "L:/ゼミマッチング/matching26")
  expect_identical(cfg$slots, 12L)
})

test_that("save_config appends keys that are missing and skips empty values", {
  path <- tempfile(fileext = ".yml")
  writeLines("slots: 10", path)

  save_config(path, list(slots = NULL, `student-files` = "worksheet",
                         `gakuen-xlsx` = "", digits = NA))

  expect_identical(readLines(path), c("slots: 10", "\"student-files\": worksheet"))
})

test_that("save_config quotes values that YAML would misread", {
  path <- tempfile(fileext = ".yml")
  writeLines("\"admin-dir\": x", path)

  save_config(path, list(`admin-dir` = "C:/a: b #c"))

  expect_identical(yaml::read_yaml(path)[["admin-dir"]], "C:/a: b #c")
})

test_that("save_config creates the file when there is none", {
  path <- file.path(tempfile(), "project.yml")

  save_config(path, list(slots = 10L))

  expect_identical(yaml::read_yaml(path)$slots, 10L)
})

test_that("config_values maps screen values to project.yml keys", {
  rv <- list(`root-dir` = "/p", `step2-rds` = "/p/_Result/step2.rds",
             slots = 10L, `random-seed` = 1L, `worksheet-1` = "/dl/ws.csv")
  input <- list(`step1-student-format` = "worksheet", `step4-mikomi` = TRUE)

  v <- config_values(rv, input)

  expect_identical(v[["root-dir"]], "/p")
  expect_identical(v[["step2.rds"]], "/p/_Result/step2.rds")
  expect_identical(v[["student-files"]], "worksheet")
  expect_identical(v$slots, 10L)
  expect_false(any(c("worksheet-1", "step4-mikomi", "mikomi") %in% names(v)))
})
