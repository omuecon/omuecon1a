test_that("prep() without demo extracts the small sample as before", {
  parent <- tempfile("prep-")
  dir.create(parent)
  to <- suppressMessages(prep("sample", parent = parent))
  expect_length(xlsx_files(file.path(to, "Students")), 6)
  expect_equal(yaml::read_yaml(file.path(to, "project.yml"))[["student-files"]], "legacy")
})


test_that("prep(demo = TRUE) lays out a larger practice project", {
  parent <- tempfile("prep-")
  dir.create(parent)
  to <- suppressMessages(prep("demo", parent = parent, demo = TRUE))

  expect_length(xlsx_files(file.path(to, "Students")), 0)
  for (r in c("1回目", "再提出")) {
    d <- file.path(to, "Moodle", r)
    expect_length(list.files(d, pattern = "\\.csv$"), 1)
    expect_gt(length(xlsx_files(file.path(d, "提出ファイル"))), 0)
  }
  faculty <- readxl::read_xlsx(file.path(to, "Admin", "faculty.xlsx"))
  students <- readxl::read_xlsx(file.path(to, "Admin", "students.xlsx"))
  expect_equal(nrow(faculty), 39L)
  expect_gte(nrow(students), 250L)
  expect_equal(yaml::read_yaml(file.path(to, "project.yml"))[["student-files"]], "worksheet")
})


test_that("the demo runs cleanly from the Moodle import to the two-stage matching", {
  parent <- tempfile("prep-")
  dir.create(parent)
  to <- suppressMessages(prep("demo", parent = parent, demo = TRUE))
  m <- file.path(to, "Moodle")
  rv <- list(
    `students-dir` = file.path(to, "Students"),
    `worksheet-1` = list.files(file.path(m, "1回目"), pattern = "\\.csv$", full.names = TRUE),
    `submissions-1` = file.path(m, "1回目", "提出ファイル"),
    `worksheet-2` = list.files(file.path(m, "再提出"), pattern = "\\.csv$", full.names = TRUE),
    `submissions-2` = file.path(m, "再提出", "提出ファイル")
  )
  out <- run_worksheet_import(rv)
  expect_null(out$problem)
  expect_gt(out$result$replaced, 0L)

  students <- readxl::read_xlsx(file.path(to, "Admin", "students.xlsx"),
                                col_types = the$col_types$admin_st)
  faculty <- readxl::read_xlsx(file.path(to, "Admin", "faculty.xlsx"),
                               col_types = the$col_types$admin_fc)
  expect_length(xlsx_files(file.path(to, "Students")), nrow(students))
  expect_null(student_ranks_problem(file.path(to, "Students")))

  util <- suppressMessages(matching_utils(
    students, faculty, file.path(to, "Students"), file.path(to, "Faculty"),
    nc = 8, seed = 12345
  ))
  expect_null(utility_na_problem(util))
  slots <- rep(10L, nrow(faculty))
  expect_null(slots_problem(slots, n_students = ncol(util$Student)))
  res <- matching_compute(util, slots)
  expect_null(matching_problem(util, res$match_table, slots))
  count <- table(factor(res$match_table$Seminar, levels = faculty$ID))
  expect_true(any(count == 10))
  expect_true(any(res$stage == 2L))
})


test_that("prep() writes a .Rprofile that loads the package", {
  # R CMD build は .Rprofile を必ず捨てるので、雛形には別の名前で置く
  expect_false(file.exists(file.path(pkg_file("project"), ".Rprofile")))

  parent <- tempfile("prep-")
  dir.create(parent)
  to <- suppressMessages(prep("sample", parent = parent))
  expect_match(readLines(file.path(to, ".Rprofile")), "library\\(\"omuecon1a\"\\)")
})
