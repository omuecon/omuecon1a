test_that("matching_table works", {

  root_dir <- test_path("intermediates", "case_1")

  students_xlsx <- readxl::read_xlsx(file.path(root_dir, "students.xlsx"),
                                     col_types = the$col_types$admin_st)
  faculty_xlsx <- readxl::read_xlsx(file.path(root_dir, "faculty.xlsx"),
                                    col_types = the$col_types$admin_fc)
  matching_result <- readRDS(file.path(root_dir, "step2.rds"))

  util <- matching_result$util
  result <- matching_result$result

  expected <- readRDS(file.path(root_dir, "expected.rds"))

  expect_equal(
    match_table(util, result, students_xlsx, faculty_xlsx),
    expected
  )

})


test_that("matched_count handles both matrix and list forms", {
  # 定員スカラー時: ゼミ x 枠 の行列
  m <- matrix(c(1, NA, 2, 3), nrow = 2)
  expect_equal(matched_count(m), c(2, 1))

  # 定員ベクトル時: ゼミごとのリスト
  expect_equal(matched_count(list(c(1, NA), 3, integer(0))), c(1L, 1L, 0L))
})


test_that("per-seminar slots flow through matching_compute and match_table", {
  root_dir <- test_path("intermediates", "case_1")

  students_xlsx <- readxl::read_xlsx(file.path(root_dir, "students.xlsx"),
                                     col_types = the$col_types$admin_st)
  faculty_xlsx <- readxl::read_xlsx(file.path(root_dir, "faculty.xlsx"),
                                    col_types = the$col_types$admin_fc)
  util <- readRDS(file.path(root_dir, "step2.rds"))$util

  # 学生 6 人に対して総定員 6 (1 + 2 + 3)
  slots <- c(1, 2, 3)
  faculty_xlsx[[the$cols$admin$slots]] <- slots

  result <- matching_compute(util, slots = slots)
  expect_equal(matched_count(result$matched.colleges), slots)

  # 全ゼミ満席なので空きゼミ一覧は空
  df <- match_table(util, result, students_xlsx, faculty_xlsx)
  expect_equal(nrow(df$notfull), 0L)
})
