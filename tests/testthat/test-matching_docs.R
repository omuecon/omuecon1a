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
    match_table(util, result, students_xlsx, faculty_xlsx,
                slots = rep(10L, nrow(faculty_xlsx))),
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


test_that("notfull_table joins on ID only and keeps over-capacity rows", {
  cols <- the$cols

  faculty <- tibble::tibble(
    !!cols$admin$fcid := c("A", "B", "C"),
    !!cols$admin$fcname := c("教員A", "教員B", "教員C")
  )
  slots <- c(1, 3, 2)

  # 教員名列を持たない main でも動く (突合は ID のみ)。
  # A は 2 人配属で定員超過、B は 1 人 (うち 1 人は進級判定除外)、C は配属なし。
  main <- tibble::tibble(
    !!cols$match$student := c("s1", "s2", "*s3"),
    !!cols$match$seminar := c("A", "A", "B")
  )

  nf <- notfull_table(main, faculty, slots)
  expect_equal(nf[[cols$notfull$seminar]], c("教員A", "教員B", "教員C"))
  expect_equal(nf[[cols$notfull$openslots]], c(-1, 2, 2))

  nf2 <- notfull_table(main, faculty, slots, exclude_starred = TRUE)
  expect_equal(nf2[[cols$notfull$openslots]], c(-1, 3, 2))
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

  result <- matching_compute(util, slots = slots)
  expect_equal(matched_count(result$matched.colleges), slots)

  # 全ゼミ満席なので空きゼミ一覧は空
  df <- match_table(util, result, students_xlsx, faculty_xlsx, slots)
  expect_equal(nrow(df$notfull), 0L)
})
