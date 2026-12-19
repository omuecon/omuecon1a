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
  count <- table(factor(result$match_table$Seminar, levels = colnames(util$Faculty)))
  expect_equal(as.vector(count), slots)

  # 全ゼミ満席なので空きゼミ一覧は空
  df <- match_table(util, result, students_xlsx, faculty_xlsx, slots)
  expect_equal(nrow(df$notfull), 0L)
})


test_that("score_table lists each placement with rank and faculty score", {
  # 学生側: ゼミ x 学生。100 - 順位（空欄は 0 付近）
  st <- c(99.004, 0.003,   # s1: A に 1 位, B は空欄
          0.002, 98.996,   # s2: A は空欄, B に 1 位
          97.99, 99.01)    # s3: A に 2 位, B に 1 位
  # 教員側: 学生 x ゼミ
  fc <- c(80.004, -0.004, 90.001,   # A から見た s1, s2（評価が空欄）, s3
          10, 20, 83.2)             # B から見た s1, s2, s3（GPA 加算で小数）
  util <- mk_util(st, fc, c("A", "B"), c("s1", "s2", "s3"))
  mt <- tibble::tibble(Student = c("s1", "s2", "s3"), Seminar = c("A", "A", "B"))
  cols <- the$cols
  faculty <- tibble::tibble(!!cols$admin$fcid := c("B", "A"))

  # s2 は A に順位を書いておらず、2 段階目で A に入った
  result <- list(match_table = mt, stage = c(s1 = 1L, s2 = 2L, s3 = 1L))
  out <- score_table(util, result, faculty)

  sc <- cols$score
  expect_identical(names(out), c(sc$fcid, sc$stid, sc$rank, sc$point))
  expect_identical(out[[sc$fcid]], c("B", "A", "A"))
  expect_identical(out[[sc$stid]], c("s3", "s1", "s2"))
  expect_identical(out[[sc$rank]], c(1L, 1L, NA))
  expect_equal(out[[sc$point]], c(83.2, 80, 0))
  # 空欄の評価は小さな負の乱数で -0 に丸まりうる。CSV に "-0" と出さない
  expect_identical(1 / out[[sc$point]][3], Inf)
})
