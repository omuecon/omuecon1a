# 結果の検査 matching_problem() -----------------------------------------------

test_that("matching_problem passes the results of matching_compute", {
  for (seed in 1:20) {
    set.seed(seed)
    util <- random_util(5, 15)
    slots <- rep(4L, 5)
    res <- matching_compute(util, slots)
    expect_null(matching_problem(util, res$match_table, slots))
  }
})


test_that("matching_problem names a student left without a seminar", {
  set.seed(1)
  util <- random_util(5, 15)
  slots <- rep(4L, 5)
  tab <- matching_compute(util, slots)$match_table
  tab$Seminar[tab$Student == "t3"] <- NA
  expect_match(matching_problem(util, tab, slots), "t3")
})


test_that("matching_problem names a seminar over capacity", {
  set.seed(1)
  util <- random_util(5, 15)
  slots <- rep(4L, 5)
  tab <- matching_compute(util, slots)$match_table
  tab$Seminar <- "S2"
  expect_match(matching_problem(util, tab, slots), "S2")
})


test_that("matching_problem names a student who should have got a ranked seminar", {
  # A(定員1) は x と y の両方が第 1 希望。教員は y を高く評価するのに x が入っている
  util <- mk_util(
    st = c(99, 0,   99, 0),
    fc = c(10, 50,   90, 50),
    seminars = c("A", "B"), students = c("x", "y")
  )
  tab <- tibble::tibble(Student = c("x", "y"), Seminar = c("A", "B"))
  msg <- matching_problem(util, tab, slots = c(1L, 2L))
  expect_match(msg, "y")
  expect_match(msg, "A")

  tab$Seminar <- c("B", "A")
  expect_null(matching_problem(util, tab, slots = c(1L, 2L)))
})


test_that("matching_problem names a random match in a full seminar", {
  # A(定員1) は誰も順位を書いていないのに x が入って満席
  util <- mk_util(
    st = c(0.001, 99,   0.002, 99),
    fc = c(50, 50,   50, 50),
    seminars = c("A", "B"), students = c("x", "y")
  )
  tab <- tibble::tibble(Student = c("x", "y"), Seminar = c("A", "B"))
  msg <- matching_problem(util, tab, slots = c(1L, 2L))
  expect_match(msg, "x")
  expect_match(msg, "A")
})


# 別の実装との比較 -------------------------------------------------------------

test_that("matchingR agrees with a plain DA on random preferences", {
  for (seed in 1:30) {
    set.seed(seed)
    util <- random_util(6, 20, max_ranked = 6)
    slots <- sample(2:5, 6, replace = TRUE)
    while (sum(slots) < 20) slots <- slots + 1L
    got <- matchingR::galeShapley.collegeAdmissions(
      studentUtils = util$Student, collegeUtils = util$Faculty,
      slots = slots, studentOptimal = TRUE
    )
    expect_equal(as.vector(got$matched.students),
                 ref_da(util$Student, util$Faculty, slots))
  }
})


test_that("matching_compute agrees with the two stages built on a plain DA", {
  for (seed in 1:30) {
    set.seed(seed)
    util <- random_util(6, 20)
    slots <- rep(5L, 6)
    res <- matching_compute(util, slots)
    expect_equal(res$match_table$Seminar, ref_two_stage(util, slots))
  }
})


# 入力の突き合わせ -------------------------------------------------------------

test_that("utilities of the demo agree with what students and teachers wrote", {
  to <- demo_project()
  students <- readxl::read_xlsx(file.path(to, "Admin", "students.xlsx"),
                                col_types = the$col_types$admin_st)
  faculty <- readxl::read_xlsx(file.path(to, "Admin", "faculty.xlsx"),
                               col_types = the$col_types$admin_fc)
  util <- suppressMessages(matching_utils(
    students, faculty, file.path(to, "Students"), file.path(to, "Faculty"),
    nc = 8, seed = 1
  ))

  # 学生: 順位 r を書いたゼミは 100 - r、書いていないゼミは 0。
  # ゼミ一覧にない教員名の行（デモでは不開講になったゼミ）は使わない
  files <- list.files(file.path(to, "Students"), pattern = "\\.xlsx$", full.names = TRUE)
  expect_setequal(colnames(util$Student), substr(basename(files), 1, 8))
  for (f in files) {
    id <- substr(basename(f), 1, 8)
    x <- readxl::read_xlsx(f, sheet = 1)
    rank <- suppressWarnings(as.numeric(x[["希望順位"]]))
    expected <- stats::setNames(rep(0, nrow(faculty)), faculty$ID)
    sem <- faculty$ID[match(x[["教員名"]], faculty[["教員名"]])]
    use <- !is.na(rank) & !is.na(sem)
    expected[sem[use]] <- 100 - rank[use]
    expect_equal(round(util$Student[, id]), expected, label = id)
  }

  # 教員: 評価（空欄は 0）に、GPA を使う設定なら GPA を足す
  gpa <- stats::setNames(students$GPA, students$ID)
  for (f in list.files(file.path(to, "Faculty"), pattern = "\\.xlsx$", full.names = TRUE)) {
    prof <- tools::file_path_sans_ext(basename(f))
    use_gpa <- isTRUE(as.logical(
      readxl::read_xlsx(f, sheet = "設定", range = "B2:C3")[["チェック"]][1]
    ))
    x <- readxl::read_xlsx(f, sheet = "評価")
    point <- ifelse(is.na(x[["評価"]]), 0, x[["評価"]])
    if (use_gpa) point <- point + gpa[x$ID]
    got <- util$Faculty[x$ID, prof]
    expect_true(all(abs(got - point) <= 0.005), label = prof)
  }
})
