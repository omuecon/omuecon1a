test_that("read student excel properly", {
  faculty <- readxl::read_xlsx(test_path("samples", "good", "Admin", "faculty.xlsx"), 1)

  file <- test_path("samples", "good", "Students", "STIDst1.xlsx")
  expectation <- c("PROFidA" = 98, "PROFidB" = 99, "PROFidC" = 0)
  expect_equal(read_student_excel(file, faculty), expectation, tolerance = 0.01)


  file <- test_path("samples", "good", "Students", "STIDst2.xlsx")
  expectation <- c("PROFidA" = 99, "PROFidB" = 98, "PROFidC" = 97)
  expect_equal(read_student_excel(file, faculty), expectation, tolerance = 0.01)

  file <- test_path("samples", "good", "Students", "STIDst6.xlsx")
  expectation <- c("PROFidA" = 97, "PROFidB" = 98, "PROFidC" = 99)
  expect_equal(read_student_excel(file, faculty), expectation, tolerance = 0.01)
})


test_that("read professor excel properly", {
  students <- readxl::read_xlsx(test_path("samples", "good", "Admin", "students.xlsx"), 1)

  file <- test_path("samples", "good", "Faculty", "PROFidA.xlsx")
  gpa <- c(
    STIDst1 = 3, STIDst2 = 3, STIDst3 = 2,
    STIDst4 = 2, STIDst5 = 1, STIDst6 = 1
  )
  evaluation <- c(
    STIDst1 = 70, STIDst2 = 60, STIDst3 = 50,
    STIDst4 = 40, STIDst5 = 30, STIDst6 = 20
  )
  suppressMessages(
    ret <- read_professor_excel(file, students)
  )
  expect_equal(ret, evaluation + gpa, tolerance = 0.005)
})


test_that("blank evaluation counts as 0 (then GPA is added)", {
  students <- readxl::read_xlsx(test_path("samples", "good", "Admin", "students.xlsx"), 1)

  # STIDst6 の評価欄が空欄。GPA加算あり、STIDst6 の GPA は 1
  file <- test_path("samples", "blank-eval", "PROFidA.xlsx")
  suppressMessages(
    ret <- read_professor_excel(file, students)
  )
  expect_false(anyNA(ret))
  expect_equal(ret[["STIDst6"]], 0 + 1, tolerance = 0.005)
})


test_that("utility_na_problem names seminar and student with missing scores", {
  util <- list(
    Student = matrix(c(99, 98, 98, 99), 2, 2,
                     dimnames = list(c("PROFidA", "PROFidB"), c("STIDst1", "STIDst2"))),
    Faculty = matrix(c(70, NA, 60, 50), 2, 2,
                     dimnames = list(c("STIDst1", "STIDst2"), c("PROFidA", "PROFidB")))
  )
  msg <- utility_na_problem(util)
  expect_match(msg, "PROFidA")
  expect_match(msg, "STIDst2")
  expect_no_match(msg, "PROFidB")

  util$Faculty[2, 1] <- 55
  expect_null(utility_na_problem(util))
})


# 効用行列を組み立てる: st はゼミ x 学生、fc は学生 x ゼミ
mk_util <- function(st, fc, seminars, students) {
  list(
    Student = matrix(st, length(seminars), dimnames = list(seminars, students)),
    Faculty = matrix(fc, length(students), dimnames = list(students, seminars))
  )
}


test_that("an unranked applicant does not displace a ranked student", {
  # ゼミ A(定員1) B(定員1) C(定員3)。x は A のみ、y と z は B のみ順位付け。
  # B は z を y より高く評価 → y は B に断られる。
  # y の乱数順は A > C、A の教員は y を x より高く評価。1 回の DA なら y が x を押し出す。
  util <- mk_util(
    st = c(99, 0, -0.005,   0.009, 99, -0.009,   0, 99, 0),
    fc = c(10, 90, 50,   50, 40, 90,   50, 50, 50),
    seminars = c("A", "B", "C"), students = c("x", "y", "z")
  )
  res <- matching_compute(util, slots = c(1L, 1L, 3L))
  expect_equal(res$match_table$Student, c("x", "y", "z"))
  expect_equal(res$match_table$Seminar, c("A", "C", "B"))
  expect_equal(unname(res$stage[c("x", "y", "z")]), c(1L, 2L, 1L))
})


test_that("no full seminar holds a stage-2 student", {
  seminars <- paste0("S", 1:5)
  students <- paste0("t", 1:15)
  slots <- rep(4L, 5)

  for (seed in 1:20) {
    set.seed(seed)
    st <- matrix(runif(75, -0.01, 0.01), 5, dimnames = list(seminars, students))
    for (j in seq_along(students)) {
      k <- sample(0:3, 1)
      if (k > 0) {
        picked <- sample(5, k)
        st[picked, j] <- st[picked, j] + (100 - seq_len(k))
      }
    }
    fc <- matrix(runif(75, 0, 100), 15, dimnames = list(students, seminars))
    util <- list(Student = st, Faculty = fc)

    res <- matching_compute(util, slots)
    tab <- res$match_table
    expect_false(anyNA(tab$Seminar))

    count <- table(factor(tab$Seminar, levels = seminars))
    expect_true(all(count <= slots))
    stage2_sem <- unique(tab$Seminar[res$stage[tab$Student] == 2L])
    full_sem <- seminars[count == slots]
    expect_length(intersect(stage2_sem, full_sem), 0)

    # 1 段階目は順位を書いたゼミ、2 段階目は書いていないゼミ
    ranked <- round(st) > 0
    placed_ranked <- ranked[cbind(tab$Seminar, tab$Student)]
    expect_equal(placed_ranked, res$stage[tab$Student] == 1L, ignore_attr = TRUE)

    expect_identical(matching_compute(util, slots), res)
  }
})


test_that("students who ranked nothing are all placed in stage 2", {
  util <- mk_util(
    st = c(0.004, -0.002,   -0.003, 0.001),
    fc = c(50, 60,   70, 40),
    seminars = c("A", "B"), students = c("x", "y")
  )
  res <- matching_compute(util, slots = c(3L, 3L))
  expect_equal(res$stage, c(x = 2L, y = 2L))
  expect_false(anyNA(res$match_table$Seminar))
})


test_that("stage 2 is skipped when everyone is placed in stage 1", {
  util <- mk_util(
    st = c(99, 0,   0, 99),
    fc = c(50, 60,   70, 40),
    seminars = c("A", "B"), students = c("x", "y")
  )
  res <- matching_compute(util, slots = c(2L, 2L))
  expect_null(res$stage2)
  expect_equal(res$stage, c(x = 1L, y = 1L))
  expect_equal(res$match_table$Seminar, c("A", "B"))
})


test_that("stage 2 works with one student and one open seminar", {
  # A(定員1) B(定員2)。2 人とも A のみ順位付け、A は y を高く評価 → x があぶれ、
  # 上限 > 0 は B だけ（2 - 0 - 1 = 1）
  util <- mk_util(
    st = c(99, 0.001,   99, -0.001),
    fc = c(10, 90,   50, 50),
    seminars = c("A", "B"), students = c("x", "y")
  )
  res <- matching_compute(util, slots = c(1L, 2L))
  expect_equal(res$match_table$Seminar, c("B", "A"))
  expect_equal(unname(res$stage[c("x", "y")]), c(2L, 1L))
})


test_that("matching_compute stops when stage-2 seats are short", {
  # A(定員2) B(定員2)、4 人とも A のみ順位付け → 2 人あぶれ、B の上限は 1
  util <- mk_util(
    st = c(99, 0.001,   99, -0.001,   99, 0.002,   99, -0.002),
    fc = c(90, 80, 70, 60,   50, 50, 50, 50),
    seminars = c("A", "B"), students = c("w", "x", "y", "z")
  )
  expect_error(matching_compute(util, slots = c(2L, 2L)), "空き")
})


test_that("read_student_excel reads a text-typed rank column as numbers", {
  # 「2」が文字として入ったセルがあり、readxl が列全体を文字型で返すファイル
  faculty <- readxl::read_xlsx(test_path("samples", "good", "Admin", "faculty.xlsx"), 1)
  file <- test_path("samples", "text-rank", "STIDst1.xlsx")

  expect_null(student_ranks_problem(dirname(file)))
  expectation <- c("PROFidA" = 98, "PROFidB" = 99, "PROFidC" = 0)
  expect_equal(read_student_excel(file, faculty), expectation, tolerance = 0.01)
})
