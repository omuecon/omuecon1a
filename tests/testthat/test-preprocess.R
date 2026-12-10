test_that("verification pass: well-formatted student excel", {
  file <- test_path("samples", "bad", "Admin", "faculty.xlsx")
  faculty <- readxl::read_xlsx(file, 1)


  f <- test_path("samples", "bad", "Students", "STIDok4.xlsx")
  suppressMessages(
    expect_message(ret <- verify_student_excel(f, faculty), regexp = ".*ok.*"),
  )

  expect_true(ret)

  f <- test_path("samples", "bad", "Students", "STIDok5.xlsx")
  suppressMessages(
    expect_message(ret <- verify_student_excel(f, faculty), regexp = ".*ok.*")
  )
  expect_true(ret)
})


test_that("verification fails: ill-formatted student excel", {
  faculty <- readxl::read_xlsx(test_path("samples", "bad", "Admin", "faculty.xlsx"), 1)


  f <- test_path("samples", "bad", "Students", "STIDerr1.xlsx")
  suppressMessages(
    expect_warning(ret <- verify_student_excel(f, faculty), regexp = ".*必須列.*")
  )
  expect_false(ret)

  f <- test_path("samples", "bad", "Students", "STIDerr2.xlsx")
  suppressMessages(
    expect_warning(ret <- verify_student_excel(f, faculty), regexp = ".*必須列.*")
  )
  expect_false(ret)

  f <- test_path("samples", "bad", "Students", "STIDerr3.xlsx")
  suppressMessages(
    expect_warning(ret <- verify_student_excel(f, faculty), regexp = ".*脱落.*")
  )
  expect_false(ret)
})


test_that("verification fails: ill-formatted faculty excel", {
  students <- readxl::read_xlsx(test_path("samples", "bad", "Admin", "students.xlsx"), 1)

  f <- test_path("samples", "bad", "Faculty", "PROFerr1.xlsx")
  suppressMessages(
    expect_warning(ret <- verify_professor_excel(f, students), regexp = ".*必須列.*")
  )
  expect_false(ret)

  f <- test_path("samples", "bad", "Faculty", "PROFerr2.xlsx")
  suppressMessages(
    expect_warning(ret <- verify_professor_excel(f, students), regexp = ".*必須列.*")
  )
  expect_false(ret)

  f <- test_path("samples", "bad", "Faculty", "PROFerr3.xlsx")
  suppressMessages(
    expect_warning(ret <- verify_professor_excel(f, students), regexp = ".*脱落.*")
  )
  expect_false(ret)
})


test_that("verification pass: well-formatted faculty excel", {
  students <- readxl::read_xlsx(test_path("samples", "bad", "Admin", "students.xlsx"), 1)

  f <- test_path("samples", "bad", "Faculty", "PROFok1.xlsx")
  suppressMessages(
    expect_message(ret <- verify_professor_excel(f, students), regexp = ".*ok.*")
  )
  expect_true(ret)

  f <- test_path("samples", "bad", "Faculty", "PROFidA.xlsx")
  suppressMessages(
    expect_message(ret <- verify_professor_excel(f, students), regexp = ".*ok.*")
  )
  expect_true(ret)
})


test_that("slots_problem validates the uniform capacity", {
  # 正常なら NULL（ゼミ 3 つ、各 10 名）
  expect_null(slots_problem(rep(10L, 3)))

  # Step0 の定員が空欄・0・非整数ならエラー
  expect_match(slots_problem(rep(NA_integer_, 3)), "定員")
  expect_match(slots_problem(rep(0, 3)), "定員")
  expect_match(slots_problem(rep(2.5, 3)), "定員")

  # 参加学生数を渡すと総定員 >= 学生数もチェックされる
  expect_null(slots_problem(rep(2L, 3), n_students = 6))
  expect_match(slots_problem(rep(2L, 3), n_students = 7), "総定員")
})


test_that("overcap_problem reports seminars over capacity", {
  cols <- the$cols
  notfull <- tibble::tibble(
    !!cols$notfull$seminar := c("教員A", "教員B"),
    !!cols$notfull$openslots := c(-2, 1)
  )
  expect_match(overcap_problem(notfull), "教員A")
  expect_no_match(overcap_problem(notfull), "教員B")

  notfull[[cols$notfull$openslots]] <- c(0, 1)
  expect_null(overcap_problem(notfull))
})


test_that("seed_problem rejects a blank seed", {
  expect_null(seed_problem(12345L))
  expect_match(seed_problem(NA_integer_), "乱数シード")
  expect_match(seed_problem(NULL), "乱数シード")
})


test_that("template_problem accepts existing files and bundled names only", {
  f <- tempfile(fileext = ".Rmd")
  file.create(f)
  on.exit(unlink(f), add = TRUE)

  expect_null(template_problem(f))
  expect_null(template_problem("step2_template.Rmd"))  # パッケージ同梱
  expect_match(template_problem(file.path(tempdir(), "nope.Rmd")), "nope.Rmd")
  expect_match(template_problem(""), "テンプレート")
  expect_match(template_problem(NULL), "テンプレート")
})


test_that("change_problem checks seminar IDs and duplicates", {
  cols <- the$cols
  faculty <- tibble::tibble(
    !!cols$admin$fcid := c("PROFidA", "PROFidB"),
    !!cols$admin$fcname := c("教員A", "教員B")
  )
  change <- tibble::tibble(
    !!cols$change$student := c("STIDst1", "STIDst2"),
    !!cols$change$seminar := c("PROFidA", "PROFidB"),
    !!cols$change$name := NA_character_
  )
  expect_null(change_problem(change, faculty))

  typo <- change
  typo[[cols$change$seminar]][1] <- "PROFidX"
  expect_match(change_problem(typo, faculty), "STIDst1.*PROFidX")

  blank_sem <- change
  blank_sem[[cols$change$seminar]][2] <- NA
  expect_match(change_problem(blank_sem, faculty), "STIDst2")

  dup <- change
  dup[[cols$change$student]][2] <- "STIDst1"
  expect_match(change_problem(dup, faculty), "重複.*STIDst1")
})


test_that("drop_blank_rows removes rows without a student", {
  cols <- the$cols
  change <- tibble::tibble(
    !!cols$change$student := c("STIDst1", NA),
    !!cols$change$seminar := c("PROFidA", NA)
  )
  expect_equal(nrow(drop_blank_rows(change)), 1L)
})


test_that("rank_problem accepts blanks and numbers 1..100", {
  expect_null(rank_problem(c(1, NA, 2)))
  expect_null(rank_problem(c(NA, NA, NA)))   # 全部空欄（logical 列）
  expect_null(rank_problem(c(3, 50, 100)))   # 連番でなくてよい、100 まで可
  expect_null(rank_problem(c(1, 1, 2)))      # 重複は可（乱数で順を決める）
  expect_null(rank_problem(c(1.5, 2, NA)))   # 小数も可
})


test_that("rank_problem flags text and out-of-range ranks", {
  expect_match(rank_problem(c(0, 1, NA)), "使えない値: 0$")
  expect_match(rank_problem(c(-1, 1, NA)), "使えない値: -1$")
  expect_match(rank_problem(c(101, 1, NA)), "使えない値: 101$")
  expect_match(rank_problem(c("1位", "2", NA)), "使えない値: 1位$")
  expect_match(rank_problem(c("１", "2", NA)), "使えない値: １$")  # 全角数字
  expect_match(rank_problem(c(0, 101, 3)), "使えない値: 0, 101$")
})


test_that("student_ranks_problem passes valid student files", {
  expect_null(student_ranks_problem(test_path("samples", "good", "Students")))
})


test_that("point_problem accepts blanks and numbers", {
  expect_null(point_problem(c(70, NA, 0)))
  expect_null(point_problem(c(NA, NA)))          # 全部空欄（logical 列）
  expect_null(point_problem(c("80", "65.5", NA))) # 文字として入った数字
})


test_that("point_problem flags text such as letters and full-width digits", {
  expect_match(point_problem(c("A", "80", NA)), "使えない値: A$")
  expect_match(point_problem(c("８０", "80", NA)), "使えない値: ８０$")
})


# 評価シートの「評価」列に points を入れた教員ファイルを作る（設定は GPA 加算なし）
write_faculty_file <- function(points, ids = paste0("STIDst", 1:6)) {
  dir <- tempfile("faculty-")
  dir.create(dir)
  f <- file.path(dir, "PROFidA.xlsx")
  # 設定シートは B2:C3 を読む。1 行目（列名の行）は使われない
  settings <- data.frame(a = NA, b = c("設定項目", "GPAを加算"), c = c("チェック", "FALSE"))
  eval <- data.frame(ID = ids, `氏名` = paste0("学生", 1:6), `評価` = points,
                     `メモ` = NA_character_, check.names = FALSE)
  writexl::write_xlsx(list(`設定` = settings, `評価` = eval), f)
  f
}


test_that("faculty_points_problem names the file with an unusable evaluation", {
  expect_null(faculty_points_problem(test_path("samples", "good", "Faculty")))

  f <- write_faculty_file(c("70", "A", NA, "50", "40", "30"))
  msg <- faculty_points_problem(dirname(f))
  expect_match(msg, "PROFidA.xlsx")
  expect_match(msg, "A")
})


test_that("verify_professor_excel rejects an unusable evaluation", {
  students <- readxl::read_xlsx(test_path("samples", "good", "Admin", "students.xlsx"), 1)
  f <- write_faculty_file(c("70", "A", NA, "50", "40", "30"))
  expect_warning(ret <- verify_professor_excel(f, students), regexp = "使えない値")
  expect_false(ret)
})


test_that("read_professor_excel reads evaluations typed as text", {
  students <- readxl::read_xlsx(test_path("samples", "good", "Admin", "students.xlsx"), 1)
  f <- write_faculty_file(c("70", "60", NA, "50", "40", "30"))
  ret <- read_professor_excel(f, students)
  expect_equal(unname(ret), c(70, 60, 0, 50, 40, 30), tolerance = 0.005)
})
