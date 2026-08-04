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


test_that("slots_problem validates the capacity column", {
  faculty <- readxl::read_xlsx(test_path("samples", "good", "Admin", "faculty.xlsx"), 1)
  slots_col <- the$cols$admin$slots

  # 正常なら NULL
  expect_null(slots_problem(faculty))

  # 定員列がない
  expect_match(slots_problem(faculty[setdiff(names(faculty), slots_col)]),
               "定員列")

  # 空欄・0・非整数はゼミ名入りで報告される
  bad <- faculty
  bad[[slots_col]] <- c(NA, 0, 2.5)
  msg <- slots_problem(bad)
  expect_match(msg, "教員A")
  expect_match(msg, "教員B")
  expect_match(msg, "教員C")

  # 一部だけ不正なら、そのゼミだけ報告される
  partly <- faculty
  partly[[slots_col]] <- c(5, NA, 8)
  expect_match(slots_problem(partly), "教員B")
  expect_no_match(slots_problem(partly), "教員A")

  # students_xlsx を渡すと総定員 >= 学生数もチェックされる
  students <- readxl::read_xlsx(test_path("samples", "good", "Admin", "students.xlsx"), 1)
  expect_null(slots_problem(faculty, students))

  short <- faculty
  short[[slots_col]] <- c(2, 2, 1)  # 合計 5 < 学生 6
  expect_match(slots_problem(short, students), "総定員")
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
