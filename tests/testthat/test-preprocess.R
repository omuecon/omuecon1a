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
