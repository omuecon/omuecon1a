# 提出ファイルのフォルダを一時フォルダに組み立てる。
# files は「作るファイル名 = 中身にする samples/good/Students のファイル名」の名前付きベクトル
make_submissions <- function(files) {
  d <- tempfile("moodle-")
  dir.create(d)
  src <- test_path("samples", "good", "Students")
  for (nm in names(files)) {
    file.copy(file.path(src, files[[nm]]), file.path(d, nm))
  }
  d
}

# ワークシートを一時ファイルに書く（rows は ID, IDナンバ の 2 列だけ与える）
make_worksheet <- function(id, stid) {
  f <- tempfile(fileext = ".csv")
  ws <- data.frame(ID = id, `フルネーム` = "x", `IDナンバ` = stid, check.names = FALSE)
  readr::write_excel_csv(ws, f, na = "")  # BOM 付き UTF-8
  f
}

round1 <- function() {
  list(
    worksheet = test_path("samples", "moodle", "round1", "worksheet.csv"),
    dir = make_submissions(c(
      "学生 太郎_101_assignsubmission_file_希望.xlsx" = "STIDst1.xlsx",
      "学生_次郎_102_assignsubmission_file_ゼミ_999_assignsubmission_file_.xlsx" = "STIDst2.xlsx",
      "~$学生 太郎_101_assignsubmission_file_希望.xlsx" = "STIDst1.xlsx"
    ))
  )
}

round2 <- function() {
  list(
    worksheet = test_path("samples", "moodle", "round2", "worksheet.csv"),
    dir = make_submissions(c(
      "学生 太郎_201_assignsubmission_file_再提出.xlsx" = "STIDst6.xlsx"
    ))
  )
}


test_that("the worksheet's first column is read as ID despite the BOM", {
  ws <- read_worksheet(test_path("samples", "moodle", "round1", "worksheet.csv"))
  expect_true("ID" %in% names(ws))
})


test_that("submission_plan maps files to student IDs and lets the resubmission win", {
  res <- submission_plan(list(round1(), round2()))
  expect_null(res$problem)
  p <- res$plan[order(res$plan$to), ]
  expect_equal(p$to, c("STIDst1.xlsx", "STIDst2.xlsx"))
  expect_equal(p$round, c(2L, 1L))
  expect_match(p$from[1], "再提出\\.xlsx$")
  expect_match(basename(p$from[2]), "^学生_次郎_102_")   # 最初の一致を使う
})


test_that("submission_plan works with the first round only", {
  res <- submission_plan(list(round1()))
  expect_null(res$problem)
  expect_equal(sort(res$plan$to), c("STIDst1.xlsx", "STIDst2.xlsx"))
  expect_true(all(res$plan$round == 1L))
})


test_that("submission_plan stops on files it cannot place", {
  ws <- make_worksheet(c("参加者101", "参加者102"), c("STIDst1", NA))

  check <- function(files, pattern) {
    res <- submission_plan(list(list(worksheet = ws, dir = make_submissions(files))))
    expect_match(res$problem, pattern)
    expect_equal(nrow(res$plan), 0L)
  }

  # ワークシートにない参加者番号
  check(c("a_999_assignsubmission_file_x.xlsx" = "STIDst1.xlsx"),
        "a_999_assignsubmission_file_x\\.xlsx")
  # IDナンバ が空欄の行
  check(c("b_102_assignsubmission_file_x.xlsx" = "STIDst1.xlsx"),
        "b_102_assignsubmission_file_x\\.xlsx")
  # 同じ回に同じ学生のファイルが 2 つ
  check(c("a_101_assignsubmission_file_x.xlsx" = "STIDst1.xlsx",
          "a_101_assignsubmission_file_y.xlsx" = "STIDst2.xlsx"),
        "STIDst1")
  # 形式に合わないファイル名・xlsx 以外の提出物
  check(c("memo.xlsx" = "STIDst1.xlsx"), "memo\\.xlsx")
  check(c("a_101_assignsubmission_file_x.pdf" = "STIDst1.xlsx"),
        "a_101_assignsubmission_file_x\\.pdf")
})


test_that("import_submissions copies, overwrites, and reports extra files", {
  r2 <- round2()
  res <- submission_plan(list(round1(), r2))

  dest <- tempfile("students-")
  dir.create(dest)
  src <- test_path("samples", "good", "Students")
  file.copy(file.path(src, "STIDst3.xlsx"), file.path(dest, "STIDst1.xlsx"))  # 古い中身
  file.copy(file.path(src, "STIDst3.xlsx"), file.path(dest, "STIDst9.xlsx"))

  out <- import_submissions(res$plan, dest)
  expect_equal(out$copied, 2L)
  expect_equal(out$replaced, 1L)
  expect_equal(out$extra, "STIDst9.xlsx")

  resub <- list.files(r2$dir, full.names = TRUE)
  expect_equal(unname(tools::md5sum(file.path(dest, "STIDst1.xlsx"))),
               unname(tools::md5sum(resub)))
  expect_true(file.exists(resub))  # 元のファイルは残る
})
