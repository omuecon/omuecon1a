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


test_that("run_worksheet_import copies files into students-dir", {
  r1 <- round1()
  r2 <- round2()
  dest <- tempfile("students-")
  dir.create(dest)
  rv <- list(`students-dir` = dest,
             `worksheet-1` = r1$worksheet, `submissions-1` = r1$dir,
             `worksheet-2` = r2$worksheet, `submissions-2` = r2$dir)

  out <- run_worksheet_import(rv)
  expect_null(out$problem)
  expect_equal(sort(xlsx_files(dest)), c("STIDst1.xlsx", "STIDst2.xlsx"))
  expect_equal(out$result$replaced, 1L)

  # 再提出を使わない（両方空欄）
  dest1 <- tempfile("students-")
  dir.create(dest1)
  rv1 <- modifyList(rv, list(`students-dir` = dest1, `worksheet-2` = "", `submissions-2` = NULL))
  expect_null(run_worksheet_import(rv1)$problem)
  expect_equal(sort(xlsx_files(dest1)), c("STIDst1.xlsx", "STIDst2.xlsx"))
})


test_that("run_worksheet_import refuses incomplete choices", {
  r1 <- round1()
  r2 <- round2()
  dest <- tempfile("students-")
  dir.create(dest)
  rv <- list(`students-dir` = dest,
             `worksheet-1` = r1$worksheet, `submissions-1` = r1$dir)

  # 再提出のワークシートだけ選んだ
  expect_match(run_worksheet_import(c(rv, `worksheet-2` = r2$worksheet))$problem, "再提出")
  # 1 回目のフォルダがない
  expect_match(run_worksheet_import(modifyList(rv, list(`submissions-1` = "")))$problem, "1 回目")
  # 学生ファイルのフォルダ未設定
  expect_match(run_worksheet_import(modifyList(rv, list(`students-dir` = NULL)))$problem,
               "学生ファイルのフォルダ")
  # どれも何もコピーしていない
  expect_length(xlsx_files(dest), 0)
})


test_that("step1 UI offers both student-file formats", {
  h <- as.character(step1_ui())
  expect_match(h, "student-format")
  expect_match(h, "worksheet-1")
  expect_match(h, "submissions-2")
  expect_match(h, "rename-btn")
  expect_match(h, "import-btn")
})


test_that("submission_plan stops on an empty or missing submissions folder", {
  ws <- test_path("samples", "moodle", "round1", "worksheet.csv")
  empty <- tempfile("empty-")
  dir.create(empty)
  res <- submission_plan(list(list(worksheet = ws, dir = empty)))
  expect_match(res$problem, "提出ファイルがありません")

  res <- submission_plan(list(list(worksheet = ws, dir = file.path(empty, "nope"))))
  expect_match(res$problem, "見つかりません")
})


test_that("run_worksheet_import reports a missing students folder instead of failing", {
  r1 <- round1()
  rv <- list(`students-dir` = file.path(tempdir(), "no-such-students-dir"),
             `worksheet-1` = r1$worksheet, `submissions-1` = r1$dir)
  expect_match(run_worksheet_import(rv)$problem, "学生ファイルのフォルダ")
})


test_that("run_worksheet_import reports copy failures instead of failing", {
  skip_on_os("windows")  # 書き込み禁止フォルダを chmod で作る
  r1 <- round1()
  dest <- tempfile("students-")
  dir.create(dest)
  Sys.chmod(dest, "555")
  on.exit(Sys.chmod(dest, "755"), add = TRUE)
  skip_if(file.access(dest, 2) == 0, "root では書き込み禁止にできない")
  rv <- list(`students-dir` = dest, `worksheet-1` = r1$worksheet, `submissions-1` = r1$dir)

  out <- NULL
  expect_no_error(out <- run_worksheet_import(rv))
  expect_match(out$problem, "コピーできなかった")
})


test_that("prepare_worksheet_import summarizes each round for confirmation", {
  r1 <- round1()
  r2 <- round2()
  dest <- tempfile("students-")
  dir.create(dest)
  rv <- list(`students-dir` = dest,
             `worksheet-1` = r1$worksheet, `submissions-1` = r1$dir,
             `worksheet-2` = r2$worksheet, `submissions-2` = r2$dir)

  prep <- prepare_worksheet_import(rv)
  expect_null(prep$problem)
  expect_equal(nrow(prep$plan), 2L)
  expect_length(xlsx_files(dest), 0)  # まだ何もコピーしない

  s <- paste(prep$summary, collapse = "\n")
  expect_match(s, r2$worksheet, fixed = TRUE)   # 再提出に使うファイルの場所を見せる
  expect_match(s, r2$dir, fixed = TRUE)
  expect_match(s, "2 人")
})


test_that("step1 UI has a clear button for the resubmission pickers", {
  expect_match(as.character(step1_ui()), "clear-resubmission")
})
