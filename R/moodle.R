# Moodle の課題からダウンロードした学生提出ファイルの取り込み ----
#
# 一括ダウンロードしたファイルの名前は
#   名前_66396_assignsubmission_file_学生がつけたファイル名.xlsx
# になる。数字 (66396) はオフライン評定ワークシート (CSV) の ID 列
# 「参加者66396」の数字で、同じ行の IDナンバ が学籍番号。
# 設計: devnote/2026-12-10-moodle-worksheet-import-design.md


# 評定ワークシートを読み、参加者番号 (participant) と学籍番号 (stid) を返す。
# Moodle の CSV は BOM 付き UTF-8 (readr が BOM を取り除く)。
read_worksheet <- function(path) {
  ws <- readr::read_csv(path, col_types = readr::cols(.default = "c"),
                        progress = FALSE)
  missing <- setdiff(c("ID", "IDナンバ"), names(ws))
  if (length(missing) > 0) {
    stop(basename(path), " は評定ワークシートではないようです（列 ",
         paste(missing, collapse = ", "), " がありません）。", call. = FALSE)
  }
  tibble::tibble(
    ID = ws[["ID"]],
    participant = sub("^\\D*([0-9]+).*$", "\\1", ws[["ID"]]),
    stid = ws[["IDナンバ"]]
  )
}


# 取り込みの計画を作る。rounds は list(list(worksheet = , dir = ), ...) で、
# 後の回ほど優先する（再提出が 1 回目に勝つ）。
# 問題が 1 つでもあれば plan は 0 行、problem に説明を返す。
submission_plan <- function(rounds) {
  empty <- tibble::tibble(from = character(0), to = character(0), round = integer(0))
  problems <- character(0)
  plans <- list()

  for (i in seq_along(rounds)) {
    label <- if (i == 1) "1 回目" else paste0(i, " 回目（再提出）")
    ws <- read_worksheet(rounds[[i]]$worksheet)

    # Excel のロックファイル (~$*) は無視する
    files <- list.files(rounds[[i]]$dir)
    files <- files[!startsWith(files, "~$")]

    num <- regmatches(files, regexpr("_[0-9]+_assignsubmission_file_", files))
    has_num <- grepl("_[0-9]+_assignsubmission_file_", files)
    participant <- rep(NA_character_, length(files))
    participant[has_num] <- gsub("\\D", "", num)

    bad_name <- !has_num | !grepl("\\.xlsx$", files, ignore.case = TRUE)
    if (any(bad_name)) {
      problems <- c(problems, paste0(
        label, ": 名前の形式が違うか Excel (.xlsx) でないファイル: ",
        paste(files[bad_name], collapse = ", ")
      ))
    }

    ok <- !bad_name
    row <- match(participant[ok], ws$participant)
    stid <- ws$stid[row]

    no_row <- is.na(row)
    if (any(no_row)) {
      problems <- c(problems, paste0(
        label, ": 評定ワークシートに参加者番号がないファイル: ",
        paste(files[ok][no_row], collapse = ", ")
      ))
    }
    no_stid <- !no_row & (is.na(stid) | !nzchar(trimws(stid)))
    if (any(no_stid)) {
      problems <- c(problems, paste0(
        label, ": IDナンバ が空欄の参加者のファイル: ",
        paste(files[ok][no_stid], collapse = ", ")
      ))
    }

    found <- !no_row & !no_stid
    stid <- trimws(stid[found])
    dup <- unique(stid[duplicated(stid)])
    if (length(dup) > 0) {
      problems <- c(problems, paste0(
        label, ": 同じ学生のファイルが 2 つ以上あります: ",
        paste(dup, collapse = ", ")
      ))
    }

    plans[[i]] <- tibble::tibble(
      from = file.path(rounds[[i]]$dir, files[ok][found]),
      to = paste0(stid, ".xlsx"),
      round = i
    )
  }

  if (length(problems) > 0) {
    return(list(plan = empty, problem = paste(problems, collapse = "\n")))
  }

  # 学生ごとに最後の回のファイルを採る
  plan <- dplyr::bind_rows(empty, plans) |>
    dplyr::arrange(dplyr::desc(.data$round)) |>
    dplyr::distinct(.data$to, .keep_all = TRUE) |>
    dplyr::arrange(.data$to)

  list(plan = plan, problem = NULL)
}


# 計画どおりに dest へコピーする。同名のファイルは上書きし、
# dest にあって今回の取り込みに含まれない .xlsx は消さずに extra で返す。
import_submissions <- function(plan, dest) {
  extra <- setdiff(xlsx_files(dest), plan$to)
  ok <- file.copy(plan$from, file.path(dest, plan$to), overwrite = TRUE)
  if (!all(ok)) {
    stop("コピーできなかったファイルがあります: ",
         paste(basename(plan$from[!ok]), collapse = ", "), call. = FALSE)
  }
  list(
    copied = sum(ok),
    replaced = sum(plan$round > 1L),
    extra = extra
  )
}


# Step1 の「取り込み」ボタンの処理。rv から選んだパスを集め、計画を作ってコピーする。
# 返り値: list(problem = NULL | character(1), result = import_submissions() の結果)
run_worksheet_import <- function(rv) {
  given <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  fail <- function(msg) list(problem = msg, result = NULL)

  if (!given(rv[["students-dir"]])) {
    return(fail("学生ファイルのフォルダ (Step0) が設定されていません。"))
  }
  if (!given(rv[["worksheet-1"]]) || !given(rv[["submissions-1"]])) {
    return(fail("1 回目の評定ワークシートと提出ファイルのフォルダを選んでください。"))
  }
  rounds <- list(list(worksheet = rv[["worksheet-1"]], dir = rv[["submissions-1"]]))

  ws2 <- given(rv[["worksheet-2"]])
  dir2 <- given(rv[["submissions-2"]])
  if (ws2 != dir2) {
    return(fail(paste0(
      "再提出は評定ワークシートと提出ファイルのフォルダを両方選んでください",
      "（使わないときは両方とも空欄にします）。"
    )))
  }
  if (ws2) {
    rounds[[2]] <- list(worksheet = rv[["worksheet-2"]], dir = rv[["submissions-2"]])
  }

  plan <- tryCatch(submission_plan(rounds),
                   error = function(e) list(problem = conditionMessage(e)))
  if (!is.null(plan$problem)) {
    return(fail(plan$problem))
  }
  list(problem = NULL, result = import_submissions(plan$plan, rv[["students-dir"]]))
}
