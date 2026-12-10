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

    if (!dir.exists(rounds[[i]]$dir)) {
      problems <- c(problems, paste0(label, ": 提出ファイルのフォルダが見つかりません: ",
                                     rounds[[i]]$dir))
      next
    }

    # Excel のロックファイル (~$*) は無視する
    files <- list.files(rounds[[i]]$dir)
    files <- files[!startsWith(files, "~$")]
    if (length(files) == 0) {
      problems <- c(problems, paste0(
        label, ": フォルダに提出ファイルがありません（展開したフォルダを選んでいるか確認してください）: ",
        rounds[[i]]$dir
      ))
      next
    }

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
  # file.copy の警告（失敗の理由）は集めて、エラーの説明に含める
  reasons <- character(0)
  ok <- withCallingHandlers(
    file.copy(plan$from, file.path(dest, plan$to), overwrite = TRUE),
    warning = function(w) {
      reasons <<- c(reasons, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (!all(ok)) {
    stop("コピーできなかったファイルがあります: ",
         paste(plan$to[!ok], collapse = ", "),
         if (length(reasons) > 0) paste0("\n理由: ", paste(unique(reasons), collapse = "\n")),
         call. = FALSE)
  }
  list(
    copied = sum(ok),
    replaced = sum(plan$round > 1L),
    extra = extra
  )
}


# Step1 の「取り込み」ボタンの処理（1）: 選んだパスを確かめて計画を作る。まだコピーしない。
# 返り値: list(problem, plan, dest, summary)。summary は確認画面に出す行
# （古い年度のパスが残っていても気づけるよう、各回のワークシートとフォルダを示す）。
prepare_worksheet_import <- function(rv) {
  given <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  fail <- function(msg) list(problem = msg, plan = NULL, dest = NULL, summary = NULL)

  dest <- rv[["students-dir"]]
  if (!given(dest) || !dir.exists(dest)) {
    return(fail("学生ファイルのフォルダ (Step0) が設定されていないか、見つかりません。"))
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
      "（使わないときは「クリア」で両方とも空欄にします）。"
    )))
  }
  if (ws2) {
    rounds[[2]] <- list(worksheet = rv[["worksheet-2"]], dir = rv[["submissions-2"]])
  }

  res <- tryCatch(submission_plan(rounds),
                  error = function(e) list(problem = conditionMessage(e)))
  if (!is.null(res$problem)) {
    return(fail(res$problem))
  }

  plan <- res$plan
  summary <- c(
    unlist(lapply(seq_along(rounds), function(i) {
      label <- if (i == 1) "1 回目" else "再提出"
      c(paste0(label, " のワークシート: ", rounds[[i]]$worksheet),
        paste0(label, " のフォルダ: ", rounds[[i]]$dir))
    })),
    paste0("取り込む学生: ", nrow(plan), " 人（うち再提出のファイル ",
           sum(plan$round > 1L), " 人）"),
    paste0("取り込み先: ", dest)
  )
  list(problem = NULL, plan = plan, dest = dest, summary = summary)
}


# Step1 の「取り込み」ボタンの処理（2）: 確認後にコピーする。
# コピーの失敗（Excel で開いている、ネットワークの切断など）はエラーで止めず
# problem として返す。やり直せば上書きされるので、途中まで入っていても問題ない。
execute_worksheet_import <- function(prep) {
  tryCatch(
    list(problem = NULL, result = import_submissions(prep$plan, prep$dest)),
    error = function(e) {
      list(problem = paste0(
        conditionMessage(e),
        "\nExcel で開いていないか、フォルダに書き込めるかを確認して、もう一度取り込んでください。"
      ), result = NULL)
    }
  )
}


# 確認を挟まずに (1)(2) を続けて行う（テスト用、コンソール用）
run_worksheet_import <- function(rv) {
  prep <- prepare_worksheet_import(rv)
  if (!is.null(prep$problem)) {
    return(list(problem = prep$problem, result = NULL))
  }
  execute_worksheet_import(prep)
}
