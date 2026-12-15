rename_student_excel <- function(dir, nc) {
  cols <- the$cols

  # 学生ファイルの名前が長すぎて読み込めないので修正する。
  .student_files <- xlsx_files(dir)
  .student_before <- .student_files[nchar(.student_files) > (nc + 5)]

  n <- length(.student_before)

  if (n != 0) {
    .student_after <- paste0(substr(.student_before, 1, nc), ".xlsx")
    file.rename(
      file.path(dir, .student_before),
      file.path(dir, .student_after)
    )
    message("Renamed ", n, " files", "\n")
  } else {
    message("...Skipped....", "\n")
  }

  n
}


# 検証 NG を「ファイル名... 理由: 該当項目」の形式の警告にまとめる
warn_invalid <- function(file, reason, items) {
  warning(
    basename(file), "... ", reason, ": ",
    paste(items, collapse = ", "),
    call. = FALSE
  )
}


# ゼミ定員（Step0 で全ゼミ一律に指定し、ゼミの数だけ並べたベクトル）を検証する。
# 問題があれば説明文字列を、なければ NULL を返す。
# n_students（マッチングに参加する学生数）を渡すと総定員が足りるかも確認する
# （不足すると未配属 (NA) の学生が生じるため、マッチング前に必須）。
slots_problem <- function(slots, n_students = NULL) {
  if (anyNA(slots) || any(slots < 1) || any(slots != round(slots))) {
    return("ゼミ定員 (Step0) が空欄または正の整数ではありません。")
  }

  if (!is.null(n_students) && sum(slots) < n_students) {
    return(paste0(
      "総定員 (", sum(slots), ") が学生数 (", n_students,
      ") より少ないため、全員を配属できません。定員を見直してください。"
    ))
  }

  NULL
}


# ファイル名から ID を取り、一覧の ID に大文字・小文字を区別せずに合わせる。
# Windows はファイル名の大小を区別しないので、書き方の違いでゼミを見失わないようにする。
# 一覧に無い ID はそのまま返す。nc を渡すと先頭 nc 文字を ID とする（学生ファイル）。
file_id <- function(f, ids, nc = NULL) {
  x <- tools::file_path_sans_ext(basename(f))
  if (!is.null(nc)) x <- substr(x, 1, nc)
  i <- match(toupper(x), toupper(ids))
  ifelse(is.na(i), x, ids[i])
}


# ゼミ一覧・学生一覧と、フォルダのファイル名が合っているかを確かめる。
# 合わないと効用行列を組めず、R の「添え字が範囲外」で止まるので、名前を出して先に止める。
file_ids_problem <- function(faculty_xlsx, students_xlsx, dir_faculty, dir_student, nc) {
  cols <- the$cols
  fc_ids <- faculty_xlsx[[cols$admin$fcid]]
  st_ids <- students_xlsx[[cols$admin$stid]]
  fc_files <- file_id(xlsx_files(dir_faculty), fc_ids)
  st_files <- file_id(xlsx_files(dir_student), st_ids, nc)

  no_file <- setdiff(fc_ids, fc_files)
  unknown <- setdiff(st_files, st_ids)
  problems <- c(
    if (length(no_file) > 0)
      paste0("教員ファイルが無いゼミ: ", paste(no_file, collapse = ", ")),
    if (length(unknown) > 0)
      paste0("学生一覧に無い学生ファイル: ", paste(unknown, collapse = ", "))
  )
  if (length(problems) == 0) {
    return(NULL)
  }
  paste0(
    "ゼミ一覧・学生一覧と、フォルダのファイル名が合いません。",
    paste0(" ", problems, "。", collapse = "")
  )
}


# 効用行列に NA が残っていれば、どのゼミのどの学生かを示すメッセージを返す。
# 教員側の NA は matchingR が黙って受け入れ、配属を歪めるため、マッチング前に止める。
# GPA の欠け（GPA加算ありのゼミ）や、教員ファイルにない学生で生じる。
utility_na_problem <- function(util) {
  na_pairs <- function(m) {
    idx <- which(is.na(m), arr.ind = TRUE)
    if (nrow(idx) == 0) {
      return(character(0))
    }
    paste0(rownames(m)[idx[, 1]], " / ", colnames(m)[idx[, 2]])
  }
  fc <- na_pairs(t(util$Faculty)) # ゼミ / 学生
  st <- na_pairs(util$Student)    # ゼミ / 学生
  if (length(fc) == 0 && length(st) == 0) {
    return(NULL)
  }
  paste0(
    "評価または希望の値が欠けているため、マッチングできません",
    "（GPA の空欄、ファイルに載っていない学生などを確認してください）。",
    if (length(fc) > 0) paste0(" 教員側 (ゼミ / 学生): ", paste(fc, collapse = ", ")),
    if (length(st) > 0) paste0(" 学生側 (ゼミ / 学生): ", paste(st, collapse = ", "))
  )
}


# 希望順位や評価の列を数値にする（読み込んだままの型によらない）。
# 数として読めない値は NA になるので、使う前に rank_problem() や point_problem() で点検しておく。
parse_rank <- function(ranks) {
  suppressWarnings(as.numeric(as.character(ranks)))
}


# 学生の希望順位の列を検証する。空欄か 1〜100 の数なら有効（100 は空欄と同じ
# 「順位なし」扱い、重複や小数も可）。文字（全角数字を含む）・1 未満・100 超えは
# 点検が必要なので、書かれたままの表記で列挙した説明文字列を返す。
rank_problem <- function(ranks) {
  raw <- as.character(ranks)
  given <- !is.na(raw) & nzchar(trimws(raw))
  num <- parse_rank(ranks)
  bad <- given & (is.na(num) | num < 1 | num > 100)
  if (!any(bad)) {
    return(NULL)
  }
  paste0("希望順位に使えない値: ", paste(raw[bad], collapse = ", "))
}


# 学生ファイルのフォルダ全体について rank_problem() を確かめ、
# 問題のあるファイルを「ファイル名: 説明」で並べて返す。
student_ranks_problem <- function(dir_student) {
  rank_col <- the$cols$student$rank
  msg <- character(0)
  for (f in xlsx_files(dir_student, full.names = TRUE)) {
    x <- readxl::read_excel(f, sheet = 1)
    p <- if (rank_col %in% names(x)) {
      rank_problem(x[[rank_col]])
    } else {
      paste0("列「", rank_col, "」がありません")
    }
    if (!is.null(p)) msg <- c(msg, paste0(basename(f), ": ", p))
  }
  if (length(msg) == 0) {
    return(NULL)
  }
  paste(c("学生の希望順位を点検してください。", msg), collapse = " ")
}


# 教員の評価の列を検証する。空欄か数なら有効（空欄は 0 点として扱う。尺度は決めない）。
# 文字（全角数字を含む）は点検が必要なので、書かれたままの表記で列挙した説明文字列を返す。
point_problem <- function(points) {
  raw <- as.character(points)
  given <- !is.na(raw) & nzchar(trimws(raw))
  bad <- given & is.na(parse_rank(points))
  if (!any(bad)) {
    return(NULL)
  }
  paste0("評価に使えない値: ", paste(raw[bad], collapse = ", "))
}


# 教員ファイルのフォルダ全体について point_problem() を確かめ、
# 問題のあるファイルを「ファイル名: 説明」で並べて返す。
faculty_points_problem <- function(dir_faculty) {
  cols <- the$cols
  msg <- character(0)
  for (f in xlsx_files(dir_faculty, full.names = TRUE)) {
    x <- readxl::read_excel(f, sheet = cols$seminar_meta$eval_sheet)
    p <- if (cols$seminar$point %in% names(x)) {
      point_problem(x[[cols$seminar$point]])
    } else {
      paste0("列「", cols$seminar$point, "」がありません")
    }
    if (!is.null(p)) msg <- c(msg, paste0(basename(f), ": ", p))
  }
  if (length(msg) == 0) {
    return(NULL)
  }
  paste(c("教員の評価を点検してください。", msg), collapse = " ")
}


# 乱数シード（オプション画面）が空欄・非整数なら説明文字列を返す。
seed_problem <- function(seed) {
  if (is.null(seed) || is.na(seed)) {
    return("乱数シード (オプション) が空欄または整数ではありません。")
  }
  NULL
}


# Moodle 公開用テンプレートを検証する。実在するファイルか、パッケージ同梱の
# テンプレート名（パスを含まないファイル名）なら NULL を返す。
# 出力を書き始める前に呼び、途中で止まって新旧の出力が混ざるのを防ぐ。
template_problem <- function(template_file) {
  if (is.null(template_file) || !nzchar(template_file)) {
    return("Moodle 公開用テンプレートが指定されていません。")
  }
  if (file.exists(template_file)) {
    return(NULL)
  }
  if (basename(template_file) == template_file &&
      nzchar(system.file("template", template_file, package = .packageName))) {
    return(NULL)
  }
  paste0("Moodle 公開用テンプレートが見つかりません: ", template_file)
}


# 変更希望一覧 (change.xlsx) から学籍番号が空の行（空行）を除く。
drop_blank_rows <- function(change_xls) {
  student <- the$cols$change$student
  change_xls[!is.na(change_xls[[student]]) & nzchar(change_xls[[student]]), ]
}


# 変更希望一覧を検証する。ゼミ一覧にない（空欄を含む）ゼミ ID や、
# 同じ学生の重複があれば説明文字列を返す。誤った ID のまま進めると、
# その学生は配属一覧から黙って消える。
change_problem <- function(change_xls, faculty_xlsx) {
  cols <- the$cols
  student <- change_xls[[cols$change$student]]
  seminar <- change_xls[[cols$change$seminar]]

  msg <- character(0)

  unknown <- is.na(seminar) | !seminar %in% faculty_xlsx[[cols$admin$fcid]]
  if (any(unknown)) {
    msg <- c(msg, paste0(
      "ゼミ一覧にないゼミ ID があります (学生: ゼミ ID): ",
      paste0(student[unknown], ": ", seminar[unknown], collapse = ", ")
    ))
  }

  dup <- unique(student[duplicated(student)])
  if (length(dup) > 0) {
    msg <- c(msg, paste0("同じ学生が重複しています: ", paste(dup, collapse = ", ")))
  }

  if (length(msg) == 0) NULL else paste(c("変更希望一覧 (change.xlsx):", msg), collapse = " ")
}


# 空きゼミ一覧に定員超過（空き枠が負）のゼミがあれば説明文字列を、
# なければ NULL を返す。
overcap_problem <- function(notfull) {
  cols <- the$cols

  over <- notfull[[cols$notfull$openslots]] < 0
  if (!any(over)) {
    return(NULL)
  }

  paste0(
    "配属数が定員を超えているゼミがあります: ",
    paste(notfull[[cols$notfull$seminar]][over], collapse = ", ")
  )
}


verify_student_excel <- function(f, faculty) {
  cols <- the$cols

  # 学生作成の Excel ファイルを1つ読む
  x <- readxl::read_excel(f, sheet = 1)

  # 必須列の確認
  .required_cols_st <- c(cols$student$fcname, cols$student$rank)
  nonexistent_col <- is.na(match(.required_cols_st, names(x)))

  if (any(nonexistent_col)) {
    warn_invalid(f, "必須列がありません。", .required_cols_st[nonexistent_col])
    return(FALSE)
  }

  # 行（教員名）の確認
  f_prof_name <- faculty |> dplyr::pull(cols$admin$fcname)
  x_prof_name <- x |> dplyr::pull(cols$student$fcname)

  nonexistent_row <- is.na(match(f_prof_name, x_prof_name))
  if (any(nonexistent_row)) {
    warn_invalid(f, "教員が脱落しています",
                 faculty[[cols$admin$fcname]][nonexistent_row])
    return(FALSE)
  }

  # 希望順位の値の確認（1〜100 の数か空欄）
  rank_msg <- rank_problem(x[[cols$student$rank]])
  if (!is.null(rank_msg)) {
    warning(basename(f), "... ", rank_msg, call. = FALSE)
    return(FALSE)
  }

  message(basename(f), "... ok")
  TRUE
}


verify_professor_excel <- function(f, students) {
  cols <- the$cols

  # 教員作成の Excel ファイルを1つ読む
  x <- readxl::read_excel(f, sheet = cols$seminar_meta$eval_sheet)

  # 必須列の確認
  .required_cols_fc <- c(cols$seminar$stid, cols$seminar$point)
  nonexistent_col <- is.na(match(.required_cols_fc, names(x)))
  if (any(nonexistent_col)) {
    warn_invalid(f, "必須列がありません。", .required_cols_fc[nonexistent_col])
    return(FALSE)
  }

  # 行（学生）の確認
  nonexistent_row <-
    is.na(match(
      students |> dplyr::pull(cols$admin$stid),
      x |> dplyr::pull(cols$seminar$stid)
    ))

  if (any(nonexistent_row)) {
    warn_invalid(f, "学生が脱落しています",
                 students[[cols$admin$stid]][nonexistent_row])
    return(FALSE)
  }

  # 評価の値の確認（数か空欄）
  point_msg <- point_problem(x[[cols$seminar$point]])
  if (!is.null(point_msg)) {
    warning(basename(f), "... ", point_msg, call. = FALSE)
    return(FALSE)
  }

  message(basename(f), "... ok")
  TRUE
}
