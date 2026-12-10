rename_student_excel <- function(dir, nc) {
  cols <- the$cols

  # 学生ファイルの名前が長すぎて読み込めないので修正する。
  .student_files <- list.files(dir, "\\.xlsx$")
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

  message(basename(f), "... ok")
  TRUE
}
