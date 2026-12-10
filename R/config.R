
read_config <- function(config) {
  # 保存ボタンの書き戻し先。設定ファイルがなければ作業フォルダの project.yml に作る
  the$cfg_path <- normalizePath(config %||% "project.yml", mustWork = FALSE)
  the$cfg <- if (!is.null(config)) {
    yaml::read_yaml(config)
  } else if (file.exists("project.yml")) {
    yaml::read_yaml("project.yml")
  } else {
    NULL
  }
}


# 画面の設定を project.yml に書き戻す。既にある行は値だけを書き換え、
# コメントと並び順を残す。ない項目は末尾に足す。空の値は書かない
save_config <- function(path, values) {
  keep <- vapply(values, function(v) {
    length(v) == 1 && !is.na(v) && nzchar(as.character(v))
  }, logical(1))
  values <- values[keep]

  lines <- if (file.exists(path)) readLines(path, encoding = "UTF-8") else character()
  for (key in names(values)) {
    value <- sub("\n$", "", yaml::as.yaml(values[[key]]))
    pattern <- paste0('^(\\s*"?', gsub("([.])", "\\\\\\1", key), '"?\\s*:).*$')
    hit <- grep(pattern, lines)
    if (length(hit) > 0) {
      lines[hit[1]] <- paste(sub(pattern, "\\1", lines[hit[1]]), value)
    } else {
      lines <- c(lines, paste0('"', key, '": ', value))
    }
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(lines, con)
  invisible(path)
}

# project.yml に書き戻す画面の値。Moodle の取り込みで選ぶもの（毎回選び直す）と
# 見込判定のチェックは含めない
config_values <- function(rv, input) {
  paths <- c("root-dir", "admin-dir", "faculty-dir", "students-dir", "results-dir",
             "faculty-list", "students-list", "change-xlsx", "gakuen-xlsx",
             "step2-template", "step3-template", "step4-template")
  values <- lapply(stats::setNames(paths, paths), function(k) rv[[k]])
  c(values, list(
    `student-files` = input[["step1-student-format"]],
    `step2.rds` = rv[["step2-rds"]],
    `step3.rds` = rv[["step3-rds"]],
    slots = rv[["slots"]],
    digits = rv[["digits"]],
    `random-seed` = rv[["random-seed"]]
  ))
}
