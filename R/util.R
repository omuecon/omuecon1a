pkg_file <- function(..., pkg = .packageName) {
  system.file(..., package = pkg, mustWork = TRUE)
}

# フォルダ・ファイル選択の基点。ホームに加えてマウント済みボリューム
# (Windows ではネットワークドライブを含む全ドライブレター) を列挙する。
default_roots <- function() {
  volumes <- tryCatch(shinyFiles::getVolumes()(), error = function(e) NULL)
  c(c(home = path.expand("~")), volumes)
}

# フォルダ内の Excel ファイル一覧。Excel が開いている間に作るロックファイル
# (~$*.xlsx) は読めないので除く（共有ドライブ上で他の人が開いていると残る）。
xlsx_files <- function(dir, full.names = FALSE) {
  list.files(dir, pattern = "^[^~].*\\.xlsx$", full.names = full.names)
}

n_checked <- function(x) {
  if (is.null(x)) 0 else length(x)
}

# 設定されたパスが実在すればそれを返し、無ければ NULL を返す。
# warn = FALSE は「起動時点でまだ存在しなくて当然」のパス
# (アプリ自身が生成する出力ファイル) 用。
path_exists <- function(path, warn = TRUE) {

  if (is.null(path)) return(invisible())

  if (file.exists(path)) {
    path
  } else {
    if (warn) {
      warning("File/directory does not exist: ", path,
              immediate. = TRUE)
    }
    invisible()
  }
}


#' Last n letters
#'
#' @param s character vector.
#' @param n integer.
#'
#' @return character vector. The elements of the result vector are last n letters
#'  of input vector s.
#' @export
#'
#' @examples
#' last_n(c("abc", "wxyz"), 2)
last_n <- function(s, n) {
  stop <- nchar(s)
  start <- stop - n + 1
  substr(s, start, stop)
}


# https://joshuacook.netlify.app/post/integer-values-ggplot-axis/
integer_breaks <- function(n = 5, ...) {
  fxn <- function(x) {
    breaks <- floor(pretty(x, n, ...))
    names(breaks) <- attr(breaks, "labels")
    breaks
  }
  return(fxn)
}


# 問題メッセージが NULL でなければアラートを表示して TRUE を返す
alert_problem <- function(msg, title = "Error!") {
  if (is.null(msg)) {
    return(FALSE)
  }
  shinyalert::shinyalert(title = title, text = msg)
  TRUE
}


# 名前付きの col_types スペックを、実ファイルのヘッダ順に合わせて解決する。
# スカラー ("text" 等) や名前なし・NULL はそのまま返す（従来挙動）。
# 名前付きの場合は、一致した列だけ型を適用し、未知の列は "guess" にする
# ことで、管理データに列が追加・並べ替えされても崩れないようにする。
resolve_col_types <- function(path, col_types) {
  if (is.null(col_types) || is.null(names(col_types))) {
    return(col_types)
  }

  header <- names(readxl::read_excel(path, n_max = 0))
  out <- rep("guess", length(header))
  hit <- match(names(col_types), header)
  ok <- !is.na(hit)
  out[hit[ok]] <- col_types[ok]
  out
}


tryRead <- function(file, msg, title = "Error!", ...) {

  ddd <- list(...)

  if (!is.null(file) && length(ext <- xfun::file_ext(file)) > 0) {
    reader <- switch(
      ext,
      xlsx = function(x) readxl::read_xlsx(x, col_types = resolve_col_types(x, ddd$col_types)),
      xls = function(x) readxl::read_xls(x, col_types = resolve_col_types(x, ddd$col_types)),
      rds = function(x) readRDS(x)
    )

    obj <- try(reader(file), silent = TRUE)
  } else {
    obj <- NULL
  }

  if (inherits(obj, "try-error") || is.null(obj)) {
    shinyalert::shinyalert(
      title = title,
      text = msg
    )
    rlang::return_from(parent.frame(1), NULL)
  }

  obj
}







