choose_dir <- function(caption = "select a directory") {
  dir <- tryCatch(
    error = function(e) {
      message("You are not on Windows. Attempting RStudio API...\n")
      rstudioapi::selectDirectory(caption)
    },
    utils::choose.dir(caption = caption)
  )
}


#' Prepare project directory
#'
#' Extract sample files, the recommended structure for the matching project.
#' This function is intended to be used in the interactive shell.
#'
#' @param dir character. The name of the directory to extract sample files.
#' @param parent character. The name of the enclosing directory. Directory
#'   picker will open when unspecified (or NULL).
#' @param demo logical. `TRUE` で練習用の大きめのデモ（39 ゼミ・300 人、Moodle 形式の
#'   ダウンロードを含む）を展開する。`FALSE` なら小さなサンプル。
#'
#' @return Invisibly returns the path to the project directory.
#' @export
#'
prep <- function(dir = format(Sys.Date(), "matching%y"), parent = NULL, demo = FALSE) {

  if (is.null(parent)) {
    parent <- choose_dir()
  }

  if (is.null(parent) || is.na(parent)) {
    stop("parent is not specified.")
  }

  parent <- normalizePath(parent, winslash = "/")
  to <- file.path(parent, dir)

  if (dir.exists(to)) {
    stop("Target directory already exists: ", to)
  }

  tdir <- tempfile(pattern = "dir")
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  file.copy(pkg_file("project"), tdir, recursive = TRUE)
  file.rename(file.path(tdir, "project", "omuecon1a_Rproj"),
              file.path(tdir, "project", xfun::with_ext(dir, "Rproj")))
  # R CMD build は .Rprofile を必ず捨てるので、雛形には別の名前で置いてある
  file.rename(file.path(tdir, "project", "omuecon1a_Rprofile"),
              file.path(tdir, "project", ".Rprofile"))

  yml <- whisker::whisker.render(
    readLines(pkg_file("project", "project.yml")),
    list(project_dir = to)
  )
  if (demo) {
    add_demo_data(file.path(tdir, "project"))
    yml <- sub('"student-files": legacy', '"student-files": worksheet', yml, fixed = TRUE)
  }
  writeLines(yml, con = file.path(tdir, "project", "project.yml"))

  file.rename(file.path(tdir, "project"), file.path(tdir, dir))

  file.copy(file.path(tdir, dir), parent, recursive = TRUE)

  message("Created sample project in \n", "  ", to)
  invisible(to)
}


# 練習用デモ (inst/demo-data/) をプロジェクトの骨組みに重ねる。
# 学生ファイルは Moodle からダウンロードした形で Moodle/ に置き、Students/ は空にする
# （Step1 の取り込みで埋める）。パッケージ内のファイル名は ASCII なので、ここで
# Moodle 形式の名前にする（data-raw/make_demo.R の filenames.csv）。
add_demo_data <- function(proj) {
  for (sub in c("Admin", "Faculty", "Students")) {
    unlink(list.files(file.path(proj, sub), full.names = TRUE))
  }
  for (sub in c("Admin", "Faculty")) {
    file.copy(list.files(pkg_file("demo-data", sub), full.names = TRUE), file.path(proj, sub))
  }

  rounds <- c(round1 = "1回目", round2 = "再提出")
  for (r in names(rounds)) {
    src <- pkg_file("demo-data", "moodle", r)
    dest <- file.path(proj, "Moodle", rounds[[r]])
    dir.create(file.path(dest, "提出ファイル"), recursive = TRUE)
    file.copy(file.path(src, "worksheet.csv"), file.path(dest, "評定ワークシート.csv"))
    names_map <- utils::read.csv(file.path(src, "filenames.csv"), fileEncoding = "UTF-8")
    file.copy(file.path(src, "files", names_map$file),
              file.path(dest, "提出ファイル", names_map$moodle_name))
  }
  invisible(proj)
}
