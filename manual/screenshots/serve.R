# 操作マニュアルのスクリーンショット用に、デモのプロジェクトでアプリを起動する。
# 使い方: Rscript manual/screenshots/serve.R <プロジェクト名> <ポート>
# 標準出力に「READY <プロジェクトの親フォルダ>」を出してから待ち受ける。
args <- commandArgs(trailingOnly = TRUE)
name <- if (length(args) >= 1) args[[1]] else "matching26"
port <- if (length(args) >= 2) as.integer(args[[2]]) else 7654L

repo <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))), "..", ".."))
suppressMessages(pkgload::load_all(repo, quiet = TRUE))

parent <- file.path(tempdir(), "manual-shots")
dir.create(parent, showWarnings = FALSE)
unlink(file.path(parent, name), recursive = TRUE)
to <- suppressMessages(prep(name, parent = parent, demo = TRUE))
setwd(to)

# フォルダ選択ダイアログに実際のホームフォルダを写さないよう、起点をダミーにする
fake_home <- file.path(parent, "home")
for (d in c("Desktop", "Documents", "Downloads")) {
  dir.create(file.path(fake_home, d), recursive = TRUE, showWarnings = FALSE)
}
utils::assignInNamespace("default_roots", function() c(home = fake_home), "omuecon1a")

cat("READY", normalizePath(parent), "\n")
flush(stdout())
shiny::runApp(up(), port = port, launch.browser = FALSE, quiet = TRUE)
