## 1. データ収集 ----

step1_ui <- function() {
  ns <- NS("step1")

  nav_panel("1. データ", value = "step1", page_fixed(
    div_(
      h5("事務管理データ"),
      p("ゼミ一覧"),
      choose_file_ui("faculty-list", "選択", "ゼミ一覧のファイルを選んでください。",
                     value = path_exists(the$cfg[["faculty-list"]])),
      p("学生一覧"),
      choose_file_ui("students-list", "選択", "対象学生一覧のファイルを選んでください。",
                     value = path_exists(the$cfg[["students-list"]]))
    ),
    div_(
      h5("教員提出データ"),
      list_files_ui(
        "faculty-xlsx",
        buttons = actionButton(ns("faculty-verify"), "検証",
                               class = "btn-info", width = "100%")
      ),
      class = "submit-data"
    ),
    div_(
      h5("学生提出データ"),
      # Moodle の挙動が戻る可能性に備え、旧形式のリネームと切り替えられるようにする
      radioButtons(
        ns("student-format"), "提出ファイルの形式",
        choices = c("旧形式（ファイル名の先頭が学籍番号）" = "legacy",
                    "評定ワークシート（Moodle）" = "worksheet"),
        selected = the$cfg[["student-files"]] %||% "legacy",
        inline = TRUE
      ),
      conditionalPanel(
        "input['step1-student-format'] == 'worksheet'",
        p("1 回目"),
        choose_file_ui("worksheet-1", "選択", "1 回目の評定ワークシート (CSV)"),
        choose_dir_ui("submissions-1", "選択", "1 回目の提出ファイルのフォルダ（展開したもの）"),
        p("再提出（任意）"),
        choose_file_ui("worksheet-2", "選択", "再提出の評定ワークシート (CSV)"),
        choose_dir_ui("submissions-2", "選択", "再提出の提出ファイルのフォルダ（展開したもの）"),
        actionButton(ns("import-btn"), "取り込み",
                     class = "btn-info mb-2", width = "100%")
      ),
      list_files_ui(
        "students-xlsx",
        buttons =
          tagList(
            conditionalPanel(
              "input['step1-student-format'] == 'legacy'",
              actionButton(ns("rename-btn"), "リネーム",
                           class = "btn-info mb-1", width = "100%")
            ),
            actionButton(ns("students-verify"), "検証",
                         class = "btn-info", width = "100%"))
      ),
      class = "submit-data"
    )
  ))
}

step1_server <- function(id = "step1",  files) {
  moduleServer(id, function(input, output, session) {
    observe({
      req(rv[["students-dir"]])
      n <- rename_student_excel(rv[["students-dir"]], rv[["digits"]])

      showModal(
        modalDialog(
          paste("Files renamed: ", n),
          size = "l",
          title = "Message"
        )
      )

      files(xlsx_files(rv[["students-dir"]]))
    }) |>
      bindEvent(
        input[["rename-btn"]]
      )

    # 評定ワークシート形式の取り込み
    observe({
      out <- run_worksheet_import(rv)
      if (alert_problem(out$problem)) {
        return()
      }

      res <- out$result
      msg <- paste0(
        res$copied, " 件のファイルを学生ファイルのフォルダに取り込みました",
        "（うち再提出のファイル ", res$replaced, " 件）。"
      )
      extra <- if (length(res$extra) > 0) {
        p(paste0("今回の取り込みに含まれないファイルがフォルダにあります（消していません）: ",
                 paste(res$extra, collapse = ", ")))
      }
      showModal(modalDialog(p(msg), extra, size = "l", title = "Message"))

      files(xlsx_files(rv[["students-dir"]]))
    }) |>
      bindEvent(
        input[["import-btn"]]
      )

    observe({
      req(rv[["faculty-dir"]], rv[["students-list"]])

      students <- readxl::read_xlsx(rv[["students-list"]])
      files <- xlsx_files(rv[["faculty-dir"]], full.names = TRUE)

      msg <- list()
      count <- 0
      for (f in files) {
        count <- count + 1
        wrn <- tryCatch(verify_professor_excel(f, students),
                        warning = function(e) e)
        if (inherits(wrn, 'warning')) {
          msg[[count]] <- wrn$message
        }
      }

      if (length(msg) == 0) {
        showModal(
          modalDialog(
            "検証が完了しました。",
            size = "l"
          )
        )
      } else {
        showModal(
          modalDialog(
            !!!purrr::map(msg, p, class = "mb-0"),
            size = "xl",
            title = "Warnings"
          )
        )
      }

    }) |>
      bindEvent(
        input[["faculty-verify"]]
      )

    observe({
      req(rv[["students-dir"]], rv[["faculty-list"]])

      faculty <- readxl::read_xlsx(rv[["faculty-list"]])
      files <- xlsx_files(rv[["students-dir"]], full.names = TRUE)

      msg <- list()
      count <- 0
      for (f in files) {
        count <- count + 1
        wrn <- tryCatch(verify_student_excel(f, faculty),
                        warning = function(e) e)
        if (inherits(wrn, 'warning')) {
          msg[[count]] <- wrn$message
        }
      }

      if (length(msg) == 0) {
        showModal(
          modalDialog(
            "検証が完了しました。",
            size = "l"
          )
        )
      } else {
        showModal(
          modalDialog(
            !!!purrr::map(msg, p, class = "mb-0"),
            size = "xl",
            title = "Warnings"
          )
        )
      }

    }) |>
      bindEvent(
        input[["students-verify"]]
      )
  })
}
