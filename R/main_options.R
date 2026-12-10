option_ui <- function() {
  nav_panel(
    icon("gear"),
    id = "options-panel",
    page_fixed(
      div_(
        fill = FALSE,
        h5("Moodle Templates"),
        p("初回用"),
        choose_file_ui("step2-template", "選択",
          msg = "【初回】Moodle公開用テンプレート",
          value = the$cfg[["step2-template"]] %||% "step2_template.Rmd"
        ),
        p("更新版"),
        choose_file_ui("step3-template", "選択",
          msg = "【更新】Moodle公開用テンプレート",
          value = the$cfg[["step3-template"]] %||% "step3_template.Rmd"
        ),
        p("確定版"),
        choose_file_ui("step4-template", "選択",
          msg = "【確定】Moodle公開用テンプレート",
          value = the$cfg[["step4-template"]] %||% "step4_template.Rmd"
        )
      ),
      div_(
        fill = FALSE,
        h5("Advanced"),
        textInput("random-seed", label = "乱数シード",
                  value = the$cfg[["random-seed"]] %||% 12345, width = "100%"),
        textInput("digits", label = "学番桁数",
                  value = the$cfg$digits %||% 8, width = "100%")
      ),
      div_(
        fill = FALSE,
        h5("Danger"),
        actionButton("reset-indexeddb",
          label = "Reset IndexedDB",
          width = "90%", class = "btn-danger"
        )
      )
    )
  )
}

options_server <- function(rv, input, output, session) {
  observe({
    shinyalert::shinyalert(
      title = "Caution!",
      text = "ブラウザに保存された設定情報が削除されます。ファイルは削除されません。",
      size = "s",
      type = "warning",
      showConfirmButton = TRUE,
      showCancelButton = TRUE,
      confirmButtonText = "Yes",
      confirmButtonCol = "#AEDEF4",
      cancelButtonText = "No",
      callbackR = function(x) {
        if (x) {
          shinyStorePlus::clearStore(appId = appid(), session)
        }
      }
    )
  }) |>
    bindEvent(input[["reset-indexeddb"]])

  observe({
    shinyalert::shinyalert(
      title = "設定の保存",
      text = paste0("画面の設定（フォルダ、ファイル、定員、オプション）を ",
                    the$cfg_path, " に保存します。"),
      size = "s",
      showCancelButton = TRUE,
      confirmButtonText = "保存する",
      cancelButtonText = "やめる",
      callbackR = function(x) {
        if (!isTRUE(x)) return()
        tryCatch({
          save_config(the$cfg_path, config_values(rv, input))
          showNotification("project.yml に保存しました。", type = "message")
        }, error = function(e) alert_problem(conditionMessage(e)))
      }
    )
  }) |>
    bindEvent(input[["save-config"]])

  observe(rv[["slots"]] <- as.integer(input$slots))
  observe(rv[["digits"]] <- as.integer(input$digits))
  observe(rv[["random-seed"]] <- as.integer(input[["random-seed"]]))

  # Options
  choose_file_server("step2-template", rv, "root-dir", filetype = "Rmd")
  choose_file_server("step3-template", rv, "root-dir", filetype = "Rmd")
  choose_file_server("step4-template", rv, "root-dir", filetype = "Rmd")
}
