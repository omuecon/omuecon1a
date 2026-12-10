action_ui_checklist <- function(id) {
  ns <- NS(id)

  checkboxGroupInput(
    ns("check"),
    NULL,
    choices = the$checklist[[id]],
    width = "100%"
  )
}

action_ui_button <- function(id, face) {
  ns <- NS(id)
  actionButton(ns("btn"), face, width = "100%")
}

action_ui_rdsfile <- function(id, step) {
  ns <- NS(id)
  tagList(
    p(paste0("Step ", step, " の自動生成ファイル")),
    choose_file_ui(
      ns("rds"), "選択",
      paste0("Step ", step, " の結果データ (step", step, ".rds)"),
      # stepN.rds はこのアプリが Step N 実行時に生成する出力なので、
      # 起動直後に存在しないのは正常。警告は出さない。
      value = path_exists(the$cfg[[paste0("step", step, ".rds")]], warn = FALSE)
    )
  )
}


action_server <- function(id, fun, rv) {
  ns <- NS(id)
  checklist <- the$checklist[[id]]

  moduleServer(id, function(input, output, session) {

    observe({
      updateActionButton(session,
        "btn",
        disabled = !(n_checked(input$check) == length(checklist))
      )
    }) |>
      bindEvent(input$check, ignoreNULL = FALSE)

    observe({
      validate(
        need(
          n_checked(input$check) == length(checklist),
          "All items must be checked."
        ),
      )
      # 想定外のエラーでアプリごと止まらないよう、内容を表示して失敗扱いにする
      rds <- tryCatch(
        fun(rv, input, output, session),
        error = function(e) {
          alert_problem(conditionMessage(e))
          NULL
        }
      )

      if (is.null(rds)) {
        showNotification("失敗しました。", type = "error", duration = 3)
      } else {
        updateTextInput(inputId = "rds-txt", value = rds)
        notification <-
          showNotification("完了しました。", type = "message", duration = 3)
      }
    }) |>
      bindEvent(input$btn)
  })
}
