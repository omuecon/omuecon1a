match_table <- function(util, result, students_xlsx, faculty_xlsx, slots) {
  cols <- the$cols
  df <- list()

  .seminar <- rlang::sym(cols$match$seminar)

  df$main <- result$match_table |>
    dplyr::left_join(
      students_xlsx,
      by = dplyr::join_by(!!cols$match$student == !!cols$admin$stid)
    ) |>
    dplyr::mutate(
      !!cols$main$stid_name := paste(
        last_n(.data[[cols$match$student]], 3),
        .data[[cols$admin$stname]]
      )
    ) |>
    dplyr::left_join(
      faculty_xlsx,
      by = dplyr::join_by(!!cols$match$seminar == !!cols$admin$fcid)
    ) |>
    dplyr::rename(
      !!cols$main$stname := cols$admin$stname,
      !!cols$main$fcname := cols$admin$fcname
    ) |>
    dplyr::group_by(!!.seminar) |>
    dplyr::mutate(!!cols$main$num := dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(-!!cols$admin$gpa)

  # 空き枠は配属表から数える（matchingR の戻り値の形に依存しない）
  df$notfull <- notfull_table(df$main, faculty_xlsx, slots) |>
    dplyr::filter(.data[[cols$notfull$openslots]] > 0)

  df$display <-
    df$main |>
    dplyr::select(
      !!cols$moodle$stid := !!cols$match$student,
      !!cols$moodle$seminar := !!cols$main$fcname
    )

  df
}


# 配属数と定員（slots: ゼミ一覧と同じ順のゼミ別ベクトル）から空きゼミ一覧を作る。空きなし・定員超過のゼミも含めた
# 全ゼミ分を返し、公表用の絞り込み (空き枠 > 0) は呼び出し側で行う。
# ゼミ一覧との突合は ID のみで行い、教員名は現在のゼミ一覧の値を使う
# （ステップ間で教員名を修正しても対応が外れないようにするため）。
notfull_table <- function(main, faculty_xlsx, slots, exclude_starred = FALSE) {
  cols <- the$cols
  .num_matched <- "num_matched"

  if (exclude_starred) {
    main <- main |>
      dplyr::filter(!startsWith(.data[[cols$match$student]], "*"))
  }

  main |>
    dplyr::group_by(.data[[cols$match$seminar]]) |>
    dplyr::summarize(!!.num_matched := dplyr::n(), .groups = "drop") |>
    dplyr::right_join(
      faculty_xlsx,
      dplyr::join_by(!!cols$match$seminar == !!cols$admin$fcid)
    ) |>
    dplyr::arrange(match(.data[[cols$match$seminar]],
                         faculty_xlsx |> dplyr::pull(!!cols$admin$fcid))) |>
    dplyr::mutate(
      !!cols$notfull$openslots :=
        slots - dplyr::coalesce(.data[[.num_matched]], 0L)
    ) |>
    dplyr::select(!!cols$notfull$seminar := !!cols$admin$fcname,
                  !!cols$notfull$openslots)
}


wide_table <- function(df, faculty_xlsx, slots) {
  cols <- the$cols
  main <- df$main

  ## 通番列を作成（最大定員と実際の配属数の大きい方まで）
  n_rows <- max(slots, main[[cols$main$num]])
  wide_id <- tibble::tibble(!!cols$wide$num := seq_len(n_rows))

  ## 教員ごとに列を作成、中身は空
  for (prof in faculty_xlsx[[cols$admin$fcname]]) {
    wide_id[prof] <- ""
  }

  ## 学生名入りと学生名抜きの2パターン作成する
  wide_name <- wide_id

  ## 各教員ごとのマッチ結果で空欄を埋めていく
  for (prof in faculty_xlsx[[cols$admin$fcname]]) {
    matched_students <-
      main |>
      dplyr::filter(.data[[cols$main$fcname]] == prof)

    st_names <-
      matched_students |>
      dplyr::pull(cols$main$stid_name)

    st_id <-
      matched_students |>
      dplyr::pull(cols$match$student)

    wide_name[seq_along(st_names), prof] <- st_names
    wide_id[seq_along(st_id), prof] <- st_id
  }

  list(name = wide_name, id = wide_id)
}


# 配属表 (result$match_table) に、学生がそのゼミに書いた希望順位 rank と、
# 教員側の評価 score を足す。
# 2 段階目の配属は順位を書いていないゼミなので、希望順位は NA。
# 評価は GPA 加算ありならその和で、同点を分ける小さな乱数が付いたまま。
placements <- function(util, result) {
  cols <- the$cols
  mt <- result$match_table
  student <- mt[[cols$match$student]]
  seminar <- mt[[cols$match$seminar]]

  rank <- as.integer(100 - round(util$Student[cbind(seminar, student)]))
  rank[result$stage[student] == 2L] <- NA

  mt$rank <- rank
  mt$score <- util$Faculty[cbind(student, seminar)]
  mt
}


# 1次_チェック_マッチスコア表.csv の表。ゼミ一覧の順、ゼミの中は教員側評価の高い順
# （同点を分けた乱数込みの順）。
score_table <- function(util, result, faculty_xlsx) {
  cols <- the$cols
  p <- placements(util, result)
  p <- p[order(match(p[[cols$match$seminar]], faculty_xlsx[[cols$admin$fcid]]),
               -p$score), ]
  tibble::tibble(
    !!cols$score$fcid := p[[cols$match$seminar]],
    !!cols$score$stid := p[[cols$match$student]],
    !!cols$score$rank := p$rank,
    !!cols$score$point := round(p$score, 2) + 0  # -0 を 0 にする
  )
}


eyeballing <- function(util) {
  util_st_rounded <- 100 - round(util$Student)
  utils::write.csv(
    util_st_rounded,
    file = file.path(rv[["results-dir"]], get_report(2, "stutil"))
  )

  utils::write.csv(
    round(util$Faculty, 2),
    file = file.path(rv[["results-dir"]], get_report(2, "fcutil"))
  )
}


moodle_page <- function(df, outdir, step, template_file = NULL) {
  cols <- the$cols

  if (file.exists(template_file)) {
    template <- readLines(template_file)
  } else {
    template <- readLines(pkg_file("template", template_file))
  }

  # 氏名を含む中間ファイルをローカルの一時フォルダに書かないよう、
  # 出力先フォルダの配下に一時フォルダを作る
  dir.create(tdir <- tempfile(pattern = ".tmp-", tmpdir = outdir))
  on.exit(unlink(tdir, recursive = TRUE), add = TRUE)

  display <- if (step == 4) {
    df$display |>
      dplyr::filter(!startsWith(.data[[cols$moodle$stid]], "*"))
  } else {
    df$display
  }

  rendered <- whisker::whisker.render(
    template,
    data = list(
      result = paste(knitr::kable(display), collapse = "\n"),
      not_full = paste(knitr::kable(df$notfull), collapse = "\n")
    )
  )
  writeLines(rendered, file.path(tdir, get_report(step, "moodle")))

  juicedown::convert(file.path(tdir, get_report(step, "moodle")),
    dir = outdir, clip = FALSE
  )
}



statistics <- function(util, result) {
  cols <- the$cols
  util_st_rounded <- 100 - round(util$Student)

  # 順位を書いていないゼミへの配属は 50 とする（100 ではグラフに大きすぎる）
  match_stat <- placements(util, result) |>
    dplyr::mutate(!!cols$stat$rank := dplyr::coalesce(.data$rank, 50L)) |>
    dplyr::select(-"rank", -"score")

  # いくつのゼミに順位付けしたか？
  num_ranked_profs <-
    tibble::as_tibble(colSums(util_st_rounded < 100),
      rownames = cols$match$student
    ) |>
    dplyr::rename(!!cols$stat$numranked := "value")

  match_stat <-
    match_stat |>
    dplyr::left_join(num_ranked_profs, by = cols$match$student)

  ## =============================================================================
  ## 【統計情報】チェック_配属ゼミ希望順位.csv
  ## =============================================================================

  readr::write_excel_csv(
    match_stat,
    file = file.path(rv[["results-dir"]], get_report(2, "numranked"))
  )

  ## =============================================================================
  ## 【統計情報】step2_チェック_配属ゼミ希望順位.png
  ## =============================================================================
  .rank <- rlang::sym(cols$stat$rank)
  p <- ggplot2::ggplot(match_stat, ggplot2::aes(x = !!.rank)) +
    ggplot2::geom_bar(fill = "skyblue") +
    ggplot2::theme_linedraw()
  ggplot2::ggsave(file.path(rv[["results-dir"]], get_report(2, "numranked-graph")),
    p,
    dpi = 300, width = 800, height = 480, units = "px"
  )

  ## =============================================================================
  ## 【統計情報】マッチ順位on順位付けの数.png
  ## =============================================================================

  .numranked <- rlang::sym(cols$stat$numranked)
  q <- ggplot2::ggplot(match_stat, ggplot2::aes(x = !!.numranked, y = !!.rank)) +
    ggplot2::geom_jitter(width = 0.05, height = 0.05, size = 3, alpha = 0.4) +
    ggplot2::xlab("Number of seminars ranked") +
    ggplot2::ylab("Ranking given to \nassigned seminar") +
    ggplot2::scale_x_continuous(breaks = integer_breaks()) +
    ggplot2::scale_y_reverse(breaks = integer_breaks()) +
    ggplot2::theme_linedraw()

  ggplot2::ggsave(
    file.path(
      rv[["results-dir"]],
      get_report(2, "numranked-vs-ranked-graph")
    ),
    q,
    dpi = 300, width = 800, height = 600, units = "px"
  )
}
