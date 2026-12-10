# 効用行列を組み立てる: st はゼミ x 学生、fc は学生 x ゼミ
mk_util <- function(st, fc, seminars, students) {
  list(
    Student = matrix(st, length(seminars), dimnames = list(seminars, students)),
    Faculty = matrix(fc, length(students), dimnames = list(students, seminars))
  )
}


# matchingR と比べるための、素朴な学生最適 DA（受け入れ保留方式）。
# st はゼミ x 学生、fc は学生 x ゼミの効用。値が大きいほど好ましい。
# 学生は効用の高いゼミから順に応募し、ゼミは定員を超えたら評価の低い学生を断る。
# 効用が -Inf のゼミには応募しない。戻り値は学生ごとの配属ゼミの番号（決まらなければ NA）。
ref_da <- function(st, fc, slots) {
  n_st <- ncol(st)
  order_of <- lapply(seq_len(n_st), function(j) order(st[, j], decreasing = TRUE))
  next_pick <- rep(1L, n_st)
  match <- rep(NA_integer_, n_st)
  free <- seq_len(n_st)

  while (length(free) > 0) {
    j <- free[1]
    free <- free[-1]
    if (next_pick[j] > nrow(st)) next
    s <- order_of[[j]][next_pick[j]]
    next_pick[j] <- next_pick[j] + 1L
    if (st[s, j] == -Inf) next
    match[j] <- s

    held <- which(match == s)
    if (length(held) > slots[s]) {
      worst <- held[which.min(fc[held, s])]
      match[worst] <- NA_integer_
      free <- c(free, worst)
    }
  }
  match
}


# matching_compute() と同じ 2 段階の手順を ref_da() で組んだもの。
# 戻り値はゼミ名のベクトル（学生の順）。
ref_two_stage <- function(util, slots) {
  st <- util$Student
  fc <- util$Faculty
  ranked <- round(st) > 0

  # 1 段階目: 順位を書いたゼミだけに応募する（書いていないゼミは効用を -Inf にする）
  st1 <- ifelse(ranked, st, -Inf)
  m1 <- ref_da(st1, fc, slots)

  left <- which(is.na(m1))
  if (length(left) > 0) {
    count1 <- tabulate(m1[!is.na(m1)], nbins = nrow(st))
    cap2 <- pmax(slots - count1 - 1L, 0L)
    open <- which(cap2 > 0)
    m2 <- ref_da(st[open, left, drop = FALSE], fc[left, open, drop = FALSE], cap2[open])
    m1[left] <- open[m2]
  }
  rownames(st)[m1]
}


# 順位を書いたゼミが 0〜k 個の学生をランダムに作る
random_util <- function(n_sem, n_st, max_ranked = 3) {
  seminars <- paste0("S", seq_len(n_sem))
  students <- paste0("t", seq_len(n_st))
  st <- matrix(stats::runif(n_sem * n_st, -0.01, 0.01), n_sem,
               dimnames = list(seminars, students))
  for (j in seq_len(n_st)) {
    k <- sample(0:max_ranked, 1)
    if (k > 0) {
      picked <- sample(n_sem, k)
      st[picked, j] <- st[picked, j] + (100 - seq_len(k))
    }
  }
  fc <- matrix(stats::runif(n_sem * n_st, 0, 100), n_st,
               dimnames = list(students, seminars))
  list(Student = st, Faculty = fc)
}


# 練習用デモのプロジェクトを作り、Moodle 形式の提出物を取り込んだ状態にする
demo_project <- function() {
  parent <- tempfile("demo-")
  dir.create(parent)
  to <- suppressMessages(prep("demo", parent = parent, demo = TRUE))
  m <- file.path(to, "Moodle")
  rv <- list(
    `students-dir` = file.path(to, "Students"),
    `worksheet-1` = list.files(file.path(m, "1回目"), pattern = "\\.csv$", full.names = TRUE),
    `submissions-1` = file.path(m, "1回目", "提出ファイル"),
    `worksheet-2` = list.files(file.path(m, "再提出"), pattern = "\\.csv$", full.names = TRUE),
    `submissions-2` = file.path(m, "再提出", "提出ファイル")
  )
  out <- run_worksheet_import(rv)
  stopifnot(is.null(out$problem))
  to
}
