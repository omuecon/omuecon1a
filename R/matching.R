read_student_excel <- function(f, faculty) {
  cols <- the$cols

  x <- readxl::read_excel(f, sheet = 1)
  # 全部空欄（論理型）や文字として入った数字（文字型）でも数値として読む
  x[[cols$student$rank]] <- parse_rank(x[[cols$student$rank]])

  f_prof_name <- faculty |> dplyr::pull(cols$admin$fcname)
  x_prof_name <- x |> dplyr::pull(cols$student$fcname)

  replacement <- list()
  replacement[[cols$student$rank]] <- 100
  x <- x |> tidyr::replace_na(replacement)
  y <- jitter(100 - x |> dplyr::pull(cols$student$rank), amount = 0.01)
  names(y) <- faculty[match(x_prof_name, f_prof_name), cols$admin$fcid, drop = TRUE]

  # 統一された順序に整列する
  y[faculty |> dplyr::pull(cols$admin$fcid)]
}


read_professor_excel <- function(f, students) {
  cols <- the$cols

  # 教員作成の Excel ファイルを1つ読む
  param <- readxl::read_excel(f,
    sheet = cols$seminar_meta$settings_sheet,
    range = cols$seminar_meta$settings_range
  )

  # チェック欄が空欄・非論理値のときは GPA 未使用として扱う（NA で落とさない）
  use_gpa <- isTRUE(as.logical(param[1, cols$seminar_meta$settings_check_col, drop = TRUE]))
  x <- readxl::read_excel(f, sheet = cols$seminar_meta$eval_sheet)

  # 文字として入った数字も数値として読む（使えない値は point_problem() で先に止める）
  x[[cols$seminar$point]] <- parse_rank(x[[cols$seminar$point]])

  # 評価が空欄の学生は 0 点とする。NA のまま matchingR に渡すと、空席に先に
  # 応募した NA の学生が誰にも押し出されなくなる（比較 `>` が常に偽になるため）
  x[[cols$seminar$point]] <- tidyr::replace_na(x[[cols$seminar$point]], 0)

  if (use_gpa) {
    x <- merge(x, students[, c(cols$admin$stid, cols$admin$gpa)],
      by.x = cols$seminar$stid, by.y = cols$admin$stid
    )
    x[, cols$seminar$point] <- x[, cols$seminar$point] + x[, cols$admin$gpa]
  }

  y <- jitter(x |> dplyr::pull(cols$seminar$point), amount = 0.005)
  names(y) <- x |> dplyr::pull(cols$seminar$stid)

  # 統一された順序に整列する
  y[students |> dplyr::pull(cols$admin$stid)]
}


#' 効用を計算する
#'
#' @param student_list path string. Admin-managed list of students and their GPA.
#' @param faculty_list path string. Admin-managed list of faculty.
#' @param dir_student path string. Directory for student preferences.
#' @param dir_faculty path string. Directory for faculty preferences.
#' @param nc integer. Length of registration ID.
#' @param seed integer. Used as a random seed.
#'
#' @return Returns matching results.
#' @export
#'
matching_utils <- function(
    student_list,
    faculty_list,
    dir_student,
    dir_faculty,
    nc = 8,
    seed = NULL) {
  set.seed(seed)
  cols <- the$cols

  # 学生側ファイルの読み込み
  student_data <- list()
  for (f in xlsx_files(dir_student, full.names = TRUE)) {
    # ファイル名「学籍番号.xlsx」から学籍番号を取得
    student_i <- substr(tools::file_path_sans_ext(basename(f)), start = 1, stop = nc)

    # Excel ファイルを読み込んでスコアに変換
    x <- read_student_excel(f, faculty_list)
    student_data[[student_i]] <- x
  }

  Student <- do.call(cbind, student_data)
  Student <- Student[faculty_list |> dplyr::pull(cols$admin$fcid), ]


  faculty_data <- list()
  for (f in xlsx_files(dir_faculty, full.names = TRUE)) {
    professor_id <- tools::file_path_sans_ext(basename(f))
    x <- read_professor_excel(f, student_list)
    faculty_data[[professor_id]] <- x
  }

  Faculty <- do.call(cbind, faculty_data)
  Faculty <- Faculty[colnames(Student), faculty_list |> dplyr::pull(cols$admin$fcid)]

  list(Student = Student, Faculty = Faculty)
}



#' マッチングを計算する
#'
#' 2 段階の学生最適 DA（`matchingR::galeShapley.collegeAdmissions()`）で配属を決める。
#'
#' 1. 学生は順位を書いたゼミ（`round(util$Student) > 0`）にだけ応募し、通常の定員で解く。
#' 2. 1 段階目で決まらなかった学生を、各ゼミ「空き - 1」を上限として解く。
#'    順位を書いていないゼミへの配属（ランダムなマッチ）が満席のゼミに入らない。
#'
#' 2 段階目で新たに乱数は引かない（効用は [matching_utils()] で決まっている）。
#' 詳細は devnote/2026-12-10-two-stage-matching-design.md。
#'
#' @param util list. [matching_utils()] の結果
#' @param slots integer vector. 各ゼミの定員（ゼミ一覧と同じ順）
#'
#' @return list. `match_table`（列 `Student`, `Seminar` の tibble）、
#'   `stage`（学籍番号を名前に持つ整数ベクトル。1 か 2）、
#'   `stage1` / `stage2`（matchingR の結果。2 段階目が不要なら `stage2` は NULL）
#' @export
#'
matching_compute <- function(util, slots) {
  st <- util$Student  # ゼミ x 学生
  fc <- util$Faculty  # 学生 x ゼミ
  seminars <- colnames(fc)
  students <- rownames(fc)
  n_sem <- length(seminars)
  n_st <- length(students)

  # 1 段階目: 応募しないことを表すダミーのゼミ（定員 = 学生数）を加える。
  # 学生側効用 0.5 は、順位を書いたゼミ（約 1 以上）より下、
  # 書いていないゼミ（約 0 ± 0.01）より上。
  stage1 <- matchingR::galeShapley.collegeAdmissions(
    studentUtils = rbind(st, .unassigned = 0.5),
    collegeUtils = cbind(fc, .unassigned = 0),
    slots = c(slots, n_st),
    studentOptimal = TRUE
  )
  assigned <- as.vector(stage1$matched.students)
  left <- which(assigned == n_sem + 1)

  seminar <- seminars[assigned]  # ダミーは NA になる
  stage <- stats::setNames(rep(1L, n_st), students)
  stage2 <- NULL

  if (length(left) > 0) {
    count1 <- tabulate(assigned[assigned <= n_sem], nbins = n_sem)
    cap2 <- pmax(slots - count1 - 1, 0)
    if (length(left) > sum(cap2)) {
      stop(
        "2 段階目の空きが足りません: 順位を書いたゼミで決まらなかった学生 ",
        length(left), " 人に対し、満席にしないで受け入れられる枠は ",
        sum(cap2), " です。定員を見直してください。",
        call. = FALSE
      )
    }
    open <- which(cap2 > 0)
    stage2 <- matchingR::galeShapley.collegeAdmissions(
      studentUtils = st[open, left, drop = FALSE],
      collegeUtils = fc[left, open, drop = FALSE],
      slots = cap2[open],
      studentOptimal = TRUE
    )
    seminar[left] <- seminars[open][as.vector(stage2$matched.students)]
    stage[left] <- 2L
  }

  list(
    match_table = tibble::tibble(Student = students, Seminar = seminar),
    stage = stage,
    stage1 = stage1,
    stage2 = stage2
  )
}


#' マッチングの結果が満たすべき条件を確かめる
#'
#' DA と 2 段階の手順が正しく動けば必ず成り立つ条件を、全員について確かめる。
#'
#' 1. 全員がちょうど 1 つのゼミに入っている
#' 2. どのゼミも定員を超えていない
#' 3. 学生がいまの配属より上の順位を書いたゼミは満席で、そこに入った全員の教員側評価が
#'    その学生より高い（1 段階目に不安定な組がない）
#' 4. 順位を書いていないゼミへの配属（ランダムなマッチ）が、満席のゼミにない
#'
#' 「順位を書いた」の判定は [matching_compute()] と同じく `round(util$Student) > 0`。
#'
#' @param util list. [matching_utils()] の結果
#' @param match_table data.frame. 列 `Student`, `Seminar`
#' @param slots integer vector. 各ゼミの定員（`colnames(util$Faculty)` と同じ順）
#'
#' @return 条件が成り立てば NULL、成り立たなければ違反を並べた文字列
#' @noRd
matching_problem <- function(util, match_table, slots) {
  st <- util$Student  # ゼミ x 学生
  fc <- util$Faculty  # 学生 x ゼミ
  seminars <- colnames(fc)
  students <- colnames(st)
  ranked <- round(st) > 0
  names(slots) <- seminars

  seminar_of <- stats::setNames(match_table$Seminar, match_table$Student)
  n_rows <- table(factor(match_table$Student, levels = students))
  unplaced <- students[n_rows != 1 | is.na(seminar_of[students]) |
                         !(seminar_of[students] %in% seminars)]

  count <- table(factor(match_table$Seminar, levels = seminars))
  over <- seminars[count > slots]
  full <- seminars[count >= slots]

  blocking <- character(0)
  random_full <- character(0)
  for (j in setdiff(students, unplaced)) {
    m <- seminar_of[[j]]
    better <- seminars[ranked[, j] & st[, j] > st[m, j]]
    for (c in better) {
      members <- names(seminar_of)[seminar_of == c & !is.na(seminar_of)]
      if (!(c %in% full) || any(fc[members, c] < fc[j, c])) {
        blocking <- c(blocking, paste0(j, " / ", c))
      }
    }
    if (!ranked[m, j] && m %in% full) {
      random_full <- c(random_full, paste0(j, " / ", m))
    }
  }

  show <- function(x) {
    more <- if (length(x) > 10) paste0(" ほか ", length(x) - 10, " 件") else ""
    paste0(paste(utils::head(x, 10), collapse = ", "), more)
  }
  problems <- c(
    if (length(unplaced) > 0)
      paste0("配属がちょうど 1 つでない学生: ", show(unplaced)),
    if (length(over) > 0)
      paste0("定員を超えたゼミ: ", show(over)),
    if (length(blocking) > 0)
      paste0("順位を書いたゼミに入れるはずの学生 (学生 / ゼミ): ", show(blocking)),
    if (length(random_full) > 0)
      paste0("順位を書いていないのに満席のゼミに入った学生 (学生 / ゼミ): ", show(random_full))
  )
  if (length(problems) == 0) {
    return(NULL)
  }
  paste0(
    "マッチングの結果が、満たすべき条件を満たしていません。アプリの不具合の可能性があるため、",
    "結果は保存していません。",
    paste0(" ", problems, "。", collapse = "")
  )
}


matching_stat <- function(util, result) {

}
