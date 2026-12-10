# 練習用デモデータ (inst/demo-data/) を作る。
# 設計: devnote/2026-12-10-demo-data-design.md
#
# 実行: リポジトリのルートで Rscript data-raw/make_demo.R
# writexl が必要（DESCRIPTION の Suggests）。乱数は固定なので、何度流しても同じものができる。
#
# パッケージ内のファイル名は ASCII に限る（日本語のファイル名は Windows でのインストールを
# 壊しうる）。Moodle 形式の日本語のファイル名は filenames.csv に書き、prep(demo = TRUE) が
# プロジェクトを作るときにその名前でコピーする。

set.seed(20261210)

out <- "inst/demo-data"
unlink(out, recursive = TRUE)
dir.create(file.path(out, "Admin"), recursive = TRUE)
dir.create(file.path(out, "Faculty"))

n_sem <- 40
n_st <- 300
cancelled <- n_sem  # 締切直後に不開講になったゼミ

# ゼミ一覧（不開講のゼミを除く 39）----
sem_id <- sprintf("PROF%02d", seq_len(n_sem))
sem_name <- sprintf("教員%02d", seq_len(n_sem))
faculty <- data.frame(
  ID = sem_id, `教員名` = sem_name, `授業コード` = sprintf("S1A%02d", seq_len(n_sem)),
  check.names = FALSE
)
writexl::write_xlsx(faculty[-cancelled, ], file.path(out, "Admin", "faculty.xlsx"))

# 学生一覧 ----
st_id <- sprintf("DM26%04d", seq_len(n_st))
st_name <- sprintf("学生%03d", seq_len(n_st))
gpa <- round(pmin(4, pmax(0.5, rnorm(n_st, 2.6, 0.6))), 2)
students <- data.frame(ID = st_id, `氏名` = st_name, GPA = gpa, check.names = FALSE)
writexl::write_xlsx(students, file.path(out, "Admin", "students.xlsx"))

# 学生の希望（1 回目）----
# 人気に偏りをつけ、満席のゼミと 2 段階目の配属が起きるようにする
popularity <- sample((seq_len(n_sem))^-0.9)
pick_ranks <- function(pool, w) {
  k <- if (runif(1) < 0.03) 0L else sample(3:8, 1)
  r <- rep(NA_integer_, n_sem)
  if (k > 0) r[sample(pool, k, prob = w[pool])] <- seq_len(k)
  r
}
ranks1 <- t(vapply(seq_len(n_st), function(i) pick_ranks(seq_len(n_sem), popularity),
                   integer(n_sem)))

# 再提出: 不開講ゼミに順位を付けていた学生の約 7 割が、そのゼミを除いて出し直す
had_cancelled <- which(!is.na(ranks1[, cancelled]))
resub <- sort(sample(had_cancelled, round(length(had_cancelled) * 0.7)))
ranks2 <- t(vapply(resub, function(i) pick_ranks(seq_len(n_sem - 1), popularity),
                   integer(n_sem)))

student_sheet <- function(r, seminars) {
  data.frame(`教員名` = sem_name[seminars], `希望順位` = r[seminars],
             `メモ` = NA_character_, check.names = FALSE)
}

# 評定ワークシートと提出ファイル ----
worksheet <- function(participant, submitted) {
  data.frame(
    ID = paste0("参加者", participant),
    `フルネーム` = st_name,
    `IDナンバ` = st_id,
    `メールアドレス` = paste0(tolower(st_id), "@st.example.ac.jp"),
    `ステータス` = ifelse(submitted, "提出済み", "提出なし"),
    `評点` = NA, `最大評点` = 100, `評点変更可` = "はい",
    `最終更新日時 (提出)` = ifelse(submitted, "2026年 12月 1日(月曜日) 12:00", "-"),
    `最終更新日時 (評定)` = "-",
    `フィードバックコメント` = NA,
    check.names = FALSE
  )
}
user_file_names <- c("希望調査.xlsx", "ゼミ希望.xlsx", "専門演習希望調査票.xlsx",
                     "希望票_提出.xlsx", "Book1.xlsx")

write_round <- function(dir, ranks, who, seminars) {
  dir.create(file.path(dir, "files"), recursive = TRUE)
  participant <- sample(10000:99999, n_st)
  submitted <- seq_len(n_st) %in% who
  readr::write_excel_csv(worksheet(participant, submitted), file.path(dir, "worksheet.csv"),
                         na = "")
  moodle_name <- paste0(st_name[who], "_", participant[who], "_assignsubmission_file_",
                        sample(user_file_names, length(who), replace = TRUE))
  for (j in seq_along(who)) {
    writexl::write_xlsx(student_sheet(ranks[j, ], seminars),
                        file.path(dir, "files", paste0(participant[who[j]], ".xlsx")))
  }
  write.csv(data.frame(file = paste0(participant[who], ".xlsx"), moodle_name = moodle_name),
            file.path(dir, "filenames.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}
write_round(file.path(out, "moodle", "round1"), ranks1, seq_len(n_st), seq_len(n_sem))
write_round(file.path(out, "moodle", "round2"), ranks2, resub, seq_len(n_sem - 1))

# 教員の評価表（開講する 39 ゼミ）----
# 自分のゼミに順位を付けた学生（1 回目・再提出のどちらか）に評価を付け、ほかは空欄
final_ranks <- ranks1
final_ranks[resub, ] <- ranks2
for (j in seq_len(n_sem)[-cancelled]) {
  applied <- !is.na(final_ranks[, j]) | !is.na(ranks1[, j])
  score <- ifelse(applied, sample(40:95, n_st, replace = TRUE), NA)
  use_gpa <- runif(1) < 0.5
  # アプリは「設定」シートの B2:C3 を読む（1 行目は見出しなしの空行にする）
  settings <- data.frame(
    c(NA, NA),
    c("設定項目", "GPAを加算"),
    c("チェック", if (use_gpa) "TRUE" else "FALSE"),
    c(NA, "入力いただいた評価に対して、自動的にGPA を加えます。")
  )
  names(settings) <- c(" ", "  ", "   ", "    ")
  writexl::write_xlsx(
    list(
      `設定` = settings,
      `評価` = data.frame(ID = st_id, `氏名` = st_name, `評価` = score, `メモ` = NA_character_,
                        check.names = FALSE)
    ),
    file.path(out, "Faculty", paste0(sem_id[j], ".xlsx")),
    col_names = TRUE
  )
}

# 変更希望一覧（Step3）: 人気の低いゼミへの移動を数件 + 他学部からの 1 名 ----
quiet <- order(popularity)[1:5]
quiet <- quiet[quiet != cancelled][1:4]
movers <- sample(st_id, 4)
change <- data.frame(
  Student = c(movers, "DM269001"),
  Seminar = c(sem_id[quiet], sem_id[quiet[1]]),
  Name = c(rep(NA, 4), "[他] 他学部生"),
  check.names = FALSE
)
writexl::write_xlsx(change, file.path(out, "Admin", "change.xlsx"))

# 進級判定（Step4）: アプリは「進級区分」が 2 の学生に * を付け、履修登録と空き枠から除く
# （inst/config.yml の gakuen: code）。数人だけ 2、ほかは 1 ----
all_id <- c(st_id, "DM269001")
code <- rep(1L, length(all_id))
code[sample(n_st, 6)] <- 2L
gakuen <- data.frame(`学籍番号` = all_id, `進級区分` = code, `進級見込区分` = code,
                     check.names = FALSE)
writexl::write_xlsx(gakuen, file.path(out, "Admin", "gakuen.xlsx"))

message("wrote ", out, ": ", n_st, " students, ", n_sem - 1, " seminars, ",
        length(resub), " resubmissions")
