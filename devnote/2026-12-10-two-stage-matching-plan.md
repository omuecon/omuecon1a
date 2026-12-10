# 2 段階マッチング 実装計画

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** 学生の希望順位を検証したうえで、Step2 のマッチングを 2 段階にし、満席ゼミにランダムなマッチが残らないようにする。使ったシードを結果フォルダに記録する。

**Architecture:** `matching_compute()`（`R/matching.R`）の中身だけを 2 回の `matchingR::galeShapley.collegeAdmissions()` に置き換える。戻り値の `match_table` の形は変えず、段階は `result$stage` に別に持つ。空きゼミ一覧は配属表から数える `notfull_table()` に寄せる。

**Tech Stack:** R, matchingR 2.0.0, dplyr, testthat 3e

**Spec:** `devnote/2026-12-10-two-stage-matching-design.md`

## Global Constraints

- 「順位を書いた」の判定は `round(util$Student) > 0`（`util$Student` はゼミ × 学生）
- 1 段階目のダミーのゼミ: 学生側効用 `0.5`、教員側効用 `0`、定員 = 学生数
- 2 段階目の各ゼミの上限: `pmax(slots - 1 段階目の配属数 - 1, 0)`。上限 0 のゼミは行列から除く
- 2 段階目で新たに乱数を引かない
- `match_table` の列は `Student`, `Seminar` のまま（公表・チェック用 CSV の形を変えない）
- テスト実行: `Rscript -e 'testthat::test_local(reporter="summary")'`

## Review Focus

1. どのゼミにも順位を書いていない学生 → 全員 2 段階目に回り、配属される（Task 2 のテスト）
2. 1 段階目で全員決まる（あぶれ 0 人）→ 2 段階目を呼ばずに返る（Task 2 のテスト）
3. 2 段階目の対象が学生 1 人・ゼミ 1 つ → 行列が落ちない（`drop = FALSE`、Task 2 のテスト）
4. 新しい step2.rds を読む Step3/4 → 出力 CSV の列が変わらない（Task 3 の通し確認）
5. 2 段階目の上限不足 → 何も書かずに止まり、理由が画面に出る（Task 2 のテスト + Task 3 の通し確認）

---

### Task 1: 学生の希望順位の検証

**Files:**
- Modify: `R/preprocess.R`（`rank_problem()` を追加、`verify_student_excel()` から呼ぶ）
- Modify: `R/main_step2.R`（`matching_utils()` の前に全学生ファイルを検査）
- Test: `tests/testthat/test-preprocess.R`

**Interfaces:**
- Produces: `rank_problem(ranks, n_seminars)` → 問題の説明（`character(1)`）か `NULL`。`ranks` は読み込んだままの希望順位列（numeric / character / logical のいずれもありうる）
- Produces: `student_ranks_problem(dir_student, n_seminars)` → 全学生ファイルの問題を「ファイル名: 説明」で並べた文字列か `NULL`（`xlsx_files()` で列挙）

- [ ] **Step 1: 失敗するテストを書く**

```r
test_that("rank_problem accepts blanks and integers 1..n", {
  expect_null(rank_problem(c(1, NA, 2), n_seminars = 3))
  expect_null(rank_problem(c(NA, NA, NA), n_seminars = 3))   # 全部空欄（logical 列）
  expect_null(rank_problem(c(3, 1, NA), n_seminars = 3))     # 連番でなくてよい
})

test_that("rank_problem flags out-of-range, non-integer and text ranks", {
  expect_match(rank_problem(c(0, 1, NA), 3), "0")
  expect_match(rank_problem(c(-1, 1, NA), 3), "-1")
  expect_match(rank_problem(c(1.5, 2, NA), 3), "1.5")
  expect_match(rank_problem(c(4, 1, NA), 3), "4")
  expect_match(rank_problem(c("1位", "2", NA), 3), "1位")
  expect_match(rank_problem(c("１", "2", NA), 3), "１")      # 全角数字
})

test_that("rank_problem flags duplicated ranks", {
  expect_match(rank_problem(c(1, 1, 2), 3), "重複")
})
```

`student_ranks_problem()` は、`tests/testthat/samples/good/Students` で `NULL` になることを確認する。

- [ ] **Step 2: 失敗を確認**

Run: `Rscript -e 'testthat::test_local(filter="preprocess", reporter="summary")'`
Expected: `could not find function "rank_problem"`

- [ ] **Step 3: 実装**

- `rank_problem()`: 空欄でない値を `suppressWarnings(as.numeric(as.character(x)))` で数値にし、NA・非整数・範囲外を元の表記のまま列挙。有効な値の重複は「重複」として別に列挙
- `verify_student_excel(f, faculty)`: 教員名の確認の後で `rank_problem(x[[cols$student$rank]], nrow(faculty))` を呼び、問題があれば `warn_invalid()` で警告して `FALSE`
- `step2_action()`: シード・テンプレートの確認の後、`matching_utils()` の前で `alert_problem(student_ranks_problem(rv[["students-dir"]], nrow(faculty_xlsx)))`

- [ ] **Step 4: 全テストを実行して通ることを確認**

Run: `Rscript -e 'testthat::test_local(reporter="summary")'`
Expected: 全件パス

- [ ] **Step 5: コミット**

---

### Task 2: 2 段階の `matching_compute()`

**Files:**
- Modify: `R/matching.R`（`matching_compute()`）
- Test: `tests/testthat/test-matching.R`

**Interfaces:**
- Consumes: `util`（`matching_utils()` の戻り値。`Student` はゼミ × 学生、`Faculty` は学生 × ゼミ、どちらも dimnames あり）、`slots`（ゼミ一覧と同じ順の整数ベクトル）
- Produces: `matching_compute(util, slots)` → `list(match_table = tibble(Student, Seminar), stage = <学籍番号名付き integer>, stage1 = <matchingR 結果>, stage2 = <matchingR 結果 or NULL>)`。上限不足のときは `stop()`（メッセージに「空き」を含む）

- [ ] **Step 1: 失敗するテストを書く**

テスト用に効用を組み立てる小さなヘルパー（テストファイル内）を使ってよい。

```r
test_that("an unranked applicant does not displace a ranked student", {
  # ゼミ A(定員1) B(定員1) C(定員3)。x は A のみ、y と z は B のみ順位付け。
  # B は z を y より高く評価 → y は B に断られる。
  # y の乱数順は A > C、A の教員は y を x より高く評価。1 回の DA なら y が x を押し出す。
  util <- list(
    Student = matrix(c(99, 0, -0.005,   0.009, 99, -0.009,   0, 99, 0),
                     3, dimnames = list(c("A", "B", "C"), c("x", "y", "z"))),
    Faculty = matrix(c(10, 90, 50,   50, 40, 90,   50, 50, 50),
                     3, dimnames = list(c("x", "y", "z"), c("A", "B", "C")))
  )
  res <- matching_compute(util, slots = c(1L, 1L, 3L))
  expect_equal(res$match_table$Seminar, c("A", "C", "B"))
  expect_equal(unname(res$stage[c("x", "y", "z")]), c(1L, 2L, 1L))
})

test_that("no full seminar holds a stage-2 student", {
  # 5 ゼミ × 定員 4、学生 15 人、各学生がランダムに 0〜3 ゼミに順位付け。seed 1:20 で
  # (a) 全員配属 (b) 配属数 == 定員 のゼミに stage 2 がいない
  # (c) stage 2 を受け入れたゼミは配属数 < 定員 (d) 同じ util で 2 回呼んで同一結果
})

test_that("students who ranked nothing are all placed in stage 2", {
  # 2 ゼミ × 定員 3、学生 2 人、全員の効用が乱数（|u| < 0.01）だけ
  # all(res$stage == 2L); !anyNA(res$match_table$Seminar)
})
test_that("stage 2 is skipped when everyone is placed in stage 1", {
  # expect_null(res$stage2); all(res$stage == 1L)
})
test_that("stage 2 works with one student and one open seminar", {
  # ゼミ A(定員1) B(定員2)、学生 2 人とも A のみ順位付け → 1 人あぶれ、上限 > 0 は B だけ
  # あぶれた学生の Seminar == "B"、stage == 2L
})
test_that("matching_compute stops when stage-2 seats are short", {
  # 2 ゼミ × 定員 2、学生 4 人。1 段階目で 1 ゼミが満席、もう 1 ゼミは配属 0 で上限 1、あぶれ 2 人
  expect_error(matching_compute(util, slots = c(2L, 2L)), "空き")
})
```

既存の `per-seminar slots flow through matching_compute and match_table`（`tests/testthat/test-matching_docs.R`）は `matched_count(result$matched.colleges)` を使っているので、`table(res$match_table$Seminar)` で数える形に書き換える。

- [ ] **Step 2: 失敗を確認**

Run: `Rscript -e 'testthat::test_local(filter="matching$", reporter="summary")'`
Expected: 新しいテストが FAIL（`res$stage` が NULL、押し出しが起きる 等）

- [ ] **Step 3: `matching_compute(util, slots)` を実装**

手順（設計の「実装上の決定」どおり）:
1. ダミーのゼミを `util$Student` に行、`util$Faculty` に列として足し、`slots` に学生数を足して 1 段階目を解く
2. ダミーに入った学生 = あぶれ。ゼミごとの 1 段階目の配属数から上限を計算し、上限 > 0 のゼミだけで 2 段階目を解く（あぶれ 0 人なら呼ばない）
3. あぶれ人数 > 上限の合計なら `stop("2 段階目の空きが足りません ...")`（人数と合計を含める）
4. 2 つの結果を合わせて `match_table`（元の学生順）と `stage` を作る

- [ ] **Step 4: 全テストを実行して通ることを確認**

Run: `Rscript -e 'testthat::test_local(reporter="summary")'`
Expected: 全件パス

- [ ] **Step 5: コミット**

---

### Task 3: 空きゼミ一覧の計算元・シードの記録・通し確認

**Files:**
- Modify: `R/matching_docs.R`（`match_table()` の `df$notfull`、`matched_count()` の削除）
- Modify: `R/main_step2.R`（シードファイルの書き出し）
- Modify: `inst/ui/reports.csv`（行を追加）
- Test: `tests/testthat/test-matching_docs.R`

**Interfaces:**
- Consumes: Task 2 の `matching_compute()`、既存の `notfull_table(main, faculty_xlsx, slots, exclude_starred = FALSE)`
- Produces: `get_report(2, "seed")` → `"1次_乱数シード.txt"`

- [ ] **Step 1: テストを直す**

- `matched_count handles both matrix and list forms` を削除
- `matching_table works`（`expected.rds` 比較）はそのまま通ること

- [ ] **Step 2: `match_table()` の `df$notfull` を `notfull_table(df$main, faculty_xlsx, slots)` + `空き枠 > 0` の絞り込みにし、`matched_count()` を消す**

- [ ] **Step 3: シードを記録する**

`inst/ui/reports.csv` に `2,seed,1次_乱数シード.txt,マッチングに使った乱数シード（再現用）` を追加。`step2_action()` で step2.rds を保存した直後に、結果フォルダへ 2 行（`乱数シード: <seed>`、`実行日時: <YYYY-MM-DD HH:MM:SS>`）を `writeLines()` で書く。

- [ ] **Step 4: 全テストを実行**

Run: `Rscript -e 'testthat::test_local(reporter="summary")'`
Expected: 全件パス

- [ ] **Step 5: サンプルプロジェクトで通し確認**

`/private/tmp/claude-501/s/205346533036/scratchpad/e2e_robust.R` の先頭 24 行（`prep()` と `run()` の準備）を流用し、Step2→3→4 を実行する。確認すること:
- 各 CSV のヘッダが main ブランチで作ったものと同じ（`1次_乱数シード.txt` が増えるだけ）
- `1次_乱数シード.txt` にシードと日時が入っている
- 定員を小さくして 2 段階目の上限不足を起こすと、Step2 が止まり step2.rds の更新時刻が変わらない

- [ ] **Step 6: コミット**
