# 学生提出ファイルの取り込み（評定ワークシート形式） 実装計画

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Moodle の評定ワークシート（CSV）と提出ファイルのフォルダ（1 回目・再提出）から、学生ファイルのフォルダに `<学籍番号>.xlsx` を作る取り込みを Step1 に加え、旧形式のリネームと切り替えられるようにする。

**Architecture:** 取り込みの中身は新しいファイル `R/moodle.R` の 2 関数（計画を作る `submission_plan()`、コピーする `import_submissions()`）。Step1 の UI はラジオボタンで旧形式と切り替え、ピッカーは既存の `choose_file_ui/server`・`choose_dir_ui/server` を使う。

**Tech Stack:** R, Shiny, readr, testthat 3e

**Spec:** `devnote/2026-12-10-moodle-worksheet-import-design.md`

## Global Constraints

- ワークシートの列名: `ID`（値は `参加者66396`）、`IDナンバ`（学籍番号）。UTF-8 BOM 付き CSV
- 提出ファイル名: `<任意>_<数字>_assignsubmission_file_<任意>.xlsx`。数字は正規表現 `_([0-9]+)_assignsubmission_file_` の最初の一致
- 再提出が 1 回目に勝つ。比較は回の順のみ（日時は見ない）
- 問題が 1 つでもあれば何もコピーしない
- 既存ファイルは上書き、取り込みに含まれないファイルは消さずに知らせる
- project.yml のキー `student-files`（`legacy` / `worksheet`）。無ければ `legacy`
- テスト実行: `Rscript -e 'testthat::test_local(reporter="summary")'`

## Review Focus

1. 学生がファイル名に `_123_assignsubmission_file_` に似た文字列を含めた → 最初の一致（Moodle が付けた部分）を使う（Task 1 のテスト）
2. 学生の氏名に `_` や空白が入る → 数字の取り出しに影響しない（Task 1 のテスト）
3. 提出フォルダに `.xlsx` 以外（`.pdf` など）やロックファイル `~$*.xlsx` がある → `.pdf` は「形式に合わない」として止め、`~$` は無視（Task 1 のテスト）
4. 再提出のワークシートだけ選び、フォルダを選ばない（またはその逆）→ 取り込みボタンで「対で選んでください」と止める（Task 2）
5. 学生ファイルのフォルダが未設定 → 止めて知らせる（Task 2）

---

### Task 1: 取り込みの中身（`R/moodle.R`）

**Files:**
- Create: `R/moodle.R`
- Create: `tests/testthat/test-moodle.R`
- Create: `tests/testthat/samples/moodle/`（下記のフィクスチャ）

**Interfaces:**
- Produces: `submission_plan(rounds)` → `list(plan = tibble(from, to, round), problem = NULL | character(1))`。
  `rounds` は `list(list(worksheet = <csv パス>, dir = <フォルダ>), ...)`、後の要素ほど優先。
  `plan` は学生 1 人 1 行（採用されたファイルだけ）、`to` はファイル名 `<学籍番号>.xlsx`（パスではない）、`round` は採用された回の番号
- Produces: `import_submissions(plan, dest)` → `list(copied = <int>, replaced = <int: round > 1 の件数>, extra = <character: dest にあって plan にない .xlsx>)`

**フィクスチャ**（`tests/testthat/samples/moodle/`）:
- `round1/worksheet.csv`: BOM 付き UTF-8、ヘッダは設計の 11 列。行: `参加者101,学生 太郎,STIDst1,...` / `参加者102,学生_次郎,STIDst2,...` / `参加者103,学生三郎,STIDst3,...`（103 は未提出）
- `round1/files/`: `学生 太郎_101_assignsubmission_file_希望.xlsx`、`学生_次郎_102_assignsubmission_file_ゼミ_999_assignsubmission_file_.xlsx`（中身は `samples/good/Students/STIDst1.xlsx` と `STIDst2.xlsx` のコピー）、`~$学生 太郎_101_assignsubmission_file_希望.xlsx`（ロックファイル）
- `round2/worksheet.csv`: `参加者201,学生 太郎,STIDst1,...`（再提出の課題では参加者番号が変わりうる）
- `round2/files/`: `学生 太郎_201_assignsubmission_file_再提出.xlsx`（中身は `STIDst6.xlsx` のコピー。1 回目と区別できる）

問題系のテストは `withr::local_tempdir()` 等で一時フォルダに組み立ててよい（`withr` が無ければ `tempfile()` + `on.exit()`）。

- [ ] **Step 1: 失敗するテストを書く**

```r
test_that("submission_plan maps files to student IDs and lets the resubmission win", {
  d <- test_path("samples", "moodle")
  res <- submission_plan(list(
    list(worksheet = file.path(d, "round1", "worksheet.csv"), dir = file.path(d, "round1", "files")),
    list(worksheet = file.path(d, "round2", "worksheet.csv"), dir = file.path(d, "round2", "files"))
  ))
  expect_null(res$problem)
  p <- res$plan[order(res$plan$to), ]
  expect_equal(p$to, c("STIDst1.xlsx", "STIDst2.xlsx"))
  expect_equal(p$round, c(2L, 1L))
  expect_match(p$from[1], "再提出\\.xlsx$")
  expect_match(p$from[2], "_102_assignsubmission_file_")   # 最初の一致を使う
})

test_that("the worksheet's first column is read as ID despite the BOM", {
  ws <- read_worksheet(test_path("samples", "moodle", "round1", "worksheet.csv"))
  expect_true("ID" %in% names(ws))
})

test_that("submission_plan stops on files it cannot place", {
  # 一時フォルダに 1 回分を組み立てて、次の 4 通りをそれぞれ確認する
  # - ワークシートにない参加者番号のファイル     → problem に該当ファイル名
  # - IDナンバ が空欄の行に対応するファイル       → problem に該当ファイル名
  # - 同じ参加者番号のファイルが 2 つ             → problem に「2 つ以上」と学籍番号
  # - 形式に合わないファイル名（"memo.xlsx", "x_101_assignsubmission_file_a.pdf"）→ problem にファイル名
  # いずれも res$plan は 0 行
})

test_that("import_submissions copies, overwrites, and reports extra files", {
  # dest に既存の STIDst1.xlsx（古い中身）と STIDst9.xlsx を置いてから実行
  # copied == 2, replaced == 1, extra == "STIDst9.xlsx"
  # dest/STIDst1.xlsx の中身が round2 のファイルと同一（tools::md5sum で比較）
  # 元のファイルは残っている
})
```

- [ ] **Step 2: 失敗を確認**

Run: `Rscript -e 'testthat::test_local(filter="moodle", reporter="summary")'`
Expected: `could not find function "submission_plan"`

- [ ] **Step 3: `R/moodle.R` を実装**

- `read_worksheet(path)`: `readr::read_csv(path, col_types = readr::cols(.default = "c"))`。`ID` から数字を取り出した列と `IDナンバ` を返す
- `submission_plan(rounds)`: 回ごとに `list.files(dir, pattern = "\\.xlsx$")` から `~$` で始まるものを除いて（`xlsx_files()`）突き合わせ、問題を集める。全回に問題がなければ、学生ごとに最後の回のファイルを採る。`.xlsx` 以外の提出物も形式違反として拾うため、形式チェックは `list.files(dir)`（ロックファイル除く）全体に対して行う
- `import_submissions(plan, dest)`: `file.copy(overwrite = TRUE)`。`extra` は `xlsx_files(dest)` のうち `plan$to` にないもの（コピー前に数える）

- [ ] **Step 4: テストを実行して通ることを確認**

Run: `Rscript -e 'testthat::test_local(reporter="summary")'`
Expected: 全件パス

- [ ] **Step 5: コミット**

---

### Task 2: Step1 の UI と切り替え

**Files:**
- Modify: `R/main_step1.R`（UI と `step1_server()`）
- Modify: `R/mainServer.R`（ピッカー 4 つの server を登録）
- Modify: `inst/project/project.yml`（`student-files: legacy` を追加）
- Test: `tests/testthat/test-moodle.R`（server の確認を追加）

**Interfaces:**
- Consumes: Task 1 の `submission_plan()`, `import_submissions()`
- 入力 ID: ラジオ `step1-student-format`（値 `legacy` / `worksheet`）、ピッカー `worksheet-1`, `submissions-1`, `worksheet-2`, `submissions-2`（`rv` に同名で入る）、ボタン `step1-import-btn`

- [ ] **Step 1: 失敗するテストを書く**

`shiny::testServer(step1_server, ...)` で、`rv` に `students-dir`（一時フォルダ）と `worksheet-1`/`submissions-1`（フィクスチャ）を入れてボタンを押すと、一時フォルダに `STIDst1.xlsx` と `STIDst2.xlsx` ができることを確認する。`worksheet-2` だけ入れて `submissions-2` が空のときは何もコピーされないこと。

（`step1_server()` は `rv` をパッケージのグローバルから読んでいる。テストでは既存の作法に合わせて差し替える。差し替えが難しければ、ボタンの処理を `run_worksheet_import(rv)` に切り出して直接テストする。）

- [ ] **Step 2: 失敗を確認**

Run: `Rscript -e 'testthat::test_local(filter="moodle", reporter="summary")'`
Expected: 新しいテストが FAIL

- [ ] **Step 3: 実装**

- UI: 「学生提出データ」の上にラジオ（`旧形式（ファイル名の先頭が学籍番号）` / `評定ワークシート（Moodle）`、既定は `the$cfg[["student-files"]] %||% "legacy"`）。`conditionalPanel` で、旧形式なら既存の「リネーム」ボタン、ワークシートなら「1 回目」「再提出（任意）」のピッカー 2 組と「取り込み」ボタンを出す
- ピッカー: `choose_file_ui(..., value = NULL)` + `choose_file_server(id, rv, filetype = "csv")`、`choose_dir_ui` + `choose_dir_server(id, rv)`（どちらも `root_id = NULL` で、ホームと全ドライブから選べる）
- 取り込みボタン: 学生ファイルのフォルダ未設定、1 回目の未選択、片方だけ選んだ回があれば `alert_problem()` で止める。`submission_plan()` の `problem` があれば `alert_problem()`。成功時は件数・再提出で置き換えた件数・残っていたファイルを `showModal()` で表示し、ファイル一覧を更新
- project.yml: `# Page 1` に `"student-files": legacy`

- [ ] **Step 4: 全テストを実行して通ることを確認**

Run: `Rscript -e 'testthat::test_local(reporter="summary")'`
Expected: 全件パス

- [ ] **Step 5: アプリが組み立つことを確認**

Run: `Rscript -e 'suppressMessages(pkgload::load_all(".", quiet=TRUE)); h <- as.character(step1_ui()); cat(grepl("worksheet-1", h), grepl("rename-btn", h), "\n"); cat(class(up()), "\n")'`
Expected: `TRUE TRUE` と `shiny.appobj`

- [ ] **Step 6: コミット**
