# 事務向け操作マニュアル 実装計画

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** 事務の方がひとりでマッチング作業を進められる、スクリーンショット付きの操作マニュアル（オフライン HTML と PDF）を作る。

**Architecture:** `manual/` に Quarto のソース、Playwright のスクリーンショットスクリプト、撮った PNG を置く。スクリプトは `prep()` のサンプルプロジェクトでアプリを起動して画面を撮る。`quarto render` で HTML（画像埋め込み）と PDF（Typst）を出す。

**Tech Stack:** Quarto 1.10（knitr エンジン）、Typst、Playwright（Node、Chromium）、R（pkgload, shiny）

**Spec:** `devnote/2026-12-10-user-manual-design.md`、`devnote/2026-12-10-demo-data-design.md`（Task 0）

## Global Constraints

- 読者は R を使ったことのない事務職員。本文は日本語、平易に。文章は proof-base スキルの文体で書く
- 画面・様式・列名・ファイル名・メッセージはコードから写す（`R/`, `inst/config.yml`, `inst/ui/*`, `inst/project/**`）
- サンプルデータだけを使う。実データを画像に入れない
- Step1 は評定ワークシート（Moodle）からの取り込みが本線、旧形式は短い補足
- 掲示: `*_マッチMoodle用.html` を RStudio で開いてコピーし、Moodle のページ編集画面にソースコードとして貼る
- 生成物（HTML/PDF、`node_modules`、Quarto の中間ファイル）は commit しない。PNG は commit する
- `manual/` はパッケージに含めない（`.Rbuildignore` に `^manual$`）

## Review Focus

1. 本文に書いたメッセージ・列名・ファイル名がコードの現行の文字列と食い違う（Task 3 の照合）
2. スクリーンショットがサンプル以外のデータやローカルのパス（ユーザー名を含む `/Users/...`）を写している（Task 1 で一時フォルダのパスを撮らない／Task 3 で目視）
3. HTML が外部ファイル（画像・CSS・JS）を参照していて、ネットワークなしで崩れる（Task 2 の確認）
4. PDF で日本語が豆腐になる・画像がはみ出す（Task 2 の確認）
5. 前年度の入力値の復元で手順が変わる（Task 1 で確かめ、Task 3 の本文に反映）

---

### Task 0: 練習用デモデータ

**Files:**
- Create: `data-raw/make_demo.R`（生成スクリプト、`set.seed` 固定）
- Create: `inst/demo/`（生成物: `Admin/`, `Faculty/`, `Moodle/1回目/`, `Moodle/再提出/`）
- Modify: `R/prep.R`（`prep(dir, parent, demo = FALSE)`）
- Modify: `DESCRIPTION`（Suggests に writexl）
- Test: `tests/testthat/test-prep.R`

**Interfaces:**
- Produces: `prep(dir = ..., parent = NULL, demo = FALSE)`。`demo = TRUE` なら通常の骨組みに `inst/demo/` のデータを重ね、`Students/` を空にし、`project.yml` の `student-files` を `worksheet` にする
- Task 1 の `serve.R` は `prep("matching26", parent = <一時>, demo = TRUE)` を使う

- [ ] **Step 1: 失敗するテスト**（`test-prep.R`）
  - `prep(demo = TRUE)` のフォルダで: `Students/` に xlsx が無い、`Moodle/1回目/` と `Moodle/再提出/` にワークシート CSV と提出ファイルがある、ゼミ一覧が 39 行、学生一覧が約 300 行、`project.yml` の `student-files` が `worksheet`
  - デモで取り込み（`run_worksheet_import()`）→ `student_ranks_problem()` が NULL →
    `matching_utils()` → `utility_na_problem()` が NULL → `matching_compute()` が止まらない、満席ゼミがあり `stage == 2` の学生がいる
  - `prep()`（demo なし）の結果がこれまでどおり（Students に 6 ファイル）
- [ ] **Step 2: 失敗を確認**
- [ ] **Step 3: `data-raw/make_demo.R` を書いて流し、`inst/demo/` を生成。`prep()` に `demo` を足す**
- [ ] **Step 4: 全テスト + サンプルとして Step2〜4 を通しで実行（警告なし）**
- [ ] **Step 5: コミット**

---

### Task 1: スクリーンショットのパイプライン

**Files:**
- Create: `manual/package.json`（`playwright` を devDependencies に。`npm run shots` でスクリプトを実行）
- Create: `manual/screenshots/serve.R`（サンプルプロジェクトを一時フォルダに作り、作業ツリーのパッケージで起動）
- Create: `manual/screenshots/take.mjs`（画面の操作と撮影）
- Create: `manual/images/*.png`（撮った画像）
- Modify: `.Rbuildignore`（`^manual$`）、`.gitignore`（`manual/node_modules/`, `manual/_output/`, `manual/.quarto/`, 生成した `*.html`/`*.pdf`）

**Interfaces:**
- Produces: `manual/images/` の PNG。名前は `<章>-<内容>.png`（例 `step0-folders.png`, `step1-import-confirm.png`）。Task 2/3 がこの名前で参照する
- `serve.R` は `prep(..., demo = TRUE)` のデモで起動する。引数なしで、ポート 7654 でアプリを起動し、標準出力に `READY` を出す。プロジェクトフォルダは表示上わかりやすい固定名（例: 一時フォルダ直下の `matching26`）にする

- [ ] **Step 1: 起動スクリプト `serve.R`**
  - `pkgload::load_all(<リポジトリ>)`、`prep("matching26", parent = <一時フォルダ>)`、そのフォルダを `setwd()`、`shiny::runApp(up(), port = 7654, launch.browser = FALSE)`
  - 評定ワークシート取り込み用に、一時フォルダへ 1 回目・再提出のワークシート（`tests/testthat/samples/moodle/` の CSV）と提出ファイル（サンプルの学生ファイルを Moodle 形式の名前でコピー）を作る

- [ ] **Step 2: 撮影スクリプト `take.mjs`**
  - `serve.R` を子プロセスで起動し `READY` を待つ。毎回新しいブラウザコンテキスト、ビューポートは 1280×900 程度
  - 画面ごとに撮る（最低限）:
    - 起動直後（タブの並び）、オプション（歯車）タブ
    - Step0（フォルダとゼミ定員）、フォルダ選択ダイアログ 1 枚
    - Step1: 形式の切り替え、ワークシートと提出フォルダを入れた状態（パスは `Shiny.setInputValue` 等で入れる）、取り込みの確認画面、完了メッセージ、検証ボタンの結果
    - Step2: チェックリスト、実行後の配属一覧と空きゼミ
    - Step3: 変更希望一覧を使った実行後
    - Step4: 実行後
    - 代表的なエラー表示 1〜2 枚（例: 再提出の片方だけ選んだとき）
  - 終わったら子プロセスを止める
  - 画像にユーザー名を含むローカルのパスが写る場合は、撮る前にその要素の表示テキストを `matching26/...` に置き換える（ページ上の表示だけ。アプリの状態は変えない）

- [ ] **Step 3: 入力値の復元を確かめる**

  同じブラウザコンテキストのまま、別のプロジェクトフォルダ（`project.yml` のパスが違う）で起動し直し、Step0 のパスがどちらになるかを見る。結果を `devnote/2026-12-10-user-manual-design.md` の「実装時に確かめること」に追記する。

- [ ] **Step 4: 実行して確認**

  Run: `cd manual && npm install && npm run shots`
  Expected: `manual/images/` に上の画面の PNG がすべてできる。開いて目視し、サンプルデータだけが写っていること、ローカルのユーザー名が写っていないことを確かめる

- [ ] **Step 5: コミット**

---

### Task 2: Quarto の骨組みと出力

**Files:**
- Create: `manual/_quarto.yml`（`project: type: default`、出力先 `_output/`）
- Create: `manual/index.qmd`（本文の入口。章ごとのファイルを `{{< include >}}` で取り込む）
- Create: `manual/chapters/01-intro.qmd` 〜 `07-trouble.qmd`（この Task では見出しと画像の差し込みだけ）

**Interfaces:**
- Consumes: Task 1 の `manual/images/*.png`
- Produces: `quarto render manual` で `manual/_output/index.html` と `manual/_output/index.pdf`

- [ ] **Step 1: 設定**
  - HTML: `embed-resources: true`、目次あり
  - PDF: `format: typst`、日本語フォント（mainfont に Hiragino Sans 等、Windows で開く PDF なのでフォントは埋め込まれる）、画像は幅いっぱいまで
  - 表紙: タイトル「専門演習1A マッチングアプリ 操作マニュアル」、パッケージのバージョン（R のインラインコードで `DESCRIPTION` の `Version` を読む）と作成日

- [ ] **Step 2: 章ファイルと画像の差し込み**

  設計の構成 1〜7 の見出しを置き、Task 1 の画像を該当する節に置く（本文は Task 3）

- [ ] **Step 3: 出力を確認**

  Run: `quarto render manual`
  Expected: エラーなく `index.html` と `index.pdf` ができる。`grep -c 'src="images/' manual/_output/index.html` が 0（画像が埋め込まれている）。PDF を開いて日本語と画像が表示される

- [ ] **Step 4: コミット**

---

### Task 3: 本文

**Files:**
- Modify: `manual/chapters/*.qmd`
- Create: 末尾の「要確認一覧」（`manual/chapters/99-todo.qmd` または index の末尾）

**Interfaces:**
- Consumes: Task 1 の画像、Task 1 Step 3 の確認結果

- [ ] **Step 1: 本文を書く**

  設計の構成どおり。各章の材料:
  - 2 最初の準備: `R/prep.R`、`inst/project/`（フォルダ構成、`.Rprofile`、`project.yml`）、ネットワークドライブ（`devnote/standalone-manual-plan.md` A-0-2）、外字の事前置換（同 A-0-1）
  - 3 入力ファイル: `inst/config.yml` の列名、`inst/project/Admin/*.xlsx` と `Faculty/`・`Students/` のサンプル、順位の規則（`rank_problem()`）、評価の空欄（`read_professor_excel()`）
  - 5 Step0〜4: `R/main_step*.R`、`inst/ui/*-checklist`、`R/moodle.R`、掲示の手順（Global Constraints）
  - 6 出力ファイル: `inst/ui/reports.csv`
  - 7 困ったとき: `alert_problem()` に渡しているメッセージと `warn_invalid()`/`warning()` の検証メッセージを grep で集め、意味と対処を書く
  - コードから分からない運用は本文中で「要確認」と印を付け、要確認一覧に集める

- [ ] **Step 2: コードとの照合**

  本文で「」や `` ` `` で引用した列名・ファイル名・メッセージ・ボタン名を抜き出し、`R/`・`inst/` に同じ文字列があるかを確かめる（スクリプトはその場限りでよい。見つからないものは直すか、意図した言い換えなら引用符を外す）

- [ ] **Step 3: 出力を確認**

  Run: `quarto render manual`
  Expected: エラーなし。HTML と PDF を開いて通読し、画像と本文が対応していること

- [ ] **Step 4: コミット**
