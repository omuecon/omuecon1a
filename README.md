# omuecon1a

<!-- badges: start -->
<!-- badges: end -->

受入保留アルゴリズムを用いたゼミマッチングのための shiny アプリ。所属先の業務で使用することを想定しています。

## 操作マニュアル

事務の担当者向けの操作マニュアル（スクリーンショット付き）を公開しています。

- HTML: <https://omuecon.github.io/omuecon1a/>
- PDF: <https://omuecon.github.io/omuecon1a/index.pdf>

## インストール

[r-universe](https://omuecon.r-universe.dev) からインストールしてください。Windows ではビルド済みのバイナリが入るので、Rtools は要りません。

``` r
install.packages("omuecon1a",
  repos = c("https://omuecon.r-universe.dev", "https://cloud.r-project.org"))
```

## プロジェクトフォルダのセットアップ

``` r
omuecon1a::prep()
```

練習用のデモ（39 ゼミ・300 人の架空データ）は次で作れます。

``` r
omuecon1a::prep("demo26", demo = TRUE)
```

## アプリの起動

プロジェクトフォルダの `.Rproj` を開き、次を実行します。

``` r
omuecon1a::up()
```

## マニュアルの更新（開発者向け）

マニュアルのソースは `manual/` にあります（Quarto）。必要なもの: R（このレポの renv）、Quarto、Node.js。

1. スクリーンショットを撮り直す（デモでアプリを起動して Step0〜4 を操作する）

   ``` sh
   cd manual
   npm install
   npm run shots
   ```

2. 本文（`manual/chapters/*.qmd`）を直して commit する
3. 描画して GitHub Pages（`gh-pages` ブランチ）に公開する

   ``` sh
   cd manual
   quarto publish gh-pages --no-prompt
   ```

PDF のフォントにヒラギノを使っているため、描画は macOS で行います。
