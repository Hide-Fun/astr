# astr

[English](README.md) | **日本語**

astr は、R スクリプトの変更がファイルの読み書きにどう影響するかを調べる R パッケージです。
たとえば図の保存先を変えたとき、新しい保存先に書き込む別のスクリプトや、変更前のパスから図を読み込む処理を探せます。

対象のスクリプトを実行せずにコードを解析し、ファイルとスクリプトの依存関係や編集前との差分を JSON で返します。
コーディングエージェントは、コードを編集するたびに、意図しない入出力が増えていないかを確認できます。

## 準備

R 4.1 以降と次のパッケージが必要です。
不足しているものを R でインストールしてください。

```r
install.packages(c("jsonlite", "yyjsonr", "stringi", "igraph", "processx", "ps"))
```

## 編集前後の差分を確認する

astr 自体をインストールせずに、このリポジトリのルートからコマンドを実行できます。
`project` に調べたいプロジェクトのルートディレクトリを指定し、編集前に一度だけ `index` を実行します。

```sh
project="/path/to/your/project"
Rscript --vanilla exec/astr index "$project"
```

astr は対象プロジェクトの `.astr/` に索引とキャッシュを保存します。
**`index` を再実行すると、比較の基準がその時点の状態に変わります。**
作業を始めた時点との差分を確認するには、ファイルを編集して保存するたびに次のコマンドを実行します。

```sh
Rscript --vanilla exec/astr check "$project" --changed --format compact
```

| 終了コード | `check` の既定の判定 |
|---|---|
| `0` | 新しい警告はありません。 |
| `1` | 新しい警告があります。 |
| `2` | 設定やツールに問題があり、確認を完了できませんでした。 |

## 警告や未解決の箇所を調べる

終了コードが `0` でも、コードだけでは入出力先を特定できない箇所が残ることがあります。
`unresolved` で、該当する箇所とその分類の根拠を確認できます。

```sh
Rscript --vanilla exec/astr unresolved "$project"

# 図を書き込むスクリプトと読み込むスクリプトを探す（パスは対象プロジェクトのルートから指定）
Rscript --vanilla exec/astr context path:figures/seasonal.pdf --root "$project"

# 同じ基準で、キャッシュを使わずにプロジェクト全体を再確認する
Rscript --vanilla exec/astr check "$project" --full --no-cache
```

編集前の索引がなくても、`Rscript --vanilla exec/astr scan "$project"` で現在の依存関係を調べられます。

## 関連資料

- [操作ガイド](docs/guide.md)（R API、作業ごとの制約、起動条件、HTML による可視化）
- [実行観測の手順](docs/guide.md#実行計画と実行)（macOS または Linux の保護された作業コピーで対象コードを実行）
- [JSON Schema](inst/schema/)（監査結果と設定の形式）
- [設計メモ](docs/design.md)
- [ライセンス](LICENSE)（再配布条件は未決定）
