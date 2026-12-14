# astr

astr は、R スクリプトの変更がどのファイルに影響するかを、対象コードを実行せずに調べる R パッケージです。
コーディングエージェントが編集中に確認できるように、依存関係と作業前からの差分を JSON で返します。

例えば、図の保存先を変更したときに、別のスクリプトも同じファイルに書き込む可能性や、古いパスを読み続ける処理を調べられます。

## 使ってみる

R 4.1 以降と次のパッケージが必要です。不足しているものは R でインストールしてください。

```r
install.packages(c("jsonlite", "yyjsonr", "stringi", "igraph", "processx", "ps"))
```

このリポジトリのルートから CLI を使えます。astr 自体のインストールは不要です。

```sh
project="/path/to/your/project"

# 編集前に比較の起点を記録する
Rscript --vanilla exec/astr index "$project"

# ファイルを編集して保存したら、変更の影響を確認する
Rscript --vanilla exec/astr check "$project" --changed --format compact
```

索引とキャッシュは対象プロジェクトの `.astr/` に保存されます。
**`index` を再実行すると比較の起点が更新されます。** 同じ作業中は `check --changed` を繰り返します。

## 結果を調べる

`check` の終了コードは、既定では新しい警告がなければ `0`、あれば `1`、設定やツールのエラーは `2` です。
パスを特定できない箇所は未解決として残ります。終了コードが `0` でも、すべての入出力を確認できたとは限りません。

```sh
# 出力先から書き込み元と利用先をたどる（パスはプロジェクトルート基準）
Rscript --vanilla exec/astr context path:figures/seasonal.pdf --root "$project"

# 未解決の入出力を分類し、判断の根拠を表示する
Rscript --vanilla exec/astr unresolved "$project"

# 同じ起点からキャッシュを使わずに全体を確認する
Rscript --vanilla exec/astr check "$project" --full --no-cache
```

編集前の索引がなくても、`Rscript --vanilla exec/astr scan "$project"` で現在の依存関係を調べられます。

## 詳細

- [操作ガイド](docs/guide.md) — R API、作業ごとの制約、起動条件、HTML による可視化
- [実行観測](docs/guide.md#実行計画と実行) — macOS または Linux の保護された作業コピーで対象コードを実行する手順
- [JSON Schema](inst/schema/) — エージェントが読み書きする監査結果と設定の形式
- [設計メモ](docs/design.md) · [ライセンス](LICENSE)（再配布条件は未決定）
