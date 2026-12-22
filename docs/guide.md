# astr 操作ガイド

[README](../README.md) · [設計メモ](design.md)

## 現在の使い方

R 4.1 以降と `jsonlite`、`yyjsonr`、`stringi`、`igraph`、`processx`、`ps` が必要です。
実行観測では macOS の `/usr/bin/sandbox-exec`、または Linux の `bwrap`、Python 3、`libseccomp.so.2` を使います。Linux では非特権ユーザー名前空間を利用できる環境が必要です。静的解析と計画作成は対象コードを実行しません。
ソースを取得したディレクトリから、パッケージをインストールせずにCLIを使えます。

```sh
Rscript --vanilla exec/astr scan /path/to/project
Rscript --vanilla exec/astr scan /path/to/project --output /path/to/project/.astr/audit.json
Rscript --vanilla exec/astr scan /path/to/project --include scripts/helper --exclude vendor
Rscript --vanilla exec/astr scan /path/to/project --max-expansions 100
```

出力先を指定しない場合は、標準出力へJSONを出します。
`--output`は出力先の親ディレクトリを作成し、既存の出力ファイルを上書きします。
静的解析の出力先には、同じコマンドで指定した宣言・設定・baselineや索引ファイルと別のパスを指定してください。
入力と混同しないよう、プロジェクト内への保存には専用の`.astr/`を推奨します。
`--include`と`--exclude`は対象ルートからの相対パスで、繰り返し指定できます。
除外はファイルまたはディレクトリの指定であり、ワイルドカードは使いません。

Rパッケージとしてインストールすると、同じ処理をAPIから呼べます。

```sh
R CMD INSTALL .
```

```r
result <- astr::audit_project("/path/to/project")
result$io
result$diagnostics
astr::write_audit(result, "/path/to/project/.astr/audit.json")
```

インストールしたCLIの位置は`system.file("exec", "astr", package = "astr")`で取得できます。
`exec/`の配置だけでは、シェルの`PATH`には登録されません。
以降のコマンド例では、`Rscript --vanilla /path/to/astr/exec/astr` を `astr` と略記します。

### 編集中の差分チェック

作業前の状態を `index` で一度記録します。編集中は `check --changed`、節目には `check --full` を使います。

```sh
Rscript --vanilla exec/astr index .
Rscript --vanilla exec/astr check . --changed
Rscript --vanilla exec/astr check . --full
```

- `index` はルート内の全スクリプトを静的に解析します。比較元を更新するのは `index` の明示的な実行時だけです。初期状態の警告を承認する操作は行いません。レビュー済みの警告だけを抑止する場合は、従来どおり `--baseline FILE` を指定します。
- `--changed` は毎回ファイルを列挙し、ソースの内容と参照先の状態を照合します。未追跡の追加、削除、改名、拡張子のない参照先、ファイルの有無、実パスの変化も確認します。入力データの本体はハッシュ化しません。
- 変更前の入出力、同名の束縛、構造の一致、`source()` をたどり、変更後の候補が別の経路に接続するとその経路も再計算します。独立した経路の警告は保持します。`meta.nondeterministic.index.recomputed` に再計算範囲、`changes` に作業開始時点からの変化を返します。再計算範囲が空でも未解消の警告は残ります。
- `--full` は比較元があれば同じ条件で全体を再計算し、なければ通常の `check` を行います。どちらも明示した baseline が警告比較で優先されます。省略時には索引作成後の新しい警告を判定します。全警告で停止する場合は `--fail-on any` を指定します。フラグのない `check` の動作は従来どおりです。
- 比較元と編集中の差分は既定で `.astr/index/` に、ファイル要約は `.astr/cache/` に保存します。プロジェクト外を使う場合は `--index-dir DIR` と `--cache DIR` を別々に指定できます。`--no-cache` はファイル要約と編集中の差分の再利用・保存を止め、明示した比較元は保持します。
- ルート、ツール、R、OS、規則、policy、起動宣言、解析条件は両方でそろえます。比較元が欠けた場合や互換性がない場合、`--changed` は終了コード2で停止します。編集中の差分が壊れた場合は固定した比較元から再計算します。

R API は `index_audit(root)` と `check_audit(root, changed = TRUE)`、`check_audit(root, full = TRUE)` です。出力形式は[索引の作成結果](../inst/schema/index.schema.json)と[差分チェック](../inst/schema/indexed-check.schema.json)に定義しています。詳細な根拠とHTMLには従来の `scan` と `visualize` を使います。

### 作業対象と出力先からの照会

索引を作成したプロジェクトでは、`context` が照会のたびにソースと参照先を確認します。
対象に隣接するスクリプトから、上流の生成元と下流の利用先を別々にたどります。

```sh
astr context script:scripts/plot.R --root .
astr context path:figures/seasonal.pdf --root . --format compact --limit 10
astr context save_plot --root . --format compact
```

`script:` はスクリプト、`path:` は生成予定のファイルを含むパスを指定します。
関数名などが曖昧な場合は `candidates` の `type` と `key` を `type:key` の形で再指定します。
スクリプト単位の `upstream` と `downstream` に加えて、`effects` に対象の入出力や削除などの候補を返します。
パスの照会では `writers` にそのパスの書き込み候補をすべて列挙します。スクリプトや関数の照会では、同じ出力先に複数の書き込み箇所がある場合に限って `writers` にまとめます。
コピーと移動については元と先を区別し、生成元を確定する根拠には使いません。

パスの照会では次の2つの結果を区別してください。

| 項目 | 読み方 |
| --- | --- |
| `status: "resolved"` | 問い合わせの対象が一意に決まった。ファイル一覧だけで見つかる場合もある |
| `writer.determination` | 静的な書き込み候補があれば `holds`。候補がなく、未解決の書き込みや未知の呼び出しなどが残る場合は `undetermined`。それらがなければ解析範囲内で `not_holds` |

R API は `focus_audit("script:scripts/plot.R", root)` です。
索引のないプロジェクトでも `--format compact` を明示すると一時的に全体を解析します。
詳しい根拠は `context TARGET --format json`、保存時点の結果は `context TARGET --audit FILE` で取得できます。
保存済みのJSONに対する照会では現在のファイルを調べません。

### 作業ごとの制約

例えば図の体裁だけを直す作業では、変更するスクリプトと維持する出力先を `.astr/task.json` に宣言します。
プロジェクト全体の規則は従来の `.astr/policy.json` で管理します。

```json
{
  "scripts": ["scripts/plot.R"],
  "expected_outputs": ["figures/seasonal.pdf"],
  "allow_new_outputs": false,
  "allow_new_inputs": false,
  "allow_new_writers": false,
  "allow_broken_dependencies": false,
  "allow_new_deletes": false,
  "allow_new_duplicates": false
}
```

```sh
astr check . --intent .astr/task.json --format compact
astr check . --full --intent .astr/task.json
```

`--intent` は `index` で記録した状態との差を調べます。
`--baseline` を併用しても、レビュー済み警告の抑止が今回の作業範囲を広げることはありません。
`scripts` または `expected_outputs` の少なくとも一方を指定します。
パスはルートからの相対パスで、ワイルドカードは使えません。

| 宣言 | 判定する内容 |
| --- | --- |
| `scripts` | 指定したスクリプト以外にソースの変更があるか |
| `expected_outputs` | 指定したスクリプトに各出力の書き込み候補があるか。スクリプトを省略すると全体が対象 |
| `allow_new_outputs`、`allow_new_inputs` | `false` なら、スクリプトごとに新たな入出力を検出する。`expected_outputs`、`expected_inputs` のパスを除く |
| `allow_new_writers` | `false` なら、既存の出力に新たな書き込み箇所が加わったか |
| `allow_removed_outputs`、`allow_broken_dependencies` | `false` なら、最後の生成元候補が消えた出力と、そのパスの読み手を検出する。成果物が残っていても調べる |
| `allow_new_deletes`、`allow_new_searches` | `false` なら、新しい削除候補やファイル探索を検出する。移動の元は削除候補にも含める |
| `allow_new_duplicates` | `false` なら、関数の正規化した内容の一致を検出する。`--equivalence` の指定時には選択した段階の関数とトップレベルの式も調べる |
| `allow_new_unresolved`、`allow_new_unknown_calls` | `false` なら、未解決の入出力や解釈できない呼び出しなどの増加自体を違反とする |

省略した `allow_*` の項目も `intent.changes` に差分を記録しますが、それだけでは停止しません。
`intent.evaluations` は各制約の**違反**を判定します。
`holds` なら違反が成立し、`not_holds` なら解析した候補に違反はなく、`undetermined` なら判定に必要な情報が足りません。
既定の `on_undetermined` は `report` です。
判定不能だけの場合は終了コード0で続行し、`blocking` に理由、`resolves_with` に追加で必要な情報を示します。
従来の保存先が変数に置き換わった場合、以前の生成元候補が消えたことは `intent.changes` に残し、出力の消失や読み手との接続の断絶は判定不能とします。
宣言したスクリプトを解析できない場合や、出力パスが決まらない場合も明示します。
違反が成立した場合は終了コード1です。
通常の警告の終了条件は独立して適用します。例えば、入力ファイルが存在せず、静的な生成元候補も見つからない場合の新しい `missing_input` は引き続き停止対象です。
判定不能でも停止させる作業では `"on_undetermined": "block"` を明示してください。
`--fail-on none` は結果だけを返し、設定の不整合は引き続き終了コード2になります。

`check` と現在のプロジェクトへの `context` は、`--format compact` で各項目を既定で20件までに絞り、1行のJSONを返します。
`--limit N` で変更できます。
`totals` は省略前の件数、`truncated` は一部を省略したかどうかを示します。
簡潔なチェックでは継続中の非停止警告を一覧から外します。
件数を絞った場合も、停止対象の警告と成立した違反を各一覧の先頭に出します。
`--intent` で指定した範囲の未解決の入出力は、`unresolved` にスクリプト名、行と列、規則、理由、式に含まれる名前を示します。
R API では `check_audit(root, intent = ".astr/task.json", compact = TRUE)` と指定します。
索引の作成結果、部分照会、チェック結果も `write_audit(result, file)` でCLIと同じ形式のJSONに保存できます。
[作業の宣言](../inst/schema/intent.schema.json)、[部分照会](../inst/schema/focus.schema.json)、[簡潔なチェック](../inst/schema/compact-check.schema.json)に各JSONの形式を定義しています。

### 実行計画と実行

`plan`で対象と順序を保存し、`run`を明示したときに実行します。
各スクリプトを別のRプロセスで一度ずつ起動し、同じ作業コピーで成果物を後続へ渡します。

```sh
Rscript --vanilla exec/astr plan /path/to/project --output /path/to/project/.astr/plan.json --timeout 60
Rscript --vanilla exec/astr run /path/to/project/.astr/plan.json --output-dir /path/to/project/.astr/run-001
```

出力先は新しいフォルダか空のフォルダに限ります。既存の実行結果は再利用しません。
作業コピーには既存の成果物、空のディレクトリ、除外していない旧スクリプトも含めます。
ルート内を指すシンボリックリンクはコピー内へ対応付け、外部を指すリンクは元の参照先を保持して記録します。
作業コピーと計測用ファイル以外への直接のファイル書き込み、および直接のネットワークアクセスはOS の保護機構で拒否します。Linux ではホストのファイルを読み取り専用にし、作業コピー・実行用一時ディレクトリ・記録ファイルを個別に書き込み可能にします。
これは別アプリへの依頼なども含む、任意の悪意あるコードの完全な隔離を保証する方式ではありません。
保護を開始できない場合は実行を進めず、保護なしの起動には切り替えません。

自動順序に使うのは、初期作業ディレクトリがルートで、トップレベルのパスと生成元が一意な依存です。
条件分岐、関数内、複数の生成元、独自の作業ディレクトリなど、順序の根拠に使わなかった依存と理由も計画に残します。
循環する組の内部と、依存で決まらない順序は相対パス順に固定します。
`source()`の参照だけを、ファイルの生成順序には使いません。

順序、実行からの除外、引数、作業ディレクトリはAPI、または`plan --config FILE`に渡すJSONで指定できます。
明示する`order`には、除外・利用不能なものを除く全対象を一度ずつ含めます。

```r
plan <- astr::plan_audit(
  "/path/to/project",
  order = c("prepare.R", "analyze.R"),
  skip = "archive/old.R",
  settings = list("analyze.R" = list(working_directory = ".", args = c("group-a"))),
  timeout = 60
)
astr::write_plan(plan, "/path/to/project/.astr/plan.json")
result <- astr::run_audit(plan, "/path/to/project/.astr/run-001")
```

JSON設定の項目は`order`、`skip`、`settings`、`timeout`、`rscript`、`library_paths`、`entrypoints_only`です。
`"entrypoints_only": true` を指定すると、`.astr/policy.json` の `entrypoints` に列挙したスクリプトだけを単独起動の対象にします。`skip` で入口を除外することもできます。入口からの `source()` は通常どおり実行されます。
起動は`Rscript --vanilla`で、標準入力を閉じ、指定したライブラリを使います。環境変数は継承しますが、値の一括保存はしません。
計測用の一時領域と起動設定はツールが指定し、`R_TESTS`による起動時のコード実行は無効にします。
エントリーファイルはUTF-8で構文解析し、ソース位置を保った一つのブロックとして`.GlobalEnv`で評価します。
通常の`Rscript`と同様、エントリー直下の`on.exit()`による後始末は実行しません。関数内の`on.exit()`はその関数の終了時に実行します。
計測中の`commandArgs()`と`base::commandArgs()`は、`--file`に作業コピー内のエントリーファイルを返します。
指定した引数はそのまま保持し、`source()`の呼び出し先でも`--file`は入口のファイルを指します。
この対応はRの公開APIに対するもので、OSのプロセス引数や`.Internal(commandArgs())`は計測用ファイルを指したままです。
通常の`Rscript`直接起動とは、自動表示、呼び出しスタック、起動時・終了時の処理などが異なります。

時間制限はプロセスの起動から計測し、指定秒数で停止を開始します。停止確認に要した時間も実測の`elapsed_seconds`に含めます。
同じプロセス群、引き継がれた追跡印、確認できた親子関係を使って子プロセスも停止します。
通常のエラーや時間切れでは記録と生成物を残して次へ進み、計測の異常や停止確認の失敗では後続を`not_run`にします。
`quit()`・`q()`による明示的な終了は、その呼び出しと実際のプロセス終了コードを対応付けて成否を記録し、次へ進みます。
終了時の処理や途中だったAPI操作をすべて確認できるわけではないため、観測範囲は`partial`になります。
親の終了後に残ったバックグラウンド処理を止めた場合は、`children_terminated`として区別します。
計画後に原本のRコードが変わった場合は再計画を求め、先行処理がコピー内の後続コードを書き換えた場合は、その対象を`source_changed`として実行しません。

### 保存した実行結果の可視化

`visualize`は、`run`が保存した`audit.json`から、ブラウザで開ける単一のHTMLを生成します。
元のプロジェクト、作業コピー、ログが手元になくても、JSONだけで生成できます。
対象コードの再実行、Node.js、追加Rパッケージ、Webサーバー、ネット接続は不要です。

```sh
Rscript --vanilla exec/astr visualize /path/to/run-002/audit.json --output /path/to/report.html
Rscript --vanilla exec/astr visualize /path/to/run-002/audit.json --baseline /path/to/run-001/audit.json --output /path/to/comparison.html
```

R APIは、JSONのパスと`run_audit()`が返したリストの両方を受け取ります。

```r
astr::write_visualization("/path/to/run-002/audit.json", "/path/to/report.html")
astr::write_visualization(result, "/path/to/comparison.html", baseline = previous_result)
```

`--title TEXT`またはAPIの`title`で表題を指定できます。既定は記録されたプロジェクト名です。
出力先の親ディレクトリを作成し、既存のHTMLを上書きします。入力JSON自身への上書きは拒否します。
対応する入力形式は0.4.0・0.4.1・0.4.2・0.5.0の**実行観測結果**です。静的解析だけのJSONの表示は未対応です。
`.git/`・`.worktree/`・`.worktrees/`配下と対象ルートの`.astr/`配下の実行は、過去の結果に含まれていても表示・集計・比較から除外します。

画面では表示範囲をディレクトリで切り替え、次を確認できます。

- **入出力ネットワーク**：記録されたプロジェクト内の呼出元に入出力をつなぎます。呼出元を特定できない操作は実行入口につなぎます。同じプロセス内のスクリプト間でも、読込みはファイル→スクリプト、書込みはスクリプト→ファイルで示します。移動・拡大縮小・検索ができ、共有ファイルから複数の処理をたどれます。
- **実行結果**：成功、失敗、時間切れ、未実行、除外を区別した一覧と所要時間。失敗理由はJSONに記録された内容を表示します。
- **スクリプトの詳細**：読み書きの対象、呼出元、上書き。外部ファイルや未解決の操作、図デバイス・`sink()`の開始も確認できます。
- **任意の比較**：`script`の相対パスで対応付け、共通する対象だけで成否を比較します。片方にだけある対象、ソースMD5や記録された実行条件の違いも示します。

初期表示は作業コピー内のデータ・図ファイルで、外部ファイルと読込み先のRコードは切替で表示できます。
失敗・未完了の操作、パス未確定の操作、図デバイス・`sink()`の開始は破線にします。同じ処理が同じファイルを読み書きする場合も両方向を残します。
同じファイルの複数版は一つのノードにまとめるため、矢印だけではどの版を読んだかは決まりません。
ファイルを選ぶとアクセスした処理・観測IDと、読込み時に記録された版候補に基づく依存関係を確認できます。
未観測の操作があるため、正常に戻ったAPI同士でも確定的な系譜ではなく、線がないことも独立の証明にはなりません。

HTMLは生成時点の保存結果です。自動更新せず、必要なときに同じコマンドで再生成します。
表示用の集計と変換は`R/visualize.R`、ネットワークの構成と配置は`R/visualization-network.R`、画面は`inst/visualization/`で管理します。
元の監査JSONが正本で、HTMLから表示範囲のデータをJSONで保存することもできます。

### 静的解析で分かること

`.R`と`.r`を再帰的に列挙し、直接書かれたパスと、対応する式から求めたパスを抽出します。
名前付き引数と位置による引数指定に対応し、`pkg::fun()`と`pkg:::fun()`も認識します。
解析可能な固定パスの`source()`参照から、拡張子のないコードも追加します。
`scan`では対象コードや対象パッケージの初期化処理は実行しません。

| 種類 | 対応する関数 |
| --- | --- |
| 標準の読み込み | `readRDS()`、`load()`、`readLines()`、`read.table()`、`read.csv()`、`read.csv2()`、`read.delim()`、`read.delim2()` |
| 標準の書き込み・出力先 | `saveRDS()`、`save()`、`writeLines()`、`write.table()`、`write.csv()`、`write.csv2()`、`sink()` |
| readrの読み込み | `read_csv()`、`read_csv2()`、`read_tsv()`、`read_delim()`、`read_table()`、`read_fwf()`、`read_log()`、`read_lines()`、`read_lines_raw()`、`read_file()`、`read_file_raw()`、`read_rds()` |
| readrの書き込み | `write_csv()`、`write_csv2()`、`write_tsv()`、`write_delim()`、`write_excel_csv()`、`write_excel_csv2()`、`write_lines()`、`write_file()`、`write_rds()` |
| readxlの読み込み | `read_excel()`、`read_xls()`、`read_xlsx()` |
| data.table | `fread()`、`fwrite()` |
| Arrow | Parquet、Feather、IPCの読み書き、`read_csv_arrow()`、`read_tsv_arrow()`、`read_delim_arrow()`、`read_json_arrow()`、`write_csv_arrow()`、`open_dataset()`、`write_dataset()` |
| qs、writexl、openxlsx | `qread()`、`qsave()`、`write_xlsx()`、`read.xlsx()`、`write.xlsx()`、`loadWorkbook()`、`saveWorkbook()` |
| jsonlite | `read_json()`、`write_json()` |
| ggplot2 | `ggsave()` の `filename` と `path` |
| コードの参照 | `source()`、`sys.source()` |
| 図の出力先 | `pdf()`、`postscript()`、`svg()`、`png()`、`jpeg()`、`tiff()`、`bmp()`、`cairo_pdf()`、`cairo_ps()` |
| raggの出力先 | `agg_png()`、`agg_jpeg()`、`agg_tiff()`、`agg_ppm()`、`agg_webp()`、`agg_webp_anim()` |

追加 I/O のパッケージは任意です。静的解析ではこれらを読み込まず、実行観測では対象コードがパッケージを読み込んだ時点で、その版に存在する対応 API へ観測を追加します。openxlsx では `read.xlsx()` と `loadWorkbook()` のファイル引数を観測します。既に読み込んだ Workbook の参照と、展開済みディレクトリを指定した `loadWorkbook()` は、個別ファイルへのアクセスの集計から除きます。
`write.xlsx()` と `saveWorkbook()` の書き込みは、保存先の状態変化、明示的な成功、または内部コピーの成功を確認できた場合に版履歴に加えます。
`library(readr)`後の`read_csv()`と、`readr::read_csv()`の両方を観測できます。
Arrow では Parquet・Feather・IPC の読み書きと、CSV の読み書きと、TSV・区切りテキスト・JSON の読み込みを観測します。対応 API が内部で別の対応 API を呼んだ場合、外側のアクセスを集計します。 `open_dataset()` と `write_dataset()` は操作と単一の指定パスを監査 JSON に記録します。複数パスや Dataset オブジェクトから構成ファイルを特定できない場合は未解決とし、構成ファイルの読み書きや版は個別に推定しません。
`data.table::fread()` は明示的な `file` と、単独で指定された明確なファイル名の `input` を観測します。空白を含む `input` はファイル名かコマンドかを確定せず、空白を含むファイル名を確実に観測するには `file` を指定します。
`jsonlite::read_json()` と `jsonlite::write_json()` も実行時に観測し、書き込みは置換操作として記録します。
パスが明示された `data.table::fwrite()`、Arrow の Parquet 読み書き、qs の読み書き、`writexl::write_xlsx()` も観測対象です。`fwrite()` は `append` の値に応じて追記と置換を区別します。
静的解析では `ggsave()` の `path` と `filename` を結合します。実行観測では、対応デバイスに渡った実際の出力先を記録します。`ggsave()` が同じパスを返し、通常ファイルの状態が変わった場合は、保存を版履歴に加えます。[ggplot2の引数仕様](https://ggplot2.tidyverse.org/reference/ggsave.html)

`fread()` のコマンド入力や表データの文字列はファイル参照として扱いません。空白を含む `input` の解釈が確定しないときは未解決を記録します。

構文エラーや読み込み失敗は対象一覧に残し、他のファイルの解析を続けます。
未知の関数呼び出しは、その関数が入出力を行うか判断していないことを診断情報に残します。
隠しファイルや旧スクリプトも探索し、`.git/`・`.worktree/`・`.worktrees/`、対象ルートの`.astr/`、明示した除外を記録します。
`.worktree/`・`.worktrees/`は階層を問わず探索・実行計画・作業コピーの対象から外します。
ディレクトリのシンボリックリンクはたどりません。
ソースの文字コードはUTF-8を前提とします。

### 代入とパス式の追跡

パス式には `fs::path()`、`here::here()`、`sprintf()` と、既知の変数を埋め込む `glue::glue()` を使えます。`here::here()` の基準は監査に指定したプロジェクトルートです。`glue::glue()` の任意のR式や、出力サイズを安全に制限できない書式は未解決として記録します。 [hereのルート規則](https://here.r-lib.org/reference/here.html) · [glueの補間仕様](https://glue.tidyverse.org/reference/glue.html)

例えば、次のコードからは`results/A.rds`と`results/B.rds`を候補として取得します。
`model`を作成したり、`saveRDS()`を実行したりする必要はありません。

```r
out_dir <- "results"
for (sample in c("A", "B")) {
  output <- file.path(out_dir, paste0(sample, ".rds"))
  saveRDS(model, output)
}
```

| 対応する構文や式 | 扱い |
| --- | --- |
| 単純な変数への`<-`、`=`、`->` | 代入順を追い、再代入前の値を参照した別の変数も区別する |
| `file.path()`、`paste()`、`paste0()`、`as.character()`、`c()` | 解析できた通常のベクトルだけを引数に使い、対応するR標準関数の規則で計算する |
| `basename()`、`dirname()`、`tools::file_path_sans_ext()` | パスの文字列からファイル名、親ディレクトリ、拡張子を除いた名前を求める |
| `file.exists()`、`dir.exists()` | 実行時のファイル状態に依存するため、条件の両方の枝を残す。追跡可能な引数なら既知の値を引き継ぐ |
| `list.files()`、`dir()`、`Sys.glob()` | 探索先と呼び出しを `search` として記録する。列挙したファイルの読み込みは後続の I/O 呼び出しから判定する |
| `unlink()` | 対象パスを削除候補として記録する。パターンを展開せず、削除は実行しない |
| `file.copy()`、`file.rename()` | コピー元・移動元と指定先を候補として記録する。ディレクトリへのコピーを含む実際の書き込み先や操作の成否は静的解析では確定しない |
| `:`、`seq_len()`、`+`、`-`、比較、論理演算 | 有限の値を計算できる範囲で扱う |
| `if` | 条件が確定すれば後続へ渡す状態を選び、確定しなければ枝ごとの状態を保持する |
| 有限の`for`ループ | 各要素をループ変数に代入して本文を解析し、最後の状態を後続へ渡す |
| パスを返す独自の補助関数 | 同じスクリプト内で定義され、対応する式、単純なローカル代入、直接の`return()`だけで結果を求められる場合に展開する |

独自関数は実際には呼び出さず、引数、解決できる既定値、関数本体の構文を解析します。
自由変数は呼び出し時の外側の状態から参照し、補助関数のローカル変数と区別します。
入出力を行う関数のラッパー、`...`を使う補助関数、入れ子のクロージャなどは、この対応範囲に含みません。

分岐では、各枝の変数の組を保持します。
例えば、一方が`dir = "A", name = "x"`、もう一方が`dir = "B", name = "y"`なら、候補は`A/x`と`B/y`です。
変数ごとの候補を独立に組み合わせて`A/y`や`B/x`を追加することはありません。
一方、複数の条件式の論理的な関係までは解かないため、候補が実際より多くなる場合はあります。

解析の展開には上限を設けています。
APIの`max_expansions`またはCLIの`--max-expansions`で、状態数、候補数、ベクトル長、式ごとの評価ステップ数、ファイルごとのループ展開数を制限します（既定100、指定範囲1〜10000）。
式の深さはこの値と50の小さい方まで、文字列の計算量は1 MiBを目安とする保守的な上限で制限します。
上限に達した場合は`expansion_limit`を残し、既に得た候補だけを完全な結果として扱いません。

現在の解析には、次の制限があります。

- 未知の関数呼び出し、最終状態を確定できない`source()`、`load()`などで環境が変わり得る場合は、保持していた値と作業ディレクトリを無効化します。無関係な値も未解決になる場合がありますが、古い値を確定値として流用しません。
- トップレベルのリテラル`source()`は、評価環境と参照先の最終状態を確定できる場合に、その束縛を呼び出し元のパス式へ伝えます。伝播した値は、対応する純粋な補助関数の引数や自由変数としても使えます。未対応のパイプ構文、部分一致の引数名、省略されたパス、`while`と`repeat`、`break`と`next`を含むループ、置換代入や`<<-`も未解決として残します。
- ネイティブパイプ `|>` は、対応する I/O 呼び出しや引数内のパス式、連鎖、R 4.2 以降の名前付き `_` を追跡します。`%>%` は単純な引数転送とトップレベルの `.` に対応します。
- 直接渡された複数要素の文字列ベクトルは、複数のファイルを読むという意味には変換せず、`non_scalar_path`とします。分岐やループから得た複数の候補とは区別します。
- 相対パスは、対象ルートを初期の作業ディレクトリとする仮定で組み立てます。`anchored_path`は、`..`やシンボリックリンクを解決したファイル識別子ではありません。
- 既知の入出力関数と同名の代入や引数は、ファイル全体で保守的に判定します。それ以外の非修飾の呼び出しには`binding: "assumed_standard"`を付けます。
- 未選択の分岐、未呼び出しの関数、引用されたコードの候補も保持します。すべての候補に`execution: "not_observed"`を付け、実行済みの操作とは区別します。

`|>` は、対応済みの I/O 関数やパス関数への引数渡しを追跡します。既定の第1引数への挿入と、R 4.2 以降の名前付き `_` を扱います。対応する単純な `%>%` でも、`source()` で取り込んだパスを使えます。

### 依存関係と静的な指摘

同じパスを読む側と書く側を関連付け、生成元候補をすべて保持します。
例えば、通常のスクリプトと`archive/`内の旧スクリプトがともに`fit.rds`を書けば、両方を候補として報告します。
そのファイルが既に存在していても、どちらが過去に作ったかは確定しません。

`graph.files`には、参照されたパスと、グラフを組み立てた時点の存在状態を記録します。
実在するパスは`normalizePath(..., mustWork = TRUE)`で照合します。
存在しない出力先は、実在する祖先ディレクトリまでを解決した予定パスとして保持します。
`identity`で`existing_realpath`、`prospective_path`、`unresolved`を区別し、ルート内外は`scope`に記録します。
切れたシンボリックリンクや、存在しないディレクトリをまたぐ`..`など、照合を確定できないパスは理由付きで残します。
ハードリンクの同一性と、存在しないパスの大文字小文字の別名は統合しません。
ファイルを作成・削除して同一性を試す処理も行いません。

| 項目 | 内容 |
| --- | --- |
| `graph.accesses` | 入出力候補とファイルの関係。`io_id`と1始まりの`candidate_index`から、元のコード位置・分岐条件へ戻れる |
| `graph.dependencies` | 読み込み候補ごとの`reader`と、対応する書き込み候補の`producers`。いずれもaccess IDを参照する |
| `graph.cycles` | 循環を構成するスクリプトの組と、その根拠となるdependency ID |
| `graph.unresolved_io_ids` | 未解決経路や照合不能なパスが残る入出力。具体的な理由は元の`io`とaccessを参照する |
| `findings` | 理由コード、重要度、関係するファイル・入出力・依存関係への参照 |

未選択の枝、未呼び出しの関数、引用されたコードもaccessに残し、`contributes: false`と理由を付けます。
依存関係と複数の書き込み元の判定には、`reachability: "potential"`でパスを照合できた候補を使います。
一つの書き込み箇所をループで繰り返すことと、複数の書き込み箇所があることは区別します。
`source_script`は`source()`が読む対象スクリプトを示し、そのスクリプト自身をファイルの生成元には数えません。
循環にはスクリプト間の読み書きと`source()`の参照を使います。同じスクリプト内での読み書きは別の指摘にし、自己参照の`source()`は循環に含めます。

| 理由コード | 重要度 | 意味 |
| --- | --- | --- |
| `multiple_writer_candidates` | warning | 複数のコード位置が同じ出力先を使う候補になっている |
| `dependency_cycle_candidate` | warning | 静的な依存候補に循環がある |
| `missing_input` | warning | 入力が存在せず、対応する生成元候補も見つからない |
| `input_state_unknown` | warning | 入力が通常のファイルであることなどを確認できない |
| `file_identity_unresolved` | warning | パスの照合に失敗した。ファイル側に記録した理由を参照する |
| `existing_external_input` | info | 生成元候補は見つからないが、入力ファイルは既に存在する |
| `same_script_read_write` | info | 同じスクリプトが同じパスを読み書きする候補を持つ |

`input_status: "producer_candidates"`とファイルの存在状態は別の軸です。
既存の成果物にも生成元候補を関連付け、候補がない既存入力を欠落入力とは扱いません。
ここでの「生成元候補がない」は解析できた範囲での判断であり、未知の関数や未解決パスには別の生成元が隠れている可能性があります。
分岐の両立性、処理の実行、ファイルの版は未観測です。循環や複数の書き込み元も、実行時の競合を確定した結果ではありません。
開始時の対象一覧は従来どおり`files`に残り、参照のないファイルも削除対象とは判断しません。
グラフ用の存在確認は静的解析後に行うため、並行してファイルが変わる環境では、開始時の一覧と一致しないことがあります。

### 実行観測の結果

静的な`graph`と候補を残したまま、`runtime`に実行結果を追加します。
対応するR APIの呼び出しを記録し、正常な復帰、失敗、終了を確認できない操作を分けます。
計測用のラッパーは子プロセス内の対応APIに設定し、終了時に元へ戻します。
渡されたパス式を二重評価せず、`source(local = TRUE)`、`source(chdir = TRUE)`、`load()`と`save()`の評価環境を保って処理します。

| 出力 | 内容 |
| --- | --- |
| `plan.json` | 実行に使った対象、順序、起動条件、静的解析 |
| `audit.json` | 途中経過と最終結果。実行状態、操作、版の候補、指摘事項を含む |
| `events.jsonl` | 実行ID・プロセスID・順序を持つイベント。各スクリプトの終了後に記録を統合する |
| `logs/` | 各プロセスの標準出力と標準エラー。強制停止で途切れたイベントがあれば、その末尾の生バイトも保持する |
| `workspace/` | 実行に使った共有コピーと、途中失敗も含む生成物 |
| `control/`、`tmp/` | 起動設定とプロセスごとの一時領域。実行中のイベントは`control/<実行ID>.events.jsonl`へ操作ごとに追記し、統合後に削除する |

集計は終了したスクリプトの追加記録を一度ずつ読み、ファイルの版と依存関係を引き継ぎます。
次のスクリプトの開始前や最終保存では集計済みの結果を再利用します。
JSON保存でも、変更のない項目の変換結果を再利用します。操作履歴などの配列は小さなまとまりごとに比較し、追加や変更があった部分だけを再変換します。
変換済みのJSON断片は実行中のメモリに保持し、全体を一つの文字列に組み直さず順に書き出します。
各保存時点の`audit.json`には従来どおり全体を出力し、一時ファイルから置き換えます。

`runtime.invocations`で単独実行と`source()`ごとの呼び出しを、`runtime.operations`で各API操作を区別します。
ソース参照が一意に対応した場合は`runtime.static_links`と`io[].runtime_operation_ids`で結び、`io[].execution`を`observed_call`にします。
未通過の分岐や呼ばれていない関数は`not_observed`のまま残ります。
発生元を特定できない操作ではソース位置を確定せず、分かる場合だけ`source.caller`に呼び出し側の位置を残します。
実行時のオブジェクト値を呼び出し文字列として保存せず、対応したソースの式だけを使います。

`runtime.versions`は最初に観測した状態と書き込みの履歴を持ち、既存ファイルの過去の作成者を推定しません。
`runtime.dependencies`は読み込み時の版候補を示すため、後で残った最終ファイルだけに読み込みを結び付けません。
失敗・未完了・重なった書き込みは不確かな状態として保持します。
`runtime.overwrites`には、事前に存在したパスへの置換APIが正常に戻った記録を残し、同じ箇所の反復、別の`source()`呼び出し、異なる保存箇所を区別します。
表出力の内部で使われる`writeLines()`などは親操作に関連付け、別の書き込みとして二重計上しません。

実行時の指摘には根拠となる run、操作、該当するファイルの版を記録します。同じ呼び出しでの同一版の再読込み、自分が書いた版の読戻し、run 内の同じファイルの再 `source()`、読み手が観測されないまま置換された版を区別します。書き込みが重なった場合や run の終了時に版が残った場合など、判断に必要な観測が不足する指摘は `undetermined` になります。

`unlink()` が作業コピー内の通常ファイルを明示パスで指定し、成功を返してファイルの消失を確認できた場合、版履歴に削除を記録します。複数パスを指定した場合は、部分失敗でも実行前後で消失を確認できた明示パスを個別に記録します。明示したディレクトリを再帰削除する場合は、シンボリックリンクをたどらず、消失を確認した配下の通常ファイルを記録します。glob パターンは `expand = TRUE` のときに照合し、展開先のうち実際の消失を確認できたファイルを記録します。

コピー・移動の呼び出しには、評価できた元パスと指定先を `transfer_paths` に保存します。`file.copy()` と `file.rename()` は、個別の成功と作業コピー内の通常ファイルを確認できた場合に版履歴に反映します。コピー先に既存ディレクトリを指定した場合は、配下の実際のコピー先を使います。移動元の消失も確認できれば記録します。ディレクトリ同士のコピー・移動では、シンボリックリンクをたどらず、相対パスで対応付けた通常ファイルの状態変化を確認します。元と先が重なる一括操作の構成ファイルは未確定です。

`list.files()`、`dir()`、`Sys.glob()` は探索操作として記録します。単一のディレクトリやパターンを指定した場合はその値を監査 JSON に残し、列挙結果はファイルの読み込みとして計上しません。

観測から指摘が成り立たないと確定した場合は、`evaluations` に `not_holds` と根拠の run・操作・版を記録します。たとえば、書き込み後にその版を読んだことが確認できれば、`dead_write` は成り立ちません。

`astr run PLAN --output-dir DIRECTORY --hash-outputs` を使うと、保護された作業コピー内で書き込み API が戻った時点の通常ファイルを MD5 で比較します。異なる書き込み箇所が同じハッシュの版を生成した場合は `duplicate_artifact` が記録されます。フラグの値は監査の `inputs.parameters.hash_outputs` に残ります。

この段階の観測範囲は、エントリープロセスの評価中に呼ばれる対応APIです。
描画デバイスを開く API は `device_open`、文字列パスを渡した`sink()`は`stream_open`として記録し、完成したファイルの書き込みには数えません。
`sink()`の解除と接続オブジェクトへの出力はファイルの線にしません。出力終了や接続先のファイル名の観測には未対応です。
[readrの文字列データ・遅延読み込み](https://readr.tidyverse.org/reference/read_delim.html)は、通常のファイル読込みと区別します。`I()`・raw・改行を含む入力内容はパスとして保存せず、APIが戻った後の遅延読込みの完了も保証しません。
複数ファイルをまとめて渡す引数は未解決として残します。[readxl](https://readxl.tidyverse.org/reference/read_excel.html)では、シート・セル範囲が異なっても同じブックのノードにまとめます。
省略されたパス、接続オブジェクト、操作中に作業ディレクトリが変わった相対パスは未解決になり得ます。
起動前・セッション終了時の処理全体、直接のネイティブ入出力、子プロセスの入出力の観測は保証しません。
したがって、読み込みと版の対応はR APIの履歴に基づく候補であり、OS上のすべての更新を確認した関係ではありません。

保存された実行監査では、PID、実行時間、ファイルの更新時刻と出力先に依存する情報を `meta.nondeterministic.runtime` に保持します。本体に現れる `{output_dir}` は実行結果ディレクトリを表します。可視化は保存された元の値を復元します。生のイベントログと `run_audit()` が返す R オブジェクトには観測時の値が入ります。

### 結果と終了コード

JSONの形式は`inst/schema/`の`audit.schema.json`、`plan.schema.json`、`event.schema.json`、`runtime.schema.json`で定義しています。監査の現行版は `0.5.0` で、実行計画とイベントは `0.4.2` です。相互参照のため、同じフォルダに置いて使います。

監査の `inputs` にはツール・R・OS、規則セット、パラメータとソースの指紋を記録します。`scripts`、`definitions`、`io` は位置情報と別に安定キーを持ち、関数定義とI/O呼び出しには正規化した内容のハッシュが付きます。スクリプト名のNFC正規化にはstringiを使います。グラフのファイルと指摘にも安定キーが付きます。

`evaluations` は実施した判定を `holds`、`not_holds`、`undetermined` で記録します。判定できない場合は `blocking` に理由、`resolves_with` に必要な入力の種類とJSON Pointerを記録します。`findings` は既存の条件で出力し、たとえば `multiple_writer_candidates` は書き込み候補が複数ある事実を表します。
主な項目は`files`、`scripts`、`io`、`diagnostics`、`graph`、`findings`、`coverage`です。
空の一覧も配列として出力し、分からない値は理由付きの`null`にします。
`status: "completed"`はレポートの生成完了を示し、依存関係をすべて解明したことを意味しません。

パスの候補は`io[].path.candidates`に、解けなかった経路は`io[].path.unresolved`に格納します。
各候補の`when`は、分岐やループ反復をたどった順の履歴です。
`reachability`で通常の候補、未選択の枝、関数定義内、引用されたコードを区別します。

| `path.resolution` | 意味 |
| --- | --- |
| `literal` | 直接書かれた単一のパスを取得した |
| `resolved` | 変数や式から単一のパスを求めた |
| `candidates` | 分岐やループから複数のパスを求めた |
| `partial` | 候補はあるが、未解決の経路や作業ディレクトリが残る |
| `unresolved` | パスの候補を求められていない |
| `template` | 図の連番など、実際の名前がまだ展開されていない |

`literal`フィールドはソースに直接書かれた文字列だけを保持します。
計算したパスを取得するときは`candidates[].value`を使います。
単一のパスに解決できた場合に限り、従来の`anchored_path`にも値を入れます。
形式0.3.0からは任意実行の`runtime`、観測との参照、集計値が増えています。静的な`graph`は引き続き`static_candidates`です。
`mode: "runtime"`でも、対象の成功・失敗は`runtime.runs`で確認します。`status: "partial"`は計測・実行制御が途中までになった結果を示します。
IDは同じ監査結果内の参照用です。同じソース・設定・ファイル状態なら同じ結果になりますが、別の監査やコード変更をまたぐ恒久IDではありません。

| CLIの終了コード | 意味 |
| --- | --- |
| `0` | `scan`・`plan`・`visualize`の出力を生成した、または実行対象が成功した |
| `1` | 実行対象の失敗・時間切れなど、または`--strict`指定時の診断情報・warning。infoだけでは失敗扱いにしない |
| `2` | 設定、起動、計測、プロセス管理、監査ツール自身の問題。実行開始後の記録は可能な範囲で保存する |

## 計測と詳細設定

### 静的解析の性能計測

リポジトリのルートで次を実行すると、合成プロジェクトを作り、対象コードを実行せずに静的監査の所要時間を計測します。

```sh
Rscript tools/benchmark-scan.R work/bench/scan.json
```

出力先の後に、スクリプト数、各スクリプトのファイルI/O数、`source()` チェーンあたりのスクリプト数、分岐群の数、反復回数を指定できます。既定値は順に `200 10 10 2 3` です。変更前後を同じ環境と設定で計測し、各回の時間と中央値を比較します。

### 編集中の応答時間を旧版と比較する

比較する旧版のソースを別ディレクトリに用意し、現在のチェックアウトから次を実行します。
計測スクリプトは両方のastrを読み込むので、信頼できる旧版を指定してください。

```sh
Rscript --vanilla tools/benchmark-agent.R work/bench/agent.json /path/to/astr-before
```

合成プロジェクト2種類と、旧版のastr自体をどちらの実装にも同じ条件で渡します。
合成例では、200本のスクリプトのうち1本の保存先を変更する場合と、`source()` を連ねた例で1本のコメントを変更する場合を測ります。
追加のプロジェクトを測るには、末尾にプロジェクトのルート、対象スクリプトの相対パス、出力の相対パスを続けます。
さらに起動条件のJSONを指定すると、宣言を使った新版の結果も記録します。
編集するのは一時領域の合成例だけです。追加プロジェクトのスクリプトは実行せず、索引とキャッシュも一時領域に置きます。

- `scan_empty_cache` は空の要約キャッシュを使った全体監査、`index_without_cache` は要約キャッシュを使わない索引作成、`index_after_scan` は監査時に保存した要約からの索引作成です。初回の各計測は1回です。
- 合成例と追加プロジェクトでは、要約を読み書きしない `scan_without_cache` も3回測ります。旧版との比較では各回の実行順を入れ替えます。固定した旧版のastr自体については、キャッシュのない状態からの全体監査を反復しません。
- `changed_check`、`full_check`、`focus_script`、`focus_path` は同じRプロセス内での所要時間です。`cli_*` にはRの起動と出力の直列化を含みます。`previous_*` は旧版の値です。反復計測は3回の各値と中央値を記録します。
- `seconds` は経過時間、`cpu_seconds` はCPU時間です。CLIのCPU時間には子プロセスを含め、取得できない環境では `null` を記録します。CPU名を結果に含めるには、計測前に環境変数 `ASTR_BENCH_CPU` を設定します。
- 初回の監査は版情報と実行時メタデータを除いて比較します。各変更後に差分チェックと全体再計算の警告、変更箇所、終了コード、作業宣言に対する簡潔な判定を照合し、不一致があれば計測を停止します。

### 保存済み監査の差分

```sh
astr diff base.json head.json --output diff.json
```

`diff` は保存済み監査を比較します。Rからは `diff_audits(base, head)` を使えます。出力は [diff.schema.json](../inst/schema/diff.schema.json) で定義しています。エンティティごとに追加・削除・変更・変更なし・対応不明を記録し、指摘には判定の遷移も付きます。比較条件が異なる場合は理由をJSONに記録し、終了コード `2` を返します。

Git リビジョンを指定する場合は `astr diff --git ROOT BASE_REF HEAD_REF` または `astr impact --git ROOT BASE_REF HEAD_REF` を使います。
両コマンドは Git のアーカイブを一時ディレクトリに展開して静的監査します。作業ツリーの変更や未追跡ファイルは入力に含まれません。
展開後の更新日時を比較から外し、ファイル内容のハッシュを比較します。配布用の `export-ignore` と `export-subst` は無効にし、コミット内のファイルと内容を保ちます。

保存済みの静的監査は `astr visualize AUDIT --output FILE` で HTML として読めます。スクリプト、入出力候補、依存候補、未解決の呼び出し、指摘を表示します。
変更を表示するには `--baseline BASE_AUDIT` に変更前の完全な静的監査を指定します。 差分は追加・削除・変更・対応先不明を色と文字で区別します。循環候補と判定の詳細には、関連する依存候補の ID や、判定に必要な入力とその位置を表示します。

### baseline と変更後の確認

`baseline` と `check` は `scan` と同じ `--include`、`--exclude`、`--max-expansions` を受け付けます。比較する両方のコマンドに同じ設定を渡します。

既存の指摘を確認したうえで baseline を保存し、変更後に `check` を実行します。

```sh
astr baseline . --output .astr/baseline.json
astr check . --baseline .astr/baseline.json --fail-on new
```

`--fail-on new` は新たに `holds` になった警告で終了コード `1` を返します。比較元の指定がない通常の `check` では、現在 `holds` の警告が対象です。`--changed`、`--intent`、索引のあるルートでの `--full` は、baseline を省略すると索引作成時の警告と比較します。対応不明の警告は抑止を保留します。`any` はすべての警告を対象にし、`none` は判定結果だけを出します。比較条件が異なる場合はいずれも終了コード `2` です。規則や policy の変更時は、変更内容と baseline の更新を人が一緒に確認します。

キー仕様2では、匿名関数のキーに `<anonymous>` と同じ親スコープ内での出現順を含めます。キー仕様1で作成した baseline を使っている場合は、現行版で監査し、指摘を確認してから baseline を作り直します。

R API は `baseline_audit()` と `check_audit()` です。JSONは [baseline.schema.json](../inst/schema/baseline.schema.json) と [check.schema.json](../inst/schema/check.schema.json) で定義しています。[inst/templates](../inst/templates) に Claude Code の PostToolUse、pre-commit、AGENTS.md・CLAUDE.md に貼る手順の例があります。

### ファイル要約の再利用

R APIの `audit_project(root, cache = file.path(root, ".astr", "cache"))` は、ソースと静的解析設定から求めたファイル要約を保存します。プロジェクトルートへのパスの結合、ファイルの存在確認、依存グラフの構築は監査ごとに行います。要約には代入、`source()`、呼び出しの引数を中間表現として保存し、ファイル間の値を扱う処理で再利用できます。キャッシュの利用状況は `meta.nondeterministic.cache` に記録します。上限は `cache_limit` で指定できます。

プロジェクトの `.astr` は、初回作成の前から予約済みの除外先として監査に記録されます。キャッシュの保存先には `.astr`、既存の除外ディレクトリ、またはプロジェクト外を使えます。

`index` と `check`、索引のあるプロジェクトへの `context` は既定でプロジェクトの `.astr/cache` を使います。`scan`、`plan`、`baseline` でキャッシュを使う場合は `--cache DIR` を指定します。いずれのコマンドも `--no-cache`、`--cache-limit N`、`--jobs N` を受け付けます。既定は1ワーカー、キャッシュ上限は10,000件です。キャッシュとワーカーの設定は比較条件に含めません。

macOSとLinuxで `processx` を読み込んだRセッションでは、複数ワーカーを指定すると個別の `Rscript --vanilla` で要約を作り、パイプで結果を受け取ります。対象スクリプトの実行は行いません。小さな変更の検査では、起動の追加コストがない既定の1ワーカーを推奨します。

`scan`、`plan`、`baseline`、`index`、`check`、現在のプロジェクトへの `context` では、`--include` と `--exclude` を繰り返し指定できます。その他のオプションは各1回までです。値が `--` で始まるときは `--include=--entry.R` のように `=` で渡します。

1ファイル変更後のキャッシュ付き `check` は、次のコマンドで計測できます。変更しなかったファイルのキャッシュヒット数も記録します。

```sh
Rscript tools/benchmark-scan.R work/bench/check.json 200 10 10 2 3 check
```

保護付き実行の保存済み結果を使い、イベントのデコード・集計、監査 JSON の書き出し、HTML の組み立てにかかる時間を個別に計測できます。チェックアウトのルートで、現行のイベント形式で保存した実行結果のディレクトリを指定します。結果はイベント数、入力サイズ、処理別の時間を含む JSON として標準出力に出ます。 デコードだけの比較では、両ライブラリが返した R オブジェクトの型・構造が一致しない行数も記録します。

```sh
Rscript tools/benchmark-runtime.R /path/to/run-001 3
```

ソース配布物には `tools/` の計測スクリプトを含めます。静的監査は現行の監査スキーマ、計画と実行イベントはそれぞれ独立した版を使います。規則の変更は規則の指紋に反映され、比較条件が変わると既存の baseline との比較を拒否します。ファイル要約の保存形式はキャッシュの版で管理し、無効になった要約は再計算します。

### 変更箇所の影響範囲

```sh
astr impact head.json R/analysis.R:20-26 --depth 20
git diff -- R/analysis.R | astr impact head.json --diff --base-audit base.json
```

`impact` は指定行と重なるI/Oや関数定義を起点にし、該当する実体がなければスクリプトを起点にします。保存済み監査のファイル依存と `source()` 参照を上流・下流にたどり、各結果に最短距離と根拠の経路を返します。深さは辺の数で、既定は20です。

unified diff の追加行には変更後の監査、削除行には変更前の監査を使います。明示された改名は両方の版を起点にします。変更前の監査が必要な場合や、探索先のI/Oが解決できない場合は `boundary` に記録します。R APIは `impact_audit()`、出力形式は [impact.schema.json](../inst/schema/impact.schema.json) です。

各版（`base`、`head`）の `depth_cutoffs` には、深さの上限からもう1辺たどると未訪問のノードに届く地点を、`downstream` と `upstream` に分けて記録します。各地点は `id`、`type`、`key` を持ち、ID順に並びます。上限ちょうどの末端や訪問済みの地点にしか戻れない循環は含みません。打ち切りがあれば、深さを増やすか確認対象を広げてください。

次の例では、変更後の監査で下流に到達したファイルのキーを、同じ版の `graph$files` と照合してパスを取り出します。削除行からたどった `base` のキーは変更前の監査と照合します。

```r
audit <- jsonlite::read_json("head.json", simplifyVector = FALSE)
result <- astr::impact_audit(audit, "R/analysis.R:20-26")
for (v in result$versions) {
  if (v$version != "head") next
  files <- Filter(function(x) x$type == "file", v$downstream)
  keys <- vapply(files, `[[`, "", "key")
  matches <- Filter(function(x) x$key %in% keys, audit$graph$files)
  print(lapply(matches, function(x) list(key = x$key, paths = x$paths)))
}
```

方向別の配列が空でも、探索し尽くしたのは記録されたグラフの到達可能な範囲だけです。実際の入出力をすべて把握できたとは限りません。`boundary` も確認し、旧形式で `depth_cutoffs` がない場合は打ち切りの有無を不明として扱います。証拠の不足を検査の合格とみなさないでください。

### 関数とシンボルの索引

静的監査の `symbols` に、関数の束縛、呼び出しと値としての参照、`source()` のリンクが入ります。定義の `scope` は囲んでいる関数のキーです。順序と環境を確定できるトップレベルの `source()` は、その順序で束縛を結びます。条件付き、循環、評価環境が不明なリンクには理由を記録します。解決先が一つの関数呼び出しは `impact` の探索に加わります。形式は [symbols.schema.json](../inst/schema/symbols.schema.json) にあります。

同名定義の可視性、`source()` による上書き、未参照、複数ファイルからのグローバル代入は `evaluations` に3値で記録します。成立または判定不能の結果は `findings` にも出し、根拠となる定義や束縛のキーを付けます。未参照と、可視範囲が分かれた同名定義の重大度は `info` です。

### ラッパーから導出したI/O規則

たとえば `save_result <- function(x, path) saveRDS(x, path)` を定義して `save_result(x, "out.rds")` を呼ぶと、静的監査は呼び出し元に出力候補を記録します。`derived_rules` には導出元のI/Oキー、関数定義、パス式、分岐の有無が入り、呼び出し元のI/Oは `derived_rule` を参照します。ほかのラッパーを経由する場合も、参照先が一意なら `max_expansions` の範囲で規則を伝播します。

### 利用者定義のI/O規則

`.astr/rules.json` は `package::name` をキーにしたJSONオブジェクトです。組み込み規則と同じレコード形式を使います。パッケージに属さないプロジェクト内の関数は `project::名前` で宣言できます。

```json
{
  "project::save_result": {
    "package": "project",
    "name": "save_result",
    "argument": "path",
    "operation": "write",
    "resource": "data",
    "formals": ["x", "path"],
    "template": false,
    "literal_input": false,
    "runtime_target": null,
    "runtime_effect": null
  }
}
```

このファイルで追加した規則は静的監査で使います。形式は [rules.schema.json](../inst/schema/rules.schema.json) で定義しています。導出規則と一致したI/Oは1件にまとめ、両方の根拠を `rule_evidence` に記録します。食い違う場合は `rule_conflict` を `undetermined` とし、どちらの規則も確定した依存の根拠に使いません。規則の変更後は、既存のbaselineを更新する前に差分を確認してください。

### 起動条件を推論して足りない情報を調べる

```sh
astr infer . --output .astr/inferred.json
astr unresolved . --target scripts/main.R --output .astr/gaps.json
astr validate-declarations . --launch .astr/agent.json
astr index . --launch .astr/agent.json
astr check . --changed --launch .astr/agent.json
```

通常の静的解析でも自動推論が働きます。`infer` は認識した入口、絶対パスの変数、参照したマーカー、起動経路、関数の呼び出し元、推論の失敗を返します。推論結果は実行計画の引数には追加しません。規則が変わったため、旧版のインデックスと比較用ベースラインは更新が必要です。

- Rscript の `--file=` を `grep`、`sub` で取り出す式から入口を認識します。親ディレクトリをたどって固定名のマーカーを探す定型処理は、プロジェクト内だけを確認します。マーカーの追加と削除はキャッシュと差分確認に反映します。
- 名前付きベクトルやリストの名前、有限のループ、文字列の結合、単純な接頭辞や部分文字列の条件を追います。未知の関数が保持中の変数を間接的に変更しないと仮定した絶対パスの候補には、`when` に `inferred Rscript` が付きます。動的代入、再帰、展開上限、データや一時領域に依存するパスには未解決が残ります。
- 関数内の入出力は定義側に残します。呼び出し元でパスが具体化した場合は別の候補を追加し、`infer` の `specializations` で元の入出力 ID と対応させます。`unresolved` で定義側の残件と、呼び出し元ですでに情報が得られた箇所を区別できます。
- `system2` から Rscript と Quarto の起動候補を取り出します。引数を固定の一覧と照合する分岐はプロファイル別に示します。インデックスは起動対象の R スクリプトも関連先に含めます。外部コマンドの実行や Quarto 内部での入出力は未確認です。

エージェントはコードだけで決まらない条件だけを `--launch` に補います。次は引数なしの起動を選ぶ例です。`md5` は `infer` の `scripts` から転記します。

```json
{
  "settings": {"scripts/main.R": {"args": []}},
  "evidence": {
    "scripts/main.R": {
      "script": "scripts/main.R", "line": 17,
      "md5": "0123456789abcdef0123456789abcdef",
      "reason": "17行目の引数なしの分岐を対象にする"
    }
  }
}
```

`evidence` を付けると全項目に根拠が必要です。関数には関数名をキーにして定義元のファイル、開始行、`definitions` の `content_hash` を `definition_hash` として指定します。検査はソースのハッシュ、行の範囲、関数定義、仮引数、検出した入出力操作の整合を確認します。理由の正しさやパステンプレートの意味はエージェントが確認します。古い根拠は通常の解析でも拒否します。従来の根拠なしの宣言は引き続き使えますが、`validate-declarations` では受け付けません。

### 未解決の入出力を分類する

`astr unresolved .` は各項目の `classification.category` に分類、`classification.basis` にコード上の根拠を返します。`categories` は全件の内訳です。`--target scripts/main.R` を付けると指定ファイルに集計を絞れます。

| 分類 | 判断に使った手掛かり |
|---|---|
| `persistent_candidate` | 呼び出し元で具体化したパス、固定のパス成分、解決済みの候補 |
| `temporary` | `tempdir()`、既定の一時領域を使う `tempfile()`、そこから組み立てたパス |
| `runtime_dependent` | 起動引数、環境変数、関数引数、ループ変数、実行時の列挙や接続 |
| `mixed` | コピーや移動の両端、またはベクトル内で異なる分類 |
| `unknown` | 代入先が複数ある、展開上限に達したなど、分類する根拠が不足 |

分類は調査順を決めるための手掛かりです。ファイルが実際に残るか、操作が安全かは保証しません。`tempfile(tmpdir = ...)` は指定先を追います。関数の定義側に残る未解決箇所は `specialized` で既知の呼び出し元を確認できます。一時領域の操作も監査と終了判定に残します。

`scan` の未解決のパス、索引を使った `context` と `check --intent` の未解決項目にも同じ分類が付きます。`coverage.categories` は索引全体の集計で、表示上限や作業対象で絞った件数とは異なります。グラフでファイルの同一性を判断できなかった項目も含みます。

### 編集時の再解析

ファイル単位の要約に加え、Rscript の入口ごとに推論結果を保存します。呼び出し元、読み込むスクリプト、結合した入出力情報、起動条件、対象ファイル一覧、マーカーの有無が一致する場合は結果を再利用します。別の入口が同じヘルパーを使っていても、呼び出し元だけの変更なら他の入口の推論を再利用できます。索引の再計算範囲には、失われた依存や新しい競合を検出するための関連先も含みます。

旧版の索引を使っている場合は、比較の起点にしたい状態で `astr index .` を実行してください。編集中に実行すると比較の起点が変わります。編集をファイルに保存してから `astr check . --changed` を使います。同じ起点からキャッシュを使わず照合する場合は `astr check . --full --no-cache` を使います。

開発用チェックアウトでは、単発の静的解析コマンドに限りRの実行時コンパイルを既定で無効にします。`R_ENABLE_JIT` の明示設定とインストール済みパッケージの動作は維持します。

### 起動条件とプロジェクト固有のパス

`scan`、`plan`、`baseline`、`index`、`check`、現在のプロジェクトへの `context` に `--launch FILE` を指定すると、対象スクリプトを実行せずに、指定した起動条件と関数の規則を使えます。R API の `launch` には同じローカル JSON のパスか名前付きリストを渡します。指定を省くとプロジェクトルートを起点に起動条件を推論します。

```json
{
  "settings": {
    "scripts/plot.R": {
      "working_directory": ".",
      "args": ["seasonal"],
      "bindings": {"script_file": "{script}", "figures": "{root}/figures"}
    }
  },
  "path_helpers": {
    "project_root": {"formals": [], "path": "{root}"},
    "project_path": {"formals": ["base", "..."], "path": "{base}/{...}"}
  },
  "wrappers": {
    "save_plot": {
      "formals": ["plot", "stem", "folder"],
      "operation": "write", "resource": "plot",
      "paths": ["{folder}/{stem}.pdf", "{folder}/{stem}.png"]
    }
  }
}
```

この例では `save_plot(p, commandArgs(TRUE)[[1]], figures)` に対して `figures/seasonal.pdf` と `figures/seasonal.png` の2候補を返します。[宣言の形式](../inst/schema/launch.schema.json)と以下の制約に従います。

- `settings` のキーはルートからのスクリプト相対パスです。列挙範囲は変わりません。宣言は該当スクリプトを単独起動した場合の仮定で、ソース中の関数定義へは自動適用しません。作業ディレクトリの既定はルートです。`plan` も同じディレクトリと引数を採用し、計画側の設定と矛盾すれば停止します。
- `{root}`、`{script}`、`{cwd}` はそれぞれルート、起動ファイル、起動時の作業ディレクトリの絶対パスです。`bindings` で文字列またはその配列を宣言すると、値が分からなくなったときの仮定として使います。宣言と異なる代入や値の確定できない代入を検出した後は、その経路で当該の仮定を使いません。
- `path_helpers` と `wrappers` の名前には組み込み規則と重複しない非修飾関数名を使います。テンプレートは上記3変数と仮引数を展開します。末尾の `...` は残りの引数を `/` で結びます。テンプレートをRコードとして実行しません。引数の対応、添字、値が不明な経路には未解決理由が残ります。
- `commandArgs(TRUE)` の値と、`grep("^--file=", commandArgs(FALSE), value = TRUE)` から起動ファイルを得る定型式を扱います。実際の監査プロセスの引数は参照しません。未対応のパイプは診断に残し、ネイティブパイプの左辺で独立に確定できる絶対パスを候補に含めます。
- 比較条件の `inputs.parameters.launch_hash` と候補の `when` に宣言の利用を記録します。宣言を変えた場合は内容を確認してから比較元を更新してください。計画には引数が、監査には解決結果が保存されるため、秘密を含む値は指定しないでください。

### プロジェクトのポリシー

`.astr/policy.json` に、書き込みを許可するスクリプト、読み取り専用のパス、層の間で許可するデータの流れ、最終成果物を宣言できます。[JSON Schema](../inst/schema/policy.schema.json) に形式を定義しています。

```json
{
  "owners": {"results/": ["analysis.R"], "results/final.rds": ["report.R"]},
  "readonly": ["raw/"],
  "layers": {"raw": ["raw/"], "results": ["results/"]},
  "allowed_flows": [{"from": "raw", "to": "results"}],
  "targets": ["results/final.rds"],
  "entrypoints": ["report.R"],
  "forbid_equivalence": ["L2"]
}
```

パスはプロジェクトルートからの相対パスです。ディレクトリを指定するときは末尾に `/` を付けます。`owners` と `layers` では最も具体的な指定が適用され、`readonly` は所有者の許可に優先します。`allowed_flows` は同一スクリプトの入力候補から出力候補への向きを指定します。層内の流れを許す場合も、その層から同じ層への向きを宣言します。

`targets` があれば、読み手の候補がない対象外の出力と、最終成果物の依存関係から到達しないスクリプトや出力が分かります。判定に必要な宣言がない場合は `undetermined` と、追加先の JSON Pointer が記録されます。`entrypoints` と `forbid_equivalence` の形式も検証します。ポリシーファイルの内容が変わったときは、変更を確認して baseline を作り直します。

`entrypoints` を宣言すると、静的監査は入口から `source()` の参照先と入力の生成元をたどります。到達範囲外のスクリプトは `outside_entrypoint_dependencies` で報告します。入口が見つからない場合や、到達したスクリプトの解析に未解決の箇所がある場合、範囲外の判定は `undetermined` になります。

### 関数とトップレベルの式の構造比較

`equivalence.classes` には、同じ構造を持つ関数やトップレベルの式を比較段階ごとにまとめます。`--equivalence L0,L1,L2` で必要な段階をカンマ区切りで指定します。既定では比較を行わず、ポリシーで禁止された段階は指定にかかわらず計算します。実際に使った段階は `inputs.parameters.equivalence_levels` に記録します。

- **L0** はコメントと空白を除くトークン列を比較します。
- **L1** は L0 に加えて、対応を静的に確定できるローカル変数と仮引数の名前をそろえます。
- **L2** は L1 に加えて、型と `NA`、`NaN`、`Inf` などの特殊値の種別を保ち、通常のリテラルの値を抽象化します。

条件分岐や動的な環境操作などで束縛の対応を決められない場合は、`equivalence.excluded` に理由を記録します。`--min-block-tokens N` でトップレベルの式の最小トークン数を指定できます。既定は8です。`forbid_equivalence` で宣言した段階の同値類は `forbidden_equivalence` として報告します。

### スクリプト・関数・パスの周辺情報

```sh
astr context 'script:analysis.R' --audit audit.json
astr context 'results/final.rds' --audit audit.json --format brief
```

`context` は上流・下流への経路、同じファイルへの書き込み候補、関連する指摘と同値類、未解決の判定に必要な入力を返します。実行監査に書き込みの観測があれば、その操作と版も参照できます。`--audit` を省略した場合は `--root` で指定したプロジェクト（既定は現在のディレクトリ）を確認し、索引があれば簡潔な形式で返します。

`impact` と保存済み監査への `context` は監査JSONの `traversal` に保存された上下流の索引を使います。索引を持たない旧形式の監査では、保存済みの依存関係とシンボルの記録から索引を組み立てます。

指定が複数に一致すると、無理に選ばず `candidates` に候補の種類とキーを返します。候補の `type` と `key` を `type:key` でつないで再指定できます。曖昧または未検出の場合の終了コードは2です。`--format brief` は、JSON と同じ事実を定型見出し付きの Markdown で出力します。[JSON Schema](../inst/schema/context.schema.json) に出力形式を定義しています。
