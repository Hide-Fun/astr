## astr による変更監査

新しい作業の開始時に `astr index .` で比較元を記録する。
作業の途中で比較元を更新しない。
起動条件を宣言している場合は、索引作成、照会、チェックに同じ `--launch FILE` を渡す。
レビュー済みの `.astr/baseline.json` がある場合は、チェックに `--baseline .astr/baseline.json` を付ける。
最初に baseline を作る場合は、現時点の指摘を人が確認した後で `astr baseline . --output .astr/baseline.json` を実行する。

編集前に `astr context script:対象.R` または `astr context path:出力先` で書き手と読み手を確認する。
ファイル名を特定できても、書き手の有無は `writer.determination` で別に確認する。

編集のたびに `astr check . --changed --format compact` を実行し、完了前に `astr check . --full` で照合する。
作業ごとの宣言がある場合は、両方に `--intent .astr/task.json` を追加する。
終了コード `1` なら `warnings` の `blocking: true` と作業の違反を確認する。
既定では判定不能だけなら続行し、理由と未確認の範囲を作業報告に残す。

終了コード `2` が返ったら、JSONの `reasons` または標準エラーを確認する。policy や規則セットの変更は baseline の再作成と合わせて人が確認する。確認後に baseline を更新する。
