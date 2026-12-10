## astr による変更監査

作業前に、レビュー済みの `.astr/baseline.json` を使う。最初に baseline を作る場合は、現時点の指摘を人が確認した後で `astr baseline . --output .astr/baseline.json` を実行する。

変更後に `astr check . --baseline .astr/baseline.json --fail-on new` を実行する。終了コード `1` は新たに成立した警告または対応不明で抑止できない警告を示す。JSONの `warnings` で `blocking: true` の項目を確認する。

終了コード `2` が返ったら、JSONの `reasons` または標準エラーを確認する。policy や規則セットの変更は baseline の再作成と合わせて人が確認する。確認後に baseline を更新する。
