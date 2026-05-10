# tc-mix-multi-2: 混在・複数行（追加2・削除2・変更2）

## 変更内容

- banana・mango の2行を blueberry・blackberry の2行に変更（変更1箇所目）
- mango2・nectarine の2行を persimmon・quince の2行に変更（変更2箇所目）
- elderberry・fig のうち elderberry を削除（削除1箇所目）
- kiwi を削除（削除2箇所目）
- grape の後に guava を追加（追加1箇所目）
- honeydew の後に honeydew2 を追加（追加2箇所目）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
