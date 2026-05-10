# tc-mix-multi-1: 混在・複数行（追加1・削除1・変更1）

## 変更内容

- banana・mango の2行を kiwi・lemon の2行に変更（変更×1箇所）
- elderberry の1行を削除（削除×1箇所、単独行だが他の複数行操作と同一hunk内）
- grape の後に nectarine・orange の2行を追加（追加×1箇所）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
