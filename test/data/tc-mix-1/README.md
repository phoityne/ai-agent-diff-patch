# tc-mix-1: 混在・単一行（追加1・削除1・変更1）

## 変更内容

- banana → mango に変更（変更×1）
- date を削除（削除×1）
- fig の後に kiwi を追加（追加×1）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
