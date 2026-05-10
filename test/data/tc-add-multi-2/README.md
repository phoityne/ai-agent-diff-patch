# tc-add-multi-2: 追加のみ・複数行（2箇所）

## 変更内容

- banana の後に mango・kiwi の2行を連続追加（1箇所目）
- date の後に lemon・lime の2行を連続追加（2箇所目）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
