# tc-add-2: 追加のみ（2箇所）

## 変更内容

- apple の後に mango を追加（1箇所目）
- date の後に kiwi を追加（2箇所目）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
