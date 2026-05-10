# tc-mod-multi-1: 変更のみ・複数行（1箇所）

## 変更内容

- banana・mango の2行を kiwi・lemon の2行に変更（1箇所）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
