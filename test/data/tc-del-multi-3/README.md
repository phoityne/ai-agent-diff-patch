# tc-del-multi-3: 削除のみ・複数行（3箇所）

## 変更内容

- banana・mango の2行を連続削除（1箇所目）
- kiwi・lemon の2行を連続削除（2箇所目）
- nectarine・orange の2行を連続削除（3箇所目）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
