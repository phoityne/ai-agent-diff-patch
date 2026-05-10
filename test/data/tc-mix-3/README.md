# tc-mix-3: 混在・単一行（追加3・削除3・変更3）

## 変更内容

- banana → blackberry に変更（変更1箇所目）
- mango → mulberry に変更（変更2箇所目）
- raspberry → tangerine に変更（変更3箇所目）
- date を削除（削除1箇所目）
- kiwi を削除（削除2箇所目）
- persimmon を削除（削除3箇所目）
- elderberry の後に guava を追加（追加1箇所目）
- jackfruit の後に lime を追加（追加2箇所目）
- papaya の後に starfruit を追加（追加3箇所目）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
