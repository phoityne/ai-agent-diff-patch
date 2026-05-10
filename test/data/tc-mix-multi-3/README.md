# tc-mix-multi-3: 混在・複数行（追加3・削除3・変更3）

## 変更内容

### 変更（×3箇所）
- banana・mango の2行を blueberry・blackberry の2行に変更（変更1箇所目）
- orange・papaya の2行を watermelon・ximenia の2行に変更（変更2箇所目）
- strawberry の1行を starfruit・soursop の2行に変更（変更3箇所目、行数変化あり）

### 削除（×3箇所）
- elderberry を削除（削除1箇所目）
- kiwi を削除（削除2箇所目）
- （strawberry 削除は上記変更3箇所目に含む）

### 追加（×3箇所）
- grape の後に guava を追加（追加1箇所目）
- jackfruit の後に lime を追加（追加2箇所目）
- （starfruit・soursop 追加は上記変更3箇所目に含む）

## 試験手順

1. ai-agent-diff 01_old.txt 02_new.txt > 03_diff_result.txt を実行する。

2. ai-agent-patch 01_old.txt 03_diff_result.txt > 04_patch_result.txt を実行する。

3. ai-agent-diff 02_new.txt 04_patch_result.txt を実行し、差分がないことを確認する。

---
