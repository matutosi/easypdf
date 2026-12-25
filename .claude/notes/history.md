# 進捗の履歴

## 2026-12-22 (まとめる前の「次にやること」)

### 次にやること

- **【要判断】Releases の `highlight_xlsx.exe` をどうするか**．
  `v2026.08.28` に添付したままで，リポジトリには元のコードが無い状態になっている．
  外すなら `gh release delete-asset v2026.08.28 highlight_xlsx.exe`．
  **手元の `highlight_xlsx/highlight_xlsx.exe` と `__pycache__` も残っている**
  (git 管理外なので `git rm` では消えない)．
- **急ぎのものは無い** (2026-08-28 時点)．バグは全部直し，テストは 81 passed で xfail は 0 件．
リファクタリングの案6つもすべて入れた．

- **`combine_pdf_web.py` は `opencv-python` が要る** (サムネイルの作成に使っている)．
  入っていない環境ではテストが skip される．requirements.txt も無い．
  `st.image` に置き換えれば依存を減らせる (未着手)．
- `R/` に移植したのは表抽出と文字抽出まで．`extract_text(layout = TRUE)` は突き合わせていない．
