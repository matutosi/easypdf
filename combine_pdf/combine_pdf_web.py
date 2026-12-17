"""
PDF を結合する Streamlit アプリ (streamlit + pypdf + PyMuPDF).

作業ごとに 5 つのタブで進める.

1. アップロード: PDF を選ぶ (最大 99 ファイル)
2. 結合順:       既定はファイル名順. 「▲」「▼」ボタンをマウスで押して並べ替える
3. 結合:         結合を実行する (オプションで，指定ページからページ番号を付ける)
4. プレビュー:   ページごとのサムネイル (幅を指定できる)
5. ダウンロード: 結合した PDF を受け取る

起動: streamlit run combine_pdf_web.py
"""

import datetime
import io
import re

import pymupdf  # PyMuPDF
import streamlit as st
from pypdf import PdfReader, PdfWriter

MAX_FILES = 99


def _natural_key(name):
    """拡張子を除いた名前を，数字のまとまりを数として比べるためのキーにする.

    "2.pdf" < "10.pdf" になる (文字列の比べ方では "10.pdf" が先になる).
    split の結果は「文字列, 数, 文字列, …」の順で必ず同じ型が同じ位置に並ぶ.
    """
    stem = re.sub(r"\.pdf$", "", name, flags=re.IGNORECASE).lower()
    return [int(t) if k % 2 else t for k, t in enumerate(re.split(r"(\d+)", stem))]


def sort_by_name(names):
    """ファイル名順 (大文字小文字を区別せず，数字は数の大小で) に並べた添字を返す."""
    return sorted(range(len(names)),
                  key=lambda i: (_natural_key(names[i]), names[i].lower(), names[i]))


def move(order, pos, delta):
    """order の pos 番目を delta (-1: 上へ, +1: 下へ) だけ動かした新しいリストを返す.

    端を越えるときは，そのままのリストを返す.
    """
    new = pos + delta
    if not (0 <= pos < len(order) and 0 <= new < len(order)):
        return list(order)
    out = list(order)
    out[pos], out[new] = out[new], out[pos]
    return out


class MergeError(Exception):
    """結合できなかったファイルの名前つきで知らせるための例外."""


def merge_pdfs(streams, on_progress=None, names=None):
    """PDF のバイト列を順に結合して，結合後のバイト列を返す.

    on_progress(済んだ数, 全体の数) を 1 ファイル結合するごとに呼ぶ (省略できる).
    names (streams と同じ長さのファイル名) を渡すと，読めないファイルがあったとき，
    そのファイル名を入れた MergeError にする (パスワード付き・壊れたファイルなど).
    """
    writer = PdfWriter()
    total = len(streams)
    for n, s in enumerate(streams, 1):
        try:
            writer.append(PdfReader(io.BytesIO(s)))
        except Exception as e:
            label = f"「{names[n - 1]}」" if names else f"{n} 番目のファイル"
            raise MergeError(
                f"{label}を読み込めません (パスワード付きか，壊れている可能性があります): "
                f"{type(e).__name__}: {e}") from e
        if on_progress:
            on_progress(n, total)
    out = io.BytesIO()
    writer.write(out)
    return out.getvalue()


PT_PER_MM = 72 / 25.4
DEFAULT_BOTTOM_MM = 10.0  # 下端からの既定の位置 (mm)

POSITIONS = {"下中央": "center", "下右": "right", "下左": "left"}


def add_page_numbers(pdf_bytes, start_page=1, first_number=1, position="center",
                     font_size=10, margin=20, bottom_mm=DEFAULT_BOTTOM_MM):
    """start_page (1 始まり) 以降のページの下部にページ番号を入れ，PDF のバイト列を返す.

    start_page のページに first_number を入れ，以降 1 ずつ増やす.
    start_page より前のページには番号を入れない.
    position は "left" / "center" / "right".
    bottom_mm はページの下端から番号の基準線までの距離 (mm). margin (pt) は左右の余白.
    ページの下半分に収まるよう，ページの高さの半分を超える距離は半分に切り詰める.
    start_page が総ページ数を超えるときは，番号が 1 つも入らないので ValueError にする.
    """
    with pymupdf.open(stream=pdf_bytes, filetype="pdf") as doc:
        if max(start_page, 1) > len(doc):
            raise ValueError(
                f"番号を付け始めるページ ({start_page}) が，結合後の総ページ数 ({len(doc)}) を超えています")
        for idx in range(max(start_page, 1) - 1, len(doc)):
            page = doc[idx]
            text = str(first_number + idx - (max(start_page, 1) - 1))
            w = pymupdf.get_text_length(text, fontname="helv", fontsize=font_size)
            rect = page.rect  # 回転を考慮した見た目の座標
            if position == "left":
                x = margin
            elif position == "right":
                x = rect.width - margin - w
            else:
                x = (rect.width - w) / 2
            y = rect.height - min(bottom_mm * PT_PER_MM, rect.height / 2)
            # 見た目の座標から，回転前の座標へ変換して挿入する
            pt = pymupdf.Point(x, y) * page.derotation_matrix
            page.insert_text(pt, text, fontname="helv", fontsize=font_size,
                             rotate=page.rotation, color=(0, 0, 0))
        return doc.tobytes()


def render_thumbnails(pdf_bytes, width):
    """各ページを幅 width (px) の PNG にして，バイト列のリストで返す.

    1 枚に連結しないので，ページ数が多くても画像の大きさの上限に当たらない.
    """
    images = []
    with pymupdf.open(stream=pdf_bytes, filetype="pdf") as doc:
        for page in doc:
            zoom = width / page.rect.width
            pix = page.get_pixmap(matrix=pymupdf.Matrix(zoom, zoom))
            images.append(pix.tobytes("png"))
    return images


@st.cache_data(show_spinner="サムネイルを作っています…")
def cached_thumbnails(_pdf_bytes, merged_id, width):
    """結合ごとの通し番号 merged_id と幅で保存する.

    先頭が _ の引数は保存先の判定に使われないので，画面を操作するたびに
    PDF 全体を読んで判定することがない. 結合し直すと merged_id が変わる.
    """
    return render_thumbnails(_pdf_bytes, width)


def numbering_signature(numbering, start, first, position, size, bottom):
    """ページ番号の設定を比べるための組. 番号を付けないときは，ほかの設定を見ない."""
    if not numbering:
        return (False,)
    return (True, int(start), int(first), position, int(size), float(bottom))


STALE_MSG = "ページ番号の設定が，結合したときと変わっています．反映するには，もう一度「結合する」を押してください．"


def _move_cb(pos, delta):
    ss = st.session_state
    ss["order"] = move(ss["order"], pos, delta)
    ss["merged"] = None


def _reset_cb(names):
    ss = st.session_state
    ss["order"] = sort_by_name(names)
    ss["merged"] = None


def main():
    st.set_page_config(page_title="PDF 結合", layout="centered")
    st.title("PDF 結合")

    ss = st.session_state
    ss.setdefault("merged", None)
    ss.setdefault("order", [])
    opts = None  # 「3. 結合」のページ番号の設定 (アップロード前は None)

    tab_up, tab_order, tab_merge, tab_prev, tab_dl = st.tabs(
        ["1. アップロード", "2. 結合順", "3. 結合", "4. プレビュー", "5. ダウンロード"]
    )

    # --- 1. アップロード ---
    with tab_up:
        uploaded = st.file_uploader(
            f"PDF ファイルを選んでください (最大 {MAX_FILES} 個)",
            type=["pdf"],
            accept_multiple_files=True,
        )
        if len(uploaded) > MAX_FILES:
            st.error(f"{MAX_FILES} 個を超えています．先頭の {MAX_FILES} 個だけを使います．")
            uploaded = uploaded[:MAX_FILES]
        if uploaded:
            st.success(f"{len(uploaded)} 個の PDF を受け取りました．「2. 結合順」へ進んでください．")

    names = [f.name for f in uploaded]

    # アップロードの内容が変わったら，並びを名前順に戻し，前回の結合結果は捨てる
    sig = tuple((f.name, f.size) for f in uploaded)
    if ss.get("sig") != sig:
        ss["sig"] = sig
        ss["order"] = sort_by_name(names)
        ss["merged"] = None
    order = ss["order"]

    # --- 2. 結合順 ---
    with tab_order:
        if not uploaded:
            st.info("先に PDF をアップロードしてください．")
        else:
            st.caption("既定はファイル名順です．変えたいときは，ファイル名の左のボタンを押してください．")
            st.button("ファイル名順に戻す", on_click=_reset_cb, args=(names,))
            for pos, i in enumerate(order):
                c_no, c_up, c_down, c_name = st.columns([1, 1, 1, 9], vertical_alignment="center")
                c_no.write(f"**{pos + 1}**")
                c_up.button("▲", key=f"up_{pos}", on_click=_move_cb, args=(pos, -1),
                            disabled=(pos == 0), help="1 つ上へ")
                c_down.button("▼", key=f"down_{pos}", on_click=_move_cb, args=(pos, 1),
                              disabled=(pos == len(order) - 1), help="1 つ下へ")
                c_name.write(names[i])

    # --- 3. 結合 ---
    with tab_merge:
        if not uploaded:
            st.info("先に PDF をアップロードしてください．")
        else:
            st.write(f"{len(order)} 個の PDF を，「2. 結合順」の順に結合します．")
            with st.expander("オプション: ページ番号"):
                numbering = st.checkbox("ページ番号を付ける", key="numbering")
                c1, c2 = st.columns(2)
                num_start = c1.number_input("番号を付け始めるページ (結合後の何ページ目から)",
                                            min_value=1, value=1, step=1, disabled=not numbering)
                num_first = c2.number_input("そのページに付ける番号", value=1, step=1,
                                            disabled=not numbering)
                c3, c4 = st.columns(2)
                num_pos = c3.selectbox("位置", list(POSITIONS), disabled=not numbering)
                num_size = c4.number_input("文字の大きさ (pt)", min_value=4, max_value=48,
                                           value=10, step=1, disabled=not numbering)
                num_bottom = st.number_input("下端からの位置 (mm) — ＋／－ボタンで調整",
                                             min_value=0.0, max_value=100.0,
                                             value=DEFAULT_BOTTOM_MM, step=1.0, format="%.2f",
                                             disabled=not numbering)
            opts = numbering_signature(numbering, num_start, num_first, num_pos, num_size, num_bottom)
            if st.button("結合する", type="primary"):
                bar = st.progress(0.0, text="結合を始めます…")

                def show(done, total):
                    bar.progress(done / total, text=f"結合中… {done} / {total} 個 ({names[order[done - 1]]})")

                try:
                    merged = merge_pdfs([uploaded[i].getvalue() for i in order], show,
                                        names=[names[i] for i in order])
                    if numbering:
                        merged = add_page_numbers(merged, int(num_start), int(num_first),
                                                  POSITIONS[num_pos], int(num_size),
                                                  bottom_mm=float(num_bottom))
                    ss["merged"] = merged
                    ss["merged_id"] = ss.get("merged_id", 0) + 1
                    ss["merged_pages"] = len(PdfReader(io.BytesIO(merged)).pages)  # 結合時に 1 回だけ数える
                    ss["merged_opts"] = opts
                    ss["merged_at"] = datetime.datetime.now().strftime("%Y-%m-%d-%H-%M-%S")
                except Exception as e:
                    ss["merged"] = None
                    st.error(f"結合に失敗しました: {e}")
                finally:
                    bar.empty()
            if ss["merged"]:
                n = ss["merged_pages"]
                st.success(f"結合しました (全 {n} ページ)．「4. プレビュー」で確認し，「5. ダウンロード」で受け取ってください．")
                if opts is not None and ss.get("merged_opts") != opts:
                    st.warning(STALE_MSG)

    # --- 4. プレビュー ---
    with tab_prev:
        if not ss["merged"]:
            st.info("まだ結合していません．「3. 結合」で結合してください．")
        else:
            if opts is not None and ss.get("merged_opts") != opts:
                st.warning(STALE_MSG)
            width = st.slider("サムネイルの幅 (px)", min_value=100, max_value=600, value=350)
            images = cached_thumbnails(ss["merged"], ss["merged_id"], width)
            per_row = max(1, 700 // width)
            for start in range(0, len(images), per_row):
                cols = st.columns(per_row)
                for k, img in enumerate(images[start:start + per_row]):
                    cols[k].image(img, caption=f"{start + k + 1}", width=width)

    # --- 5. ダウンロード ---
    with tab_dl:
        if ss["merged"]:
            if opts is not None and ss.get("merged_opts") != opts:
                st.warning(STALE_MSG)
            file_name = f"combined_{ss['merged_at']}.pdf"
            st.download_button(
                "結合した PDF をダウンロード",
                data=ss["merged"],
                file_name=file_name,
                mime="application/pdf",
            )
            st.caption(f"{file_name} ({len(ss['merged']) / 1024:.0f} KB)")
        else:
            st.info("まだ結合していません．「3. 結合」で結合してください．")


if __name__ == "__main__":
    main()
