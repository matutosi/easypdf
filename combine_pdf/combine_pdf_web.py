"""
PDF を結合する Streamlit アプリ (streamlit + pypdf + pandas).

4 つのタブで進める.

1. アップロード: PDF を選ぶ (最大 99 ファイル)
2. 結合順:       既定はファイル名順. 表の「順番」を書き換えると並べ替えられる
3. 結合:         結合を実行する
4. ダウンロード: 結合した PDF を受け取る

起動: streamlit run combine_pdf_web.py
"""

import datetime
import io

import pandas as pd
import streamlit as st
from pypdf import PdfReader, PdfWriter

MAX_FILES = 99


def sort_by_name(names):
    """ファイル名順 (大文字小文字を区別しない) に並べた添字を返す."""
    return sorted(range(len(names)), key=lambda i: (names[i].lower(), names[i]))


def apply_order(default_idx, orders):
    """「順番」の値で並べ替えた添字を返す.

    default_idx: 名前順に並べた添字. orders: それぞれの添字に付けた順番.
    同じ順番どうしは名前順のまま (安定ソート).
    """
    return [i for _, i in sorted(zip(orders, default_idx), key=lambda t: t[0])]


def merge_pdfs(streams):
    """PDF のバイト列を順に結合して，結合後のバイト列を返す."""
    writer = PdfWriter()
    for s in streams:
        writer.append(PdfReader(io.BytesIO(s)))
    out = io.BytesIO()
    writer.write(out)
    return out.getvalue()


def main():
    st.set_page_config(page_title="PDF 結合", layout="centered")
    st.title("PDF 結合")

    ss = st.session_state
    ss.setdefault("reset_n", 0)  # 「名前順に戻す」で表を作り直すための番号
    ss.setdefault("merged", None)

    tab_up, tab_order, tab_merge, tab_dl = st.tabs(
        ["1. アップロード", "2. 結合順", "3. 結合", "4. ダウンロード"]
    )

    # --- 1. アップロード ---
    with tab_up:
        uploaded = st.file_uploader(
            f"PDF ファイル (最大 {MAX_FILES} 個)",
            type=["pdf"],
            accept_multiple_files=True,
        )
        if len(uploaded) > MAX_FILES:
            st.error(f"{MAX_FILES} 個を超えています．先頭の {MAX_FILES} 個だけを使います．")
            uploaded = uploaded[:MAX_FILES]
        if uploaded:
            st.success(f"{len(uploaded)} 個の PDF を受け取りました．「2. 結合順」へ進んでください．")

    # アップロードの内容が変わったら，前回の結合結果は捨てる
    sig = tuple((f.name, f.size) for f in uploaded)
    if ss.get("sig") != sig:
        ss["sig"] = sig
        ss["merged"] = None
        ss["reset_n"] += 1

    names = [f.name for f in uploaded]
    default_idx = sort_by_name(names)
    order_idx = default_idx

    # --- 2. 結合順 ---
    with tab_order:
        if not uploaded:
            st.info("先に PDF をアップロードしてください．")
        else:
            st.caption("既定はファイル名順です．変えたいときは「順番」の数字を書き換えてください．")
            pages = []
            for f in uploaded:
                try:
                    pages.append(len(PdfReader(io.BytesIO(f.getvalue())).pages))
                except Exception:
                    pages.append(None)
            df = pd.DataFrame(
                {
                    "順番": range(1, len(default_idx) + 1),
                    "ファイル名": [names[i] for i in default_idx],
                    "ページ数": [pages[i] for i in default_idx],
                }
            )
            edited = st.data_editor(
                df,
                key=f"order_{ss['reset_n']}",
                hide_index=True,
                use_container_width=True,
                disabled=["ファイル名", "ページ数"],
                column_config={
                    "順番": st.column_config.NumberColumn(
                        min_value=1, max_value=MAX_FILES, step=1, required=True
                    )
                },
            )
            if st.button("ファイル名順に戻す"):
                ss["reset_n"] += 1
                ss["merged"] = None
                st.rerun()

            orders = edited["順番"].tolist()
            order_idx = apply_order(default_idx, orders)
            if len(set(orders)) != len(orders):
                st.warning("同じ順番があります．その間はファイル名順で並べます．")
            st.markdown("**結合する順**")
            st.markdown("\n".join(f"{n}. {names[i]}" for n, i in enumerate(order_idx, 1)))

    # --- 3. 結合 ---
    with tab_merge:
        if not uploaded:
            st.info("先に PDF をアップロードしてください．")
        else:
            st.write(f"{len(order_idx)} 個の PDF を，「2. 結合順」の順に結合します．")
            if st.button("結合する", type="primary"):
                try:
                    ss["merged"] = merge_pdfs([uploaded[i].getvalue() for i in order_idx])
                    ss["merged_at"] = datetime.datetime.now().strftime("%Y-%m-%d-%H-%M-%S")
                except Exception as e:
                    ss["merged"] = None
                    st.error(f"結合に失敗しました: {e}")
            if ss["merged"]:
                n = len(PdfReader(io.BytesIO(ss["merged"])).pages)
                st.success(f"結合しました (全 {n} ページ)．「4. ダウンロード」で受け取ってください．")

    # --- 4. ダウンロード ---
    with tab_dl:
        if ss["merged"]:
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
