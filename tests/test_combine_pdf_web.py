"""combine_pdf_web.py の中身 (並べ替え・結合) のテスト."""
import io
import sys

from pypdf import PdfReader

from conftest import ROOT

sys.path.insert(0, str(ROOT / "combine_pdf"))
import combine_pdf_web as web  # noqa: E402

FIX = ROOT / "combine_pdf"


def test_sort_by_name_ignores_case():
    assert web.sort_by_name(["b.pdf", "A.pdf", "a2.pdf"]) == [1, 2, 0]


def test_move_swaps_and_stops_at_edges():
    assert web.move([0, 1, 2], 1, -1) == [1, 0, 2]
    assert web.move([0, 1, 2], 1, 1) == [0, 2, 1]
    assert web.move([0, 1, 2], 0, -1) == [0, 1, 2]
    assert web.move([0, 1, 2], 2, 1) == [0, 1, 2]


def test_merge_pdfs_order_and_page_count():
    data = [(FIX / n).read_bytes() for n in ("01.pdf", "02.pdf", "03.pdf")]
    each = [len(PdfReader(io.BytesIO(d)).pages) for d in data]
    out = web.merge_pdfs([data[2], data[0], data[1]])
    assert len(PdfReader(io.BytesIO(out)).pages) == sum(each)


def test_max_files_is_99():
    assert web.MAX_FILES == 99


def test_thumbnails_one_png_per_page_even_with_many_pages():
    """旧版は縦に連結して JPEG の高さの上限を超えた. ページごとに分ければ起きない."""
    data = (FIX / "01.pdf").read_bytes()
    big = web.merge_pdfs([data] * 60)
    n = len(PdfReader(io.BytesIO(big)).pages)
    for width in (50, 293, 500):
        imgs = web.render_thumbnails(big, width)
        assert len(imgs) == n
        assert imgs[0][:8] == b"\x89PNG\r\n\x1a\n"


def test_merge_pdfs_reports_progress():
    data = (FIX / "01.pdf").read_bytes()
    calls = []
    web.merge_pdfs([data] * 3, lambda done, total: calls.append((done, total)))
    assert calls == [(1, 3), (2, 3), (3, 3)]
