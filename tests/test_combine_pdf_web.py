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


def test_apply_order_changes_and_keeps_ties_in_name_order():
    # 添字 0,1,2 (名前順) に順番 3,1,2 -> 1,2,0
    assert web.apply_order([0, 1, 2], [3, 1, 2]) == [1, 2, 0]
    assert web.apply_order([0, 1, 2], [1, 1, 1]) == [0, 1, 2]


def test_merge_pdfs_order_and_page_count():
    data = [(FIX / n).read_bytes() for n in ("01.pdf", "02.pdf", "03.pdf")]
    each = [len(PdfReader(io.BytesIO(d)).pages) for d in data]
    out = web.merge_pdfs([data[2], data[0], data[1]])
    assert len(PdfReader(io.BytesIO(out)).pages) == sum(each)


def test_max_files_is_99():
    assert web.MAX_FILES == 99
