"""combine_pdf_web.py の中身 (並べ替え・結合) のテスト."""
import io
import sys

import pymupdf
import pytest
from pypdf import PdfReader, PdfWriter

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


# ---------------------------------------------------------------- 並び順

def test_sort_by_name_is_natural_for_numbers():
    names = ["10.pdf", "2.pdf", "1.pdf", "page12.pdf", "page3.pdf", "a.pdf"]
    assert [names[i] for i in web.sort_by_name(names)] == [
        "1.pdf", "2.pdf", "10.pdf", "a.pdf", "page3.pdf", "page12.pdf"]


def test_sort_by_name_with_mixed_digit_positions_does_not_crash():
    """数字で始まる名前と文字で始まる名前，数字の有無が違う名前を混ぜても比べられる."""
    names = ["a.pdf", "1.pdf", "a1.pdf", "1a.pdf", "", "A.PDF"]
    assert sorted(web.sort_by_name(names)) == list(range(len(names)))


# ---------------------------------------------------------------- 結合のエラー

def _page_pdf(w=595, h=842, rotation=0, n=1, cropbox=None):
    doc = pymupdf.open()
    for _ in range(n):
        page = doc.new_page(width=w, height=h)
        if rotation:
            page.set_rotation(rotation)
        if cropbox:
            page.set_cropbox(pymupdf.Rect(*cropbox))
    data = doc.tobytes()
    doc.close()
    return data


def test_merge_pdfs_names_the_unreadable_file():
    good = _page_pdf()
    with pytest.raises(web.MergeError) as e:
        web.merge_pdfs([good, b"%PDF-1.4 broken"], names=["ok.pdf", "bad.pdf"])
    assert "bad.pdf" in str(e.value) and "ok.pdf" not in str(e.value)


def test_merge_pdfs_names_a_password_protected_file():
    w = PdfWriter()
    w.append(PdfReader(io.BytesIO(_page_pdf())))
    w.encrypt("secret")
    buf = io.BytesIO()
    w.write(buf)
    with pytest.raises(web.MergeError) as e:
        web.merge_pdfs([_page_pdf(), buf.getvalue()], names=["a.pdf", "locked.pdf"])
    assert "locked.pdf" in str(e.value)


def test_merge_pdfs_without_names_reports_the_position():
    with pytest.raises(web.MergeError) as e:
        web.merge_pdfs([_page_pdf(), b""])
    assert "2 番目" in str(e.value)


# ---------------------------------------------------------------- ページ番号

def _numbers(pdf_bytes):
    """各ページの (数字, 中心の x, 中心の y). 回転したページは表示の座標に直して返す."""
    out = []
    with pymupdf.open(stream=pdf_bytes, filetype="pdf") as doc:
        for page in doc:
            found = []
            for x0, y0, x1, y1, t, *_ in page.get_text("words"):
                if t.strip().lstrip("-").isdigit():
                    p = pymupdf.Point((x0 + x1) / 2, (y0 + y1) / 2) * page.rotation_matrix
                    found.append((t, p.x, p.y))
            out.append((found, page.rect))
    return out


def test_add_page_numbers_positions():
    data = _page_pdf()
    for pos, check in (("left", lambda x, w: x < w / 4),
                       ("center", lambda x, w: abs(x - w / 2) < 5),
                       ("right", lambda x, w: x > 3 * w / 4)):
        (found, rect), = _numbers(web.add_page_numbers(data, position=pos))
        assert [f[0] for f in found] == ["1"]
        assert check(found[0][1], rect.width), pos
        assert found[0][2] > rect.height * 0.9   # 下端


def test_add_page_numbers_start_and_first_number():
    out = web.add_page_numbers(_page_pdf(n=3), start_page=2, first_number=-1)
    nums = [[f[0] for f in found] for found, _ in _numbers(out)]
    assert nums == [[], ["-1"], ["0"]]


def test_add_page_numbers_start_beyond_last_page_is_an_error():
    with pytest.raises(ValueError, match="総ページ数"):
        web.add_page_numbers(_page_pdf(n=2), start_page=5)


@pytest.mark.parametrize("rotation", [0, 90, 180, 270])
def test_add_page_numbers_is_at_visual_bottom_center_when_rotated(rotation):
    (found, rect), = _numbers(web.add_page_numbers(_page_pdf(rotation=rotation)))
    assert [f[0] for f in found] == ["1"]
    assert abs(found[0][1] - rect.width / 2) < 5
    assert found[0][2] > rect.height * 0.9


def test_add_page_numbers_with_offset_cropbox():
    (found, rect), = _numbers(web.add_page_numbers(_page_pdf(cropbox=(50, 100, 500, 700))))
    assert [f[0] for f in found] == ["1"]
    assert abs(found[0][1] - rect.width / 2) < 5
    assert found[0][2] > rect.height * 0.9


def test_add_page_numbers_bottom_distance_is_kept_inside_the_page():
    """高さ 300pt のページに 100mm (283pt) を指定しても，番号は上端ではなくページの中に収まる."""
    (found, rect), = _numbers(web.add_page_numbers(_page_pdf(h=300), bottom_mm=100))
    assert [f[0] for f in found] == ["1"]
    assert rect.height * 0.4 < found[0][2] < rect.height * 0.6


def test_numbering_signature_ignores_other_settings_when_off():
    a = web.numbering_signature(False, 1, 1, "center", 10, 10.0)
    b = web.numbering_signature(False, 5, 9, "left", 20, 30.0)
    assert a == b
    assert web.numbering_signature(True, 1, 1, "center", 10, 10.0) != a
    assert (web.numbering_signature(True, 1, 1, "center", 10, 10.0)
            != web.numbering_signature(True, 2, 1, "center", 10, 10.0))


# ---------------------------------------------------------------- サムネイルの保存先

def test_cached_thumbnails_is_keyed_by_merge_id_and_width_not_by_the_pdf_bytes(monkeypatch):
    """画面を操作するたびに PDF 全体を読んで判定しない. 同じ通し番号・幅なら作り直さない."""
    calls = []
    real = web.render_thumbnails
    monkeypatch.setattr(web, "render_thumbnails", lambda b, w: (calls.append(w), real(b, w))[1])
    web.cached_thumbnails.clear()
    data = _page_pdf(n=2)
    a = web.cached_thumbnails(data, 1, 120)
    b = web.cached_thumbnails(data, 1, 120)       # 保存済み
    assert calls == [120] and a == b and len(a) == 2
    web.cached_thumbnails(data, 1, 200)           # 幅が違う
    web.cached_thumbnails(data, 2, 120)           # 結合し直した
    assert calls == [120, 200, 120]
