# /// script
# requires-python = ">=3.10"
# dependencies = ["pymupdf==2.3"]
# ///
"""Set the recall-count passages in the March 13 author manuscript."""

import hashlib
import subprocess
import tempfile
from collections import Counter
from pathlib import Path

import pymupdf as pdf

# PDF page, baseline of first and last replaced lines, anchor, linked words.
# The only source retained in this repository was the rendered author copy.
BLOCKS = [
    (1, 327.19, 408.48, "Nearly 40%", []),
    (2, 442.57, 633.84, "Worryingly", ["Hopkins", "2018"]),
    (8, 305.43, 377.16, "about 15%", ["SI 1.1", "Bawn et al.", "2012"]),
    (13, 609.89, 681.61, "730", ["Coppock and", "McClellan", "2019"]),
    (15, 115.58, 259.03, "Nearly 55%", ["SI 1.2", "Bawn et al.", "2012"]),
    (15, 378.57, 474.20, "62.5%", []),
    (16, 437.60, 509.33, "more than 40%", ["SI 1.3"]),
    (25, 460.88, 484.79, "more than 40%", []),
    (34, 466.98, 524.94, "0.97", []),
    (35, 559.27, 559.27, "Figure SI 1.3", []),
    (1, 195.71, 195.71, "March 13, 2025", []),
]
FIGURES = {
    34: "recalled_open_proportion",
    35: "number_recalled_state_proportion",
    36: "number_politicians_closed_proportion",
}
SHA = "5f87b81ae6315e94a84c76fcc3d9ef59b8ee4711ac89cd33f113a616236e842d"


def replace_text(doc, part, number, y, end, anchor, labels):
    page = doc[number - 1]
    box = pdf.Rect(65, y - 12, 547, end + 6)
    if anchor not in page.get_textbox(box):
        raise ValueError((number, anchor))
    lines = [
        line
        for b in part.get_text("dict", flags=0)["blocks"]
        for line in b["lines"]
    ]
    top = lines[0]["spans"][0]["origin"][1]
    last = lines[-1]["spans"][0]["origin"][1]
    # The new abstract occupies one more line, within the original gap.
    abstract = number == 1 and end > 300
    height = end - y + (13.55 if abstract else 0)
    if number < 34 and abs(last - top - height) > 0.1:
        raise ValueError(f"Passage no longer fits page {number}")
    left = 101.265 if abstract else 72
    width = 409.4 if abstract else 468
    clip = pdf.Rect(71.5, top - 18, 72 + width + 0.6, last + 5)
    shift = pdf.Point(left - 72, y - top)
    target = clip + (shift.x, shift.y, shift.x, shift.y)
    # Keep each original internal hyperlink and move it with its citation.
    links = [link for link in page.get_links() if box.intersects(link["from"])]
    targets = []
    for link, text in zip(links, labels, strict=True):
        (found,) = part.search_for(text)
        area = found + (shift.x, shift.y, shift.x, shift.y)
        targets.append((link["xref"], area * ~page.transformation_matrix))
        doc.xref_set_key(link["xref"], "Rect", "[1 1 2 2]")
    page = doc.reload_page(page)
    page.add_redact_annot(box, fill=False)
    page.apply_redactions(images=0, graphics=2 if number == 34 else 0)
    page.show_pdf_page(target, part.parent, part.number, clip=clip)
    for xref, area in targets:
        doc.xref_set_key(xref, "Rect", "[" + " ".join(map(str, area)) + "]")


def links(page):
    return Counter(
        (
            link["kind"],
            link.get("page"),
            link.get("nameddest"),
            link.get("uri"),
        )
        for link in page.get_links()
    )


def validate(source, result):
    expected = {row[0] for row in BLOCKS} | set(FIGURES)
    with pdf.open(source) as before, pdf.open(result) as after:
        changed = set()
        for i, (old, new) in enumerate(zip(before, after, strict=True), 1):
            if links(old) != links(new):
                raise ValueError(f"Link destinations changed on page {i}")
            if old.get_pixmap().samples != new.get_pixmap().samples:
                changed.add(i)
        if changed != expected or before.get_toc() != after.get_toc():
            raise ValueError(
                f"Check the outline and pages {changed ^ expected}"
            )


def build(root):
    ms = root / "ms"
    source = ms / "archive/2025-03-13.pdf"
    if hashlib.sha256(source.read_bytes()).hexdigest() != SHA:
        raise ValueError("Expected the March 13 author copy")
    with tempfile.TemporaryDirectory() as tmp:
        subprocess.run(
            [
                "pdflatex",
                "-halt-on-error",
                "-interaction=batchmode",
                "-output-directory",
                tmp,
                str(ms / "counts.tex"),
            ],
            check=True,
        )
        parts = pdf.open(Path(tmp) / "counts.pdf")
        doc = pdf.open(source)
        for part, block in zip(parts, BLOCKS, strict=True):
            replace_text(doc, part, *block)
        for number, stem in FIGURES.items():
            page = doc[number - 1]
            (old,) = page.get_image_info(xrefs=True)
            frame = pdf.Rect(old["bbox"])
            page.delete_image(old["xref"])
            page.insert_image(
                frame, filename=str(root / "figures" / (stem + ".png"))
            )
        output = Path(tmp) / "recall.pdf"
        doc.save(output, garbage=4, deflate=True)
        doc.close()
        parts.close()
        validate(source, output)
        (ms / "recall.pdf").write_bytes(output.read_bytes())


if __name__ == "__main__":
    build(Path(__file__).resolve().parents[1])
