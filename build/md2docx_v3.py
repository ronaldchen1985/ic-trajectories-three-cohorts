# -*- coding: utf-8 -*-
"""manuscript_v3_EJE.md -> 投稿用 docx（python-docx, v3 版）
修复: 标题不依赖特定关键词; 内嵌 v3 图件与 v3 图题/alt text。"""
import re, os
from docx import Document
from docx.shared import Pt, Inches
from docx.enum.text import WD_ALIGN_PARAGRAPH, WD_LINE_SPACING
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

BASE = os.path.dirname(os.path.abspath(__file__))
import sys
SRC = sys.argv[1] if len(sys.argv) > 1 else os.path.join(BASE, "manuscript_v3_EJE.md")
OUT = sys.argv[2] if len(sys.argv) > 2 else os.path.join(BASE, "manuscript_v3_EJE.docx")

lines = open(SRC, encoding="utf-8").read().split("\n")

doc = Document()
for sec in doc.sections:
    sec.top_margin = sec.bottom_margin = Inches(1)
    sec.left_margin = sec.right_margin = Inches(1)
st = doc.styles["Normal"]
st.font.name = "Times New Roman"; st.font.size = Pt(12)
st.element.rPr.rFonts.set(qn("w:eastAsia"), "宋体")
pf = st.paragraph_format
pf.line_spacing_rule = WD_LINE_SPACING.ONE_POINT_FIVE
pf.space_after = Pt(6)

def add_runs(par, text):
    """解析 **bold** 与 *italic*"""
    for tok in re.split(r"(\*\*[^*]+\*\*|\*[^*]+\*)", text):
        if not tok: continue
        if tok.startswith("**") and tok.endswith("**"):
            r = par.add_run(tok[2:-2]); r.bold = True
        elif tok.startswith("*") and tok.endswith("*") and len(tok) > 2:
            r = par.add_run(tok[1:-1]); r.italic = True
        else:
            par.add_run(tok)

def add_par(text, size=None, bold=False, align=None, space_after=None):
    par = doc.add_paragraph()
    add_runs(par, text)
    if bold:
        for r in par.runs: r.bold = True
    if size:
        for r in par.runs: r.font.size = Pt(size)
    if align is not None: par.alignment = align
    if space_after is not None: par.paragraph_format.space_after = Pt(space_after)
    return par

def _set_three_line(t):
    """三线表：顶线/底线粗(1.5pt)，表头下横线细(0.5pt)，无竖线、无内部横线。"""
    tblPr = t._tbl.tblPr
    borders = OxmlElement("w:tblBorders")
    for edge, val, sz in (("top", "single", 12), ("left", "none", 0),
                          ("bottom", "single", 12), ("right", "none", 0),
                          ("insideH", "none", 0), ("insideV", "none", 0)):
        el = OxmlElement("w:" + edge)
        el.set(qn("w:val"), val)
        el.set(qn("w:sz"), str(sz))
        el.set(qn("w:space"), "0")
        el.set(qn("w:color"), "000000" if val == "single" else "auto")
        borders.append(el)
    tblPr.append(borders)
    for cell in t.rows[0].cells:
        tcPr = cell._tc.get_or_add_tcPr()
        tcB = OxmlElement("w:tcBorders")
        b = OxmlElement("w:bottom")
        b.set(qn("w:val"), "single")
        b.set(qn("w:sz"), "4")
        b.set(qn("w:space"), "0")
        b.set(qn("w:color"), "000000")
        tcB.append(b)
        tcPr.append(tcB)

def add_table(rows):
    """rows: list of list[str]; 第一行表头（三线表样式）"""
    ncol = max(len(r) for r in rows)
    t = doc.add_table(rows=len(rows), cols=ncol)
    t.alignment = WD_TABLE_ALIGNMENT.CENTER
    _set_three_line(t)
    for i, row in enumerate(rows):
        for j in range(ncol):
            cell = t.cell(i, j)
            txt = row[j] if j < len(row) else ""
            cp = cell.paragraphs[0]
            add_runs(cp, txt)
            for r in cp.runs:
                r.font.size = Pt(9)
                if i == 0: r.bold = True
    return t

i = 0
skip_meta = True
pending_table = []
def flush_table():
    global pending_table
    if pending_table:
        rows = []
        for r in pending_table:
            cells = [c.strip() for c in r.strip().strip("|").split("|")]
            if all(re.fullmatch(r":?-{2,}:?", c or "---") for c in cells):
                continue
            rows.append(cells)
        if rows: add_table(rows)
        pending_table = []

while i < len(lines):
    ln = lines[i]
    # 标题页（到 Abstract 之前）：标题 + 作者 block
    if skip_meta:
        if ln.startswith("## Abstract"):
            skip_meta = False
        else:
            if ln.startswith("# "):
                tp = add_par(ln[2:].strip(), size=16, bold=True, align=WD_ALIGN_PARAGRAPH.CENTER)
            elif ln.strip() and not ln.startswith("---"):
                add_par(ln.strip(), align=WD_ALIGN_PARAGRAPH.CENTER)
            i += 1; continue
    if ln.strip().startswith("|"):
        pending_table.append(ln); i += 1; continue
    else:
        flush_table()
    if not ln.strip():
        i += 1; continue
    if ln.startswith("### "):
        add_par(ln[4:].strip(), size=12, bold=True, space_after=4)
    elif ln.startswith("## "):
        h = ln[3:].strip()
        if h == "References":
            doc.add_page_break()
        elif h == "Tables":
            doc.add_page_break()
        add_par(h, size=14, bold=True, space_after=6)
    elif ln.startswith("---"):
        pass
    elif re.match(r"^\d+\.\s", ln) and "References" in "\n".join(lines[max(0,i-40):i]):
        m = re.match(r"^(\d+)\.\s+(.*)$", ln)
        par = doc.add_paragraph()
        par.paragraph_format.left_indent = Inches(0.35)
        par.paragraph_format.first_line_indent = Inches(-0.35)
        par.paragraph_format.line_spacing_rule = WD_LINE_SPACING.SINGLE
        par.paragraph_format.space_after = Pt(3)
        add_runs(par, m.group(1) + ". " + m.group(2))
        for r in par.runs: r.font.size = Pt(10)
    else:
        add_par(ln.strip())
    i += 1
flush_table()

# 嵌入图件 (v3)
doc.add_page_break()
add_par("Figures", size=14, bold=True)
for img, cap, alt in [
    ("figure1_strobe_flow_v3.png",
     "Figure 1. STROBE participant flow for the three cohorts, with stepwise exclusion counts and reasons; the nested IADL risk sets (participants additionally free of IADL difficulty at both waves: HRS, n = 3563, 770 events; ELSA, n = 3436, 641 events) are shown beneath the HRS and ELSA primary-outcome samples.",
     "Alt text: Flow diagram showing, for each of the three cohorts (CHARLS, HRS and ELSA), the number of participants assessed at the baseline wave and excluded step by step with reasons, down to the final analytic sample, with nested subsamples for the secondary IADL outcome in HRS and ELSA."),
    ("figure2_forest_m3_v3.png",
     "Figure 2. Forest plot of pooled model-3 hazard ratios for incident ADL (primary) and IADL (secondary) difficulty by joint trajectory group (reference: stable), with cohort-specific estimates and heterogeneity statistics; 95% prediction intervals are reported for ADL outcomes only; for IADL outcomes (k = 2 cohorts) the prediction interval is not interpretable and is shown as \u2014.",
     "Alt text: Forest plot with two panels (incident ADL difficulty and incident IADL difficulty). Each panel shows hazard ratios with 95% confidence intervals for subjective-only, objective-only and concordant decline versus the stable group: squares for cohort-specific estimates and diamonds for random-effects pooled estimates, with I-squared statistics and 95% prediction intervals where interpretable."),
]:
    path = os.path.join(BASE, img)
    doc.add_picture(path, width=Inches(6.3))
    doc.paragraphs[-1].alignment = WD_ALIGN_PARAGRAPH.CENTER
    cp = add_par(cap, size=9, space_after=2)
    cp.alignment = WD_ALIGN_PARAGRAPH.CENTER
    ap = add_par(alt, size=9, space_after=12)
    ap.alignment = WD_ALIGN_PARAGRAPH.CENTER

doc.save(OUT)
print("saved:", OUT)
