# -*- coding: utf-8 -*-
"""cover_letter_Age_and_Ageing.md -> docx (简洁版: 段落+加粗)"""
import re, os
from docx import Document
from docx.shared import Pt, Inches

BASE = os.path.dirname(os.path.abspath(__file__))
SRC = os.path.join(BASE, "cover_letter_Age_and_Ageing.md")
OUT = os.path.join(BASE, "cover_letter_Age_and_Ageing.docx")

doc = Document()
for sec in doc.sections:
    sec.top_margin = sec.bottom_margin = Inches(1)
    sec.left_margin = sec.right_margin = Inches(1)
st = doc.styles["Normal"]
st.font.name = "Times New Roman"; st.font.size = Pt(11)

for ln in open(SRC, encoding="utf-8").read().split("\n"):
    t = ln.strip()
    if not t:
        continue
    if t.startswith("# "):
        doc.add_heading(t[2:], level=1)
        continue
    if t.startswith("## "):
        doc.add_heading(t[3:], level=2)
        continue
    par = doc.add_paragraph()
    for i, seg in enumerate(re.split(r"\*\*(.+?)\*\*", t)):
        if not seg:
            continue
        r = par.add_run(seg)
        r.bold = (i % 2 == 1)
doc.save(OUT)
print("saved:", OUT)
