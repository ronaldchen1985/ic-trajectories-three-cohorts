# -*- coding: utf-8 -*-
# Figure 1 (STROBE flow) & Figure 2 (M3 forest) — A&A double-column width redesign
# Design: 183 mm (7.2 in) wide, Arial, base 7 pt, minimum glyph >= 5 pt,
# no in-figure titles (captions live in the manuscript), uniform gutters.
import os
import pandas as pd
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch
from matplotlib.transforms import blended_transform_factory

base = r"D:\CHARLS\主观客观IC联合轨迹研究\主客观IC联合轨迹研究\强化分析\out\rebuild"
outdir = r"D:\CHARLS\主观客观IC联合轨迹研究\主客观IC联合轨迹研究\新稿"
qadir = os.path.join(outdir, "qa")
os.makedirs(qadir, exist_ok=True)

plt.rcParams.update({
    "font.family": "sans-serif",
    "font.sans-serif": ["Arial", "Helvetica", "DejaVu Sans"],
    "font.size": 7,
    "pdf.fonttype": 42,
    "ps.fonttype": 42,
    "svg.fonttype": "none",
    "figure.facecolor": "white",
    "axes.facecolor": "white",
    "savefig.facecolor": "white",
    "axes.edgecolor": "#333333",
    "text.color": "#111111",
    "axes.labelcolor": "#111111",
    "xtick.color": "#111111",
    "ytick.color": "#111111",
})

from audit_panel_alignment import require_matplotlib_panel_alignment, PanelAlignmentError

# ================= Figure 1: STROBE flow (v3, nested IADL subsamples) =================
flow = pd.read_csv(base + r"\strobe_flow_common.csv").drop_duplicates("cohort").set_index("cohort")
cols = ["t0", "age50", "both", "ic_complete", "adl5_free", "final", "iadl_risk"]
labels = [
    "Respondents at T0",
    "Aged \u226550 y at T0",
    "Participated at T0 and T1",
    "Complete subjective and\nobjective IC at both waves",
    "Free of harmonized ADL\ndifficulty at T0 and T1",
    "Analytic sample (\u22651 post-T1\nobservation or death)",
    "Also free of IADL difficulty\nat T0 and T1",
]
reasons = [
    "",
    "age <50 y",
    "no T1 participation",
    "incomplete IC assessment",
    "prevalent ADL difficulty\nat T0/T1",
    "no post-T1 observation\nand no death record",
    "prevalent IADL difficulty\nat T0/T1",
]
# IADL nested-subsample event counts (verified 2026-12-29 from panels_common.rds)
iadl_events = {"HRS": 770, "ELSA": 641}

fig1, axes = plt.subplots(1, 3, figsize=(7.2, 5.35))
fig1.subplots_adjust(left=0.02, right=0.98, top=0.93, bottom=0.03, wspace=0.18)

for ax, coh in zip(axes, ["CHARLS", "HRS", "ELSA"]):
    r = flow.loc[coh]
    has_iadl = coh in iadl_events
    ns = [int(r[c]) for c in cols[:6]]
    if has_iadl:
        ns.append(int(r["iadl_risk"]))
    ax.set_xlim(0, 1)
    ax.set_ylim(0, 1)
    ax.axis("off")
    ax.text(0.5, 0.997, coh, ha="center", va="top", fontsize=8, fontweight="bold")

    n_box = 7
    y0, dy = 0.915, 0.138
    bh = 0.042           # box half-height
    for i in range(n_box):
        y = y0 - i * dy
        if i == 6 and not has_iadl:
            # CHARLS: IADL not harmonisable — dashed placeholder
            ax.add_patch(FancyBboxPatch((0.05, y - bh), 0.62, 2 * bh,
                                        boxstyle="round,pad=0.004",
                                        fc="#F5F5F5", ec="#999999", lw=0.8, ls="--"))
            ax.text(0.36, y, "IADL not harmonisable\nacross waves; not pooled",
                    ha="center", va="center", fontsize=6, color="#666666",
                    linespacing=1.15, style="italic")
            continue
        last = (i == 6)
        ax.add_patch(FancyBboxPatch((0.05, y - bh), 0.62, 2 * bh,
                                    boxstyle="round,pad=0.004",
                                    fc="#E8F0E4" if last else "#EEF3F8",
                                    ec="#4A7A3A" if last else "#4A6B8A", lw=0.9))
        if last:
            ev = iadl_events[coh]
            ax.text(0.36, y + 0.024, f"n = {ns[i]:,}", ha="center", va="center",
                    fontsize=7, fontweight="bold", color="#2E5233")
            ax.text(0.36, y - 0.006, labels[i], ha="center", va="center",
                    fontsize=6, linespacing=1.1)
            ax.text(0.36, y - 0.030, f"IADL subsample; {ev} events",
                    ha="center", va="center", fontsize=5.8, color="#2E5233",
                    fontweight="bold")
        else:
            lab_lines = labels[i].split("\n")
            if len(lab_lines) == 1:
                ax.text(0.36, y + 0.013, f"n = {ns[i]:,}", ha="center", va="center",
                        fontsize=7, fontweight="bold", color="#17365D")
                ax.text(0.36, y - 0.016, labels[i], ha="center", va="center", fontsize=6.5)
            else:
                ax.text(0.36, y + 0.024, f"n = {ns[i]:,}", ha="center", va="center",
                        fontsize=7, fontweight="bold", color="#17365D")
                ax.text(0.36, y - 0.013, labels[i], ha="center", va="center",
                        fontsize=6.5, linespacing=1.15)
        if i > 0 and not (i == 6 and not has_iadl):
            ex = ns[i - 1] - ns[i]
            ytop_prev = y0 - (i - 1) * dy - bh
            ax.annotate("", xy=(0.36, y + bh), xytext=(0.36, ytop_prev),
                        arrowprops=dict(arrowstyle="-|>", color="#777777",
                                        lw=0.9, mutation_scale=9))
            ymid = (ytop_prev + y + bh) / 2
            ax.text(0.72, ymid + 0.018, f"\u2212{ex:,}", ha="left", va="center",
                    fontsize=6.5, fontweight="bold", color="#A33A3A")
            ax.text(0.72, ymid - 0.004, reasons[i], ha="left", va="top",
                    fontsize=5.5, color="#A33A3A", linespacing=1.05)

fig1.savefig(outdir + r"\figure1_strobe_flow_v3.png", dpi=300, bbox_inches="tight")
fig1.savefig(outdir + r"\figure1_strobe_flow_v3.pdf", bbox_inches="tight")
print("figure1 v3 saved")

# ================= Figure 2: forest plot (M3, k=0.5, DL) =================
cox = pd.read_csv(base + r"\cox_common_all.csv")
cox = cox[(cox.k == 0.5) & (cox.model == 3)]
meta = pd.read_csv(base + r"\meta_common_all.csv")
meta = meta[(meta.k == 0.5) & (meta.model == 3)]

groups = ["concordant_decline", "subj_only", "obj_only"]
glabels = {"concordant_decline": "Concordant decline",
           "subj_only": "Subjective-only decline",
           "obj_only": "Objective-only decline"}
outcomes = ["ADL5", "IADL4"]
olabels = {"ADL5": "ADL difficulty (5 common items)",
           "IADL4": "IADL difficulty (4 common items, HRS + ELSA)"}
colors = {"CHARLS": "#C0504D", "HRS": "#4F81BD", "ELSA": "#9BBB59"}
cohorts_of = {"ADL5": ["CHARLS", "HRS", "ELSA"], "IADL4": ["HRS", "ELSA"]}

fig2, axes2 = plt.subplots(1, 2, figsize=(7.2, 4.55), sharey=True)
fig2.subplots_adjust(left=0.155, right=0.85, top=0.90, bottom=0.155, wspace=0.55)

for ai, (ax, oc) in enumerate(zip(axes2, outcomes)):
    # Uniform 6-row grid per group in BOTH panels so labels can be shared:
    # header / CHARLS (blank for IADL4) / HRS / ELSA / Pooled / 95% PI
    rows = []
    for g in groups:
        rows.append(("header", g, None, None, None))
        for c in ["CHARLS", "HRS", "ELSA"]:
            rr = cox[(cox.cohort == c) & (cox.group == g) & (cox.outcome == oc)]
            if len(rr):
                rows.append(("cohort", c, rr.HR.iloc[0], rr.lo.iloc[0], rr.hi.iloc[0]))
            else:
                rows.append(("blank", c, None, None, None))
        pm = meta[(meta.group == g) & (meta.outcome == oc)]
        rows.append(("pooled", "Pooled", pm.pooled_HR.iloc[0], pm.lo.iloc[0], pm.hi.iloc[0]))
        rows.append(("pi", "95% PI", pm.pooled_HR.iloc[0], pm.pi_lo.iloc[0], pm.pi_hi.iloc[0]))

    n = len(rows)
    ys = np.arange(n)[::-1].astype(float)   # top row highest y

    for (kind, c, hr, lo, hi), y in zip(rows, ys):
        if kind in ("header", "blank"):
            continue
        if kind == "pi" and oc == "IADL4":
            # k=2, tau^2 = 0: PI would coincide with the CI; shown as dash
            ax.text(4.42, y, "\u2014", va="center", ha="left", fontsize=6)
            continue
        if kind == "cohort":
            ax.errorbar(hr, y, xerr=[[hr - lo], [hi - hr]], fmt="s", ms=4.5,
                        color=colors[c], ecolor=colors[c], capsize=1.6, lw=1.0,
                        markeredgewidth=1.0)
            if ai == 1:
                # 右面板（IADL）行无共享 y 轴文字标签，显式标注队列名（置于面板脊柱左侧间隙，避免与 CI 线相碰）
                from matplotlib.transforms import blended_transform_factory
                trans = blended_transform_factory(ax.transAxes, ax.transData)
                ax.text(-0.03, y, c, transform=trans, ha="right", va="center",
                        fontsize=6, color=colors[c], fontweight="bold", clip_on=False)
        elif kind == "pooled":
            ax.add_patch(plt.Polygon([[lo, y], [hr, y + 0.22], [hi, y], [hr, y - 0.22]],
                                     fc="#222222", ec="none"))
        elif kind == "pi":
            ax.plot([lo, hi], [y, y], color="#8A8A8A", lw=0.9, ls=":")
            for xend in (lo, hi):
                ax.plot([xend, xend], [y - 0.12, y + 0.12], color="#8A8A8A", lw=0.9)
        ax.text(4.42, y, f"{hr:.2f} ({lo:.2f}\u2013{hi:.2f})", va="center", ha="left",
                fontsize=6, fontweight="bold" if kind == "pooled" else "normal")

    if ai == 0:
        tick_pos, tick_lab = [], []
        for (kind, c, *_), y in zip(rows, ys):
            tick_pos.append(y)
            tick_lab.append(glabels[c] if kind == "header" else ("  " + c))
        ax.set_yticks(tick_pos)
        ax.set_yticklabels(tick_lab, fontsize=6.5)
        for tl, (kind, c, *_) in zip(ax.get_yticklabels(), rows):
            if kind == "header":
                tl.set_fontweight("bold")
                tl.set_fontstyle("italic")
                tl.set_fontsize(7)
            elif kind == "pi":
                tl.set_color("#666666")
    else:
        ax.tick_params(labelleft=False)

    # group separators (aligned across panels via shared y)
    rows_per_group = 6
    for gi in range(1, len(groups)):
        ax.axhline(n - gi * rows_per_group + 0.5, color="#DDDDDD", lw=0.7)

    ax.axvline(1, color="#000000", lw=0.8)
    ax.set_xscale("log")
    ax.set_xlim(0.7, 5.6)
    ax.set_xticks([0.75, 1, 1.5, 2, 3, 4])
    ax.set_xticklabels(["0.75", "1", "1.5", "2", "3", "4"], fontsize=6.5)
    ax.set_xlabel("Hazard ratio (95% CI), log scale", fontsize=7)
    ax.set_title(olabels[oc], fontsize=7.5, fontweight="bold", pad=6)
    ax.set_ylim(-0.6, n - 0.4)
    for s in ["top", "right", "left"]:
        ax.spines[s].set_visible(False)
    ax.tick_params(left=False)

    # header for HR text column
    ax.text(4.42, n - 0.75, "HR (95% CI)", fontsize=6.5, fontweight="bold",
            va="center", ha="left")

handles = [plt.Line2D([], [], marker="s", ls="", ms=4.5, color=colors[c],
                      markeredgewidth=1.0, label=c) for c in colors]
handles.append(plt.Line2D([], [], marker="D", ls="", ms=4.5, color="#222222",
                          label="Pooled (DerSimonian\u2013Laird)"))
handles.append(plt.Line2D([], [], ls=":", lw=0.9, color="#8A8A8A",
                          label="95% prediction interval"))
fig2.legend(handles=handles, loc="lower center", ncol=5, frameon=False, fontsize=6.5,
            bbox_to_anchor=(0.5, 0.0), handletextpad=0.5, columnspacing=1.2)

fig2.savefig(outdir + r"\figure2_forest_m3_v3.png", dpi=300, bbox_inches="tight")
fig2.savefig(outdir + r"\figure2_forest_m3_v3.pdf", bbox_inches="tight")
print("figure2 v3 saved")

# ================= panel alignment gate =================
for name, f in [("figure1", fig1), ("figure2", fig2)]:
    try:
        rep = require_matplotlib_panel_alignment(
            f,
            json_out=os.path.join(qadir, f"{name}_panel_alignment.json"),
            overlay_svg=os.path.join(qadir, f"{name}_panel_alignment_overlay.svg"),
            tolerance_pt=1.5, strict=True,
        )
        print(f"{name}: panel alignment PASS")
    except PanelAlignmentError as e:
        print(f"{name}: panel alignment FAIL\n{e}")
        raise
