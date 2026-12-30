# -*- coding: utf-8 -*-
# 生成补充材料: eTable 1-4 -> supplement_v2.docx / .md (STROBE 详图已并入 Figure 1)
import io, os
import pandas as pd
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from docx import Document
from docx.shared import Pt, Inches
from docx.enum.text import WD_ALIGN_PARAGRAPH

BASE = r"D:\CHARLS\主观客观IC联合轨迹研究\主客观IC联合轨迹研究\强化分析\out"
RB = BASE + r"\rebuild"
OUT = r"D:\CHARLS\主观客观IC联合轨迹研究\主客观IC联合轨迹研究\新稿"

def hrci(hr, lo, hi):
    return "%.2f (%.2f\u2013%.2f)" % (hr, lo, hi)

def pfmt(p):
    if pd.isna(p): return "\u2014"
    return "<.001" if p < 0.001 else "%.3f" % p

def i2fmt(x):
    return "%d%%" % round(max(0, x))

GLAB = {"concordant_decline": "Concordant decline", "subj_only": "Subjective-only decline",
        "obj_only": "Objective-only decline", "stable": "Stable"}
GRPS = ["concordant_decline", "subj_only", "obj_only"]


# ================= 数据装载 =================
cox = pd.read_csv(RB + r"\cox_common_all.csv")
meta = pd.read_csv(RB + r"\meta_common_all.csv")
mclu = pd.read_csv(RB + r"\meta_common_cluster.csv")
sensm = pd.read_csv(RB + r"\sens_variants_meta.csv")
sensc = pd.read_csv(RB + r"\sens_variants_cohorts.csv")
t0m = pd.read_csv(RB + r"\meta_t0cov.csv")
fg = pd.read_csv(RB + r"\fg_common.csv")
mic = pd.read_csv(RB + r"\mi_v2_cohorts.csv")
mim = pd.read_csv(RB + r"\mi_v2_meta.csv")
ph = pd.read_csv(RB + r"\ph_common.csv")
ev = pd.read_csv(RB + r"\evalue_common.csv")
intm = pd.read_csv(RB + r"\interaction_mult_meta.csv")
reri = pd.read_csv(RB + r"\interaction_additive.csv")
inc = pd.read_csv(RB + r"\increment_c.csv")
smd = pd.read_csv(BASE + r"\hrs_halfsample_smd.csv")
cmp_ = pd.read_csv(BASE + r"\hrs_halfsample_compare.csv")

VARLAB = {"S1": "Decline threshold 0.25 \u00d7 SD of change distribution",
          "S2_baselineSD": "Baseline-SD threshold (0.5 \u00d7 SD of T0 score)",
          "S3_anchorT0": "T0-anchored standardisation",
          "S4_dropBMI": "Objective score excluding the BMI domain",
          "S5_complete4": "Complete four-domain objective scores at both waves",
          "S6_nativeADL": "Cohort-native ADL outcome definitions",
          "S7_right": "Event time at first positive wave (right edge)",
          "S7_old05": "Event time 0.5 y before first positive wave",
          "S8_anchor_baseSD": "T0-anchored standardisation + baseline-SD threshold (combined)",
          "S9_maskO": "Wave-matched objective-domain composition"}

# ================= 汇总 markdown =================
md = []
md.append("# Supplementary Online Content\n")
md.append("**Composition of Four-Year Change in Intrinsic Capacity Indicators and Subsequent Functional Difficulty in Three Ageing Cohorts**\n")
md.append("All estimates follow the model-3 covariate specification (demographics, lifestyle, comorbidity, self-rated health, urban/rural residence in CHARLS, and baseline subjective [S0] and objective [O0] levels) unless noted. Pooled estimates use DerSimonian\u2013Laird random-effects meta-analysis across cohorts.\n")



# ---- eMethods ----
EMETHODS = """## eMethods. Supplementary methods

**Indicator items.** Self-rated vision and hearing used 5- or 6-level responses (reverse-coded); depressive symptoms used the 8- or 10-item Center for Epidemiologic Studies Depression scale (sign-reversed). Grip strength used the dominant hand; gait speed used a timed walk (sign-reversed where recorded as time). Cognitive performance was the mean of z-standardised immediate word recall and serial-7s subtraction in CHARLS and HRS, and of immediate word recall and date orientation in ELSA; when only one test was available, that test alone was used. All three subjective domains were required non-missing; at least three of four objective domains were required. Body mass index was treated linearly (higher coded as better capacity) to preserve a harmonised four-domain objective score; sensitivity analyses excluding this domain and requiring complete four-domain scores are reported in eTable 2.

**Event times and censoring.** Event times were assigned to the midpoint between the last observed difficulty-free wave and the first positive wave; waves with missing outcome data contributed no observation time; non-events were censored at the last observed outcome wave or at death. Alternative conventions (first positive wave [right edge] and a fixed 0.5-year offset) were examined in sensitivity analyses (eTable 2).

**Cardiovascular outcomes.** Incident cardiovascular events (composite, stroke, heart disease) were constructed from the same harmonised follow-up structure as the functional outcomes, using cohort-specific self-reported physician diagnoses.

**Outcome-specific risk sets.** The ADL risk set required freedom from harmonised ADL difficulty at both T0 and T1. IADL analyses were conducted within the nested subsample additionally free of harmonised IADL difficulty at both waves (HRS, n = 3,563, 770 events; ELSA, n = 3,436, 641 events); participants with prevalent IADL difficulty at T0 or T1 (HRS, 319; ELSA, 142) contribute no IADL observation time.

**Multiple imputation.** Covariate missingness was minimal (0-0.6% per variable per cohort; ELSA had no missing covariates). Raw (unimputed) covariates were entered into chained-equations imputation (m = 20, 10 iterations, seed 20261229; logistic models for binary variables, predictive mean matching for continuous/ordinal variables), with the exposure group, baseline levels, outcome time and outcome event included in the imputation model but not themselves imputed; model-3 estimates were combined with Rubin's rules and pooled across cohorts (DerSimonian-Laird).

**Scoring comparison (post-registration exploratory).** With baseline levels S0 and O0 held constant separately, a model containing the fixed-weight composite change (dIC = [3dS + 4dO]/7; equal weights [dS + dO]/2 in sensitivity) was compared with a model in which change composition varied freely (dS and dO entered separately, algebraically equivalent to adding the composition term dS - dO). Inference used likelihood-ratio tests and 10-fold cross-validated concordance (eTable 5a). An earlier specification controlling only the composite baseline level (IC0) rather than S0 and O0 separately is shown for transparency in eTable 5a; estimates differ by specification, and the dual-baseline specification is the formal one.

**Change history beyond current levels (post-registration exploratory).** Models containing current (T1) subjective and objective levels were extended with dS, dO or both; likelihood-ratio tests and 10-fold cross-validated concordance quantify the increment of four-year change history beyond a current snapshot (eTable 5b).

**Inverse-probability-of-inclusion weighting.** Selection models estimated inclusion in the analytic sample among T0 respondents aged 50 years or older from T0 characteristics (age, sex, education, self-rated health, depressive symptoms, any ADL difficulty); weights equal 1/P(included), truncated at the 1st/99th percentiles (eTable 2j).

**Competing risks.** Fine-Gray subdistribution hazard models used the model-3 covariate set with all-cause death as the competing event. ELSA registry linkage covered deaths registered through 2012 only; analyses truncating ELSA follow-up at 2012 are reported in eTable 2k.

**Small-sample meta-analytic inference.** Hartung-Knapp-Sidik-Jonkman adjustment is reported only for cells with three contributing cohorts (ADL outcomes); with two cohorts (IADL outcomes) the adjustment has a single degree of freedom and yields uninterpretable intervals. Restricted-maximum-likelihood pooled estimates were identical to DerSimonian-Laird estimates to two decimal places in all cells.

**Latent class trajectory models.** Bivariate latent class linear mixed models jointly classified all available waves of S and O (random intercept, class-specific slopes; class number by BIC). Because post-T1 waves enter classification, these models characterise a level-plus-trend phenotype with potential future-information leakage and are reported only as supportive context (eTable 3).
"""
for _para in EMETHODS.split("\n\n"):
    md.append("\n" + _para + "\n")

# ---- eTable 1 ----
inc_r = cmp_[cmp_.included == True].iloc[0]; exc_r = cmp_[cmp_.included == False].iloc[0]
md.append("\n## eTable 1. HRS half-sample selection: included vs age-eligible excluded participants\n")
md.append("| Characteristic | Included (n=%s) | Excluded (n=%s) | SMD |" % (format(int(inc_r.n), ","), format(int(exc_r.n), ",")))
md.append("|---|---|---|---|")
rows = [("Age, mean (SD), y", "%.1f (%.1f)" % (inc_r.age_mean, inc_r.age_sd), "%.1f (%.1f)" % (exc_r.age_mean, exc_r.age_sd), smd[smd.variable=="age"].SMD.iloc[0]),
        ("Women, %", "%.1f" % inc_r.female_pct, "%.1f" % exc_r.female_pct, smd[smd.variable=="female"].SMD.iloc[0]),
        ("Education, mean level", "%.2f" % inc_r.educ_mean, "%.2f" % exc_r.educ_mean, smd[smd.variable=="educ"].SMD.iloc[0]),
        ("Self-rated health, mean", "%.2f" % inc_r.shlta_mean, "%.2f" % exc_r.shlta_mean, smd[smd.variable=="shlta"].SMD.iloc[0]),
        ("Depressive symptoms (CES-D), mean", "%.2f" % inc_r.cesd_mean, "%.2f" % exc_r.cesd_mean, smd[smd.variable=="cesd10"].SMD.iloc[0]),
        ("Any ADL difficulty, %", "%.1f" % inc_r.adl_any_pct, "%.1f" % exc_r.adl_any_pct, smd[smd.variable=="adla_any"].SMD.iloc[0]),
        ("Grip-strength data missing, %", "%.1f" % inc_r.grip_miss_pct, "%.1f" % exc_r.grip_miss_pct, np.nan)]
for a, b, c, s in rows:
    md.append("| %s | %s | %s | %s |" % (a, b, c, "\u2014" if pd.isna(s) else "%.2f" % s))
md.append("\nNote: included corresponds exactly to the analytic sample (n = %s); the 66 participants with no post-T1 observation and no recorded death are classified among the age-eligible excluded (total excluded n = %s). Grip-strength data are missing for %.1f%% of excluded participants, consistent with the rotating half-sample design of physical performance measurement.\n" % (format(int(inc_r.n), ","), format(int(exc_r.n), ","), exc_r.grip_miss_pct))

# ---- eTable 1b ----
sel = pd.read_csv(RB + r"\selection_charls_elsa.csv")
rsn = pd.read_csv(RB + r"\selection_reasons_charls_elsa.csv")
def selrow(coh):
    i = sel[(sel.cohort == coh) & (sel.included == True)].iloc[0]
    e = sel[(sel.cohort == coh) & (sel.included == False)].iloc[0]
    s = sel[(sel.cohort == coh) & sel.variable.notna()].set_index("variable").SMD
    return i, e, s
ci, ce, cs = selrow("CHARLS"); ei, ee, es = selrow("ELSA")
md.append("\n## eTable 1b. CHARLS and ELSA selection: included vs age-eligible excluded participants at T0\n")
md.append("| Characteristic | CHARLS included (n=%s) | CHARLS excluded (n=%s) | SMD | ELSA included (n=%s) | ELSA excluded (n=%s) | SMD |"
          % (format(int(ci.n), ","), format(int(ce.n), ","), format(int(ei.n), ","), format(int(ee.n), ",")))
md.append("|---|---|---|---|---|---|---|")
sel_rows = [
    ("Age, mean (SD), y", "%.1f (%.1f)" % (ci.age_mean, ci.age_sd), "%.1f (%.1f)" % (ce.age_mean, ce.age_sd), cs["age"], "%.1f (%.1f)" % (ei.age_mean, ei.age_sd), "%.1f (%.1f)" % (ee.age_mean, ee.age_sd), es["age"]),
    ("Women, %", "%.1f" % ci.female_pct, "%.1f" % ce.female_pct, cs["female"], "%.1f" % ei.female_pct, "%.1f" % ee.female_pct, es["female"]),
    ("Education, mean level", "%.2f" % ci.educ_mean, "%.2f" % ce.educ_mean, cs["educ"], "%.2f" % ei.educ_mean, "%.2f" % ee.educ_mean, es["educ"]),
    ("Self-rated health, mean", "%.2f" % ci.shlta_mean, "%.2f" % ce.shlta_mean, cs["shlta"], "%.2f" % ei.shlta_mean, "%.2f" % ee.shlta_mean, es["shlta"]),
    ("Depressive symptoms (CES-D), mean", "%.2f" % ci.cesd_mean, "%.2f" % ce.cesd_mean, cs["cesd10"], "%.2f" % ei.cesd_mean, "%.2f" % ee.cesd_mean, es["cesd10"]),
    ("Any ADL difficulty, %", "%.1f" % ci.adl_any_pct, "%.1f" % ce.adl_any_pct, cs["adla_any"], "%.1f" % ei.adl_any_pct, "%.1f" % ee.adl_any_pct, es["adla_any"]),
    ("Grip-strength data missing, %", "%.1f" % ci.grip_miss_pct, "%.1f" % ce.grip_miss_pct, np.nan, "%.1f" % ei.grip_miss_pct, "%.1f" % ee.grip_miss_pct, np.nan)]
for r in sel_rows:
    md.append("| %s | %s | %s | %s | %s | %s | %s |" % (r[0], r[1], r[2], "\u2014" if pd.isna(r[3]) else "%.2f" % r[3], r[4], r[5], "\u2014" if pd.isna(r[6]) else "%.2f" % r[6]))
rc = rsn[rsn.cohort == "CHARLS"].set_index("reason").pct; re_ = rsn[rsn.cohort == "ELSA"].set_index("reason").pct
md.append("\nNote: measured at T0 (CHARLS wave 1, ELSA wave 2); excluded = aged 50 years or older at T0 but not in the analytic sample. Exclusion reasons (mutually exclusive, cascade order)—CHARLS: incomplete IC at T0/T1, %.1f%%; no T1 participation, %.1f%%; ADL difficulty at T0/T1 (risk-set design), %.1f%%; zero post-T1 follow-up, %.1f%%. ELSA: no T1 participation, %.1f%%; incomplete IC, %.1f%%; ADL difficulty at T0/T1, %.1f%%; zero follow-up, %.1f%%. CES-D scales differ (CHARLS 0-30; ELSA 0-8). The ADL-difficulty contrast partly reflects the risk-set definition, which excludes prevalent cases by design.\n"
          % (rc["IC_incomplete"], rc["no_T1_participation"], rc["ADL_positive_T0T1"], rc["zero_followup"],
             re_["no_T1_participation"], re_["IC_incomplete"], re_["ADL_positive_T0T1"], re_["zero_followup"]))

# ---- eTable 2 ----
md.append("\n## eTable 2. Robustness and sensitivity analyses (model-3 specification)\n")
md.append("\n### 2a. Exposure/outcome definition variants, pooled HR (95% CI)\n")
md.append("| Variant | Outcome | Concordant decline | Subjective-only | Objective-only |")
md.append("|---|---|---|---|---|")
def cell(df, oc, g):
    r = df[(df.outcome == oc) & (df.group == g)]
    if not len(r): return "\u2014"
    r = r.iloc[0]
    return "%s; P=%s; I\u00b2=%s" % (hrci(r.pooled_HR, r.lo, r.hi), pfmt(r.p), i2fmt(r.I2))
m3 = meta[(meta.model == 3)]
s1 = m3[m3.k == 0.25]
for oc, ocl in [("ADL5", "ADL5"), ("IADL4", "IADL4")]:
    md.append("| %s | %s | %s | %s | %s |" % (VARLAB["S1"], ocl, cell(s1, oc, GRPS[0]), cell(s1, oc, GRPS[1]), cell(s1, oc, GRPS[2])))
for v in ["S2_baselineSD", "S3_anchorT0", "S4_dropBMI", "S5_complete4", "S6_nativeADL", "S7_right", "S7_old05", "S8_anchor_baseSD", "S9_maskO"]:
    sub = sensm[sensm.variant == v]
    ocs = ["adl"] if v.startswith("S7") or v == "S6_nativeADL" else ["adl", "iadl"]
    for oc in ocs:
        md.append("| %s | %s | %s | %s | %s |" % (VARLAB[v], oc.upper(), cell(sub, oc, GRPS[0]), cell(sub, oc, GRPS[1]), cell(sub, oc, GRPS[2])))
t0m3 = t0m[t0m.model == 3]
for oc in ["ADL5", "IADL4"]:
    md.append("| %s | %s | %s | %s | %s |" % ("Covariates measured at T0 (start of change window) instead of T1", oc, cell(t0m3, oc, GRPS[0]), cell(t0m3, oc, GRPS[1]), cell(t0m3, oc, GRPS[2])))

md.append("\n### 2b. Household cluster-robust variance, pooled model-3 HR\n")
md.append("| Outcome | Group | Pooled HR (95% CI), cluster-robust | I\u00b2 |")
md.append("|---|---|---|---|")
mc5 = mclu[mclu.k == 0.5]
for oc in ["ADL5", "IADL4"]:
    for g in GRPS:
        r = mc5[(mc5.outcome == oc) & (mc5.group == g)].iloc[0]
        md.append("| %s | %s | %s | %s |" % (oc, GLAB[g], hrci(r.pooled_HR, r.lo, r.hi), i2fmt(r.I2)))

md.append("\n### 2c. Fine-Gray subdistribution HRs (death as competing event; deaths after last observation timed at death)\n")
md.append("| Cohort | Outcome | Group | sHR (95% CI) | P | Deaths |")
md.append("|---|---|---|---|---|---|")
for _, r in fg.iterrows():
    md.append("| %s | %s | %s | %s | %s | %d |" % (r.cohort, r.outcome.upper(), GLAB[r.group],
              hrci(r.sHR, r.lo, r.hi), pfmt(r.p), r.n_death))
md.append("\nNote: death counts differ between ADL (908 in HRS) and IADL (791 in HRS) risk sets because the IADL risk set additionally requires freedom from IADL difficulty at both waves. Death times are approximated at death year − 0.5 (year-precision records); for approximately 10% of HRS competing events (93 ADL, 84 IADL) this approximation precedes the participant's last alive observation, and those competing events are timed at the last observation so that event times never precede the last alive observation.\n")

md.append("\n### 2d. Multiple imputation of raw covariates (m = 20) repeating model 3\n")
md.append("| Cohort | Outcome | Group | HR (95% CI) | P |")
md.append("|---|---|---|---|---|")
for _, r in mic.iterrows():
    md.append("| %s | %s | %s | %s | %s |" % (r.cohort, r.outcome.upper(), GLAB[r.group], hrci(r.HR, r.lo, r.hi), pfmt(r.p)))
md.append("\nPooled (DL): " + "; ".join("%s %s %s (P=%s, I\u00b2=%s)" % (r.outcome.upper(), GLAB[r.group],
          hrci(r.pooled_HR, r.lo, r.hi), pfmt(r.p), i2fmt(r.I2)) for _, r in mim.iterrows()) + "\n")

md.append("\n### 2e. Proportional-hazards tests (Schoenfeld residuals, model 3)\n")
md.append("| Cohort | Outcome | GLOBAL chi2 (df) | GLOBAL P | Terms with P<.05 |")
md.append("|---|---|---|---|---|")
for (c, o), sub in ph.groupby(["cohort", "outcome"]):
    g = sub[sub.term == "GLOBAL"].iloc[0]
    flagged = ", ".join("%s (P=%s)" % (r.term, pfmt(r.p)) for _, r in sub[(sub.term != "GLOBAL") & (sub.p < 0.05)].iterrows()) or "none"
    md.append("| %s | %s | %.1f (%d) | %s | %s |" % (c, o.upper(), g.chisq, g.df, pfmt(g.p), flagged))
md.append("\nNote: no trajectory-group term violated the proportional-hazards assumption in any cohort or outcome.\n")

md.append("\n### 2f. E-values for pooled model-3 estimates\n")
md.append("| Outcome | Group | HR | E-value (raw) | E-value (CI bound) | E-value (HR converted) | E-value (converted, CI bound) |")
md.append("|---|---|---|---|---|---|---|")
for _, r in ev.iterrows():
    md.append("| %s | %s | %.2f | %.2f | %s | %.2f | %s |" % (r.outcome, GLAB[r.group], r.HR, r.eval_raw,
              "\u2014" if pd.isna(r.eval_ci) else "%.2f" % r.eval_ci, r.eval_hrcommon,
              "\u2014" if pd.isna(r.eval_hrcommon_ci) else "%.2f" % r.eval_hrcommon_ci))
md.append("\nNote: raw E-values treat the HR as an approximate risk ratio. For these non-rare outcomes, HRs were additionally converted to approximate risk ratios using RR = (1 − 0.5^√HR)/(1 − 0.5^(1/√HR)) (VanderWeele & Ding 2017, Table 2) before applying the E-value formula.\n")

md.append("\n### 2g. Interaction tests\n")
md.append("Multiplicative (\u0394S \u00d7 \u0394O, continuous), pooled coefficients:\n")
md.append("| Outcome | Term | Pooled beta (95% CI) | P | I\u00b2 |")
md.append("|---|---|---|---|---|")
for _, r in intm.iterrows():
    md.append("| %s | %s | %.3f (%.3f\u2013%.3f) | %s | %s |" % (r.outcome.upper(), r.term, r.pooled_beta, r.lo, r.hi, pfmt(r.p), i2fmt(r.I2)))
md.append("\nAdditive interaction (RERI, delta method):\n")
md.append("| Cohort | Outcome | RERI (95% CI) | P | AP |")
md.append("|---|---|---|---|---|")
for _, r in reri.iterrows():
    md.append("| %s | %s | %.3f (%.3f\u2013%.3f) | %s | %.3f |" % (r.cohort, r.outcome.upper(), r.RERI, r["RERI_lo.V1"], r["RERI_hi.V1"], pfmt(r["RERI_p.V1"]), r.AP))

md.append("\n### 2h. Incremental discrimination (10-fold cross-validated concordance)\n")
md.append("| Cohort | Outcome | Model | C (apparent) | C (CV) | \u0394C (CV) vs base | LR P vs base |")
md.append("|---|---|---|---|---|---|---|")
MLAB = {"base": "Covariates + S0/O0", "plusS": "+\u0394S", "plusO": "+\u0394O", "plusSO": "+\u0394S+\u0394O", "grp4": "+4-group indicator"}
for _, r in inc.iterrows():
    md.append("| %s | %s | %s | %.3f | %.3f | %s | %s |" % (r.cohort, r.outcome.upper(), MLAB[r.model],
              r.C_apparent, r.C_cv, "\u2014" if r.model == "base" else "%+.4f" % r.deltaC_cv,
              "\u2014" if pd.isna(r.LR_p_vs_base) else pfmt(r.LR_p_vs_base)))

# ---- 2i. Decision-relevant contrasts (reference: objective-only decline) ----
ctm = pd.read_csv(RB + r"\contrast_vs_objonly_meta.csv")
ctc = pd.read_csv(RB + r"\contrast_vs_objonly_cohorts.csv")
md.append("\n### 2i. Decision-relevant contrasts, model-3 HR vs objective-only decline (pooled and by cohort)\n")
md.append("| Outcome | Group vs objective-only | Pooled HR (95% CI); P; I² | CHARLS | HRS | ELSA |")
md.append("|---|---|---|---|---|---|")
def ccell(df, oc, g, coh=None):
    r = df[(df.outcome == oc) & (df.group == g)]
    if coh is not None: r = r[r.cohort == coh]
    if not len(r): return "\u2014"
    r = r.iloc[0]
    return "%s" % hrci(r.HR if coh is not None else r.pooled_HR, r.lo, r.hi)
GLAB2 = {"concordant_decline": "Concordant decline", "subj_only": "Subjective-only decline", "stable": "Stable"}
for oc in ["ADL5", "IADL4"]:
    for g in ["concordant_decline", "subj_only", "stable"]:
        r = ctm[(ctm.outcome == oc) & (ctm.group == g)]
        pooled = "%s; P=%s; I²=%s" % (hrci(r.pooled_HR.iloc[0], r.lo.iloc[0], r.hi.iloc[0]), pfmt(r.p.iloc[0]), i2fmt(r.I2.iloc[0])) if len(r) else "—"
        md.append("| %s | %s | %s | %s | %s | %s |" % (oc, GLAB2[g], pooled,
                  ccell(ctc, oc, g, "CHARLS"), ccell(ctc, oc, g, "HRS"), ccell(ctc, oc, g, "ELSA")))

# ---- 2j. IPW ----
ipwm = pd.read_csv(RB + r"\ipw_meta.csv")
ipww = pd.read_csv(RB + r"\ipw_weights.csv")
md.append("\n### 2j. Inverse-probability-of-inclusion weighting, pooled model-3 HR\n")
md.append("| Outcome | Group | Pooled HR (95% CI); P; I² |")
md.append("|---|---|---|")
for _, r in ipwm.iterrows():
    md.append("| %s | %s | %s; P=%s; I²=%s |" % (r.outcome, GLAB[r.group], hrci(r.pooled_HR, r.lo, r.hi), pfmt(r.p), i2fmt(r.I2)))
wtxt = "; ".join("%s %d/%d (weight range %.2f-%.2f)" % (r.cohort, r.n_incl, r.n_frame, r.wt_min, r.wt_max) for _, r in ipww.iterrows())
md.append("\nNote: selection models estimated inclusion in the analytic sample among T0 respondents aged 50 years or older from T0 characteristics (age, sex, education, self-rated health, depressive symptoms, any ADL difficulty); weights = 1/P(included), truncated at the 1st/99th percentiles. Included/frame: %s.\n" % wtxt)

# ---- 2k. ELSA truncated at 2012 ----
e12 = pd.read_csv(RB + r"\elsa2012_meta.csv")
md.append("\n### 2k. ELSA follow-up truncated at 2012 (window with complete death registration), model-3 estimates\n")
md.append("| Outcome | Model | Group | HR (95% CI); P | Events | Deaths |")
md.append("|---|---|---|---|---|---|")
for _, r in e12.iterrows():
    md.append("| %s | %s | %s | %s; P=%s | %d | %d |" % (r.outcome.upper(),
              "Cox" if r.model.startswith("cox") else "Fine-Gray", GLAB[r.group],
              hrci(r.HR, r.lo, r.hi), pfmt(r.p), r.ev, r.n_death))

# ---- eTable 3 ----
md.append("\n## eTable 3. Exploratory multivariate latent class trajectory models (multlcmm)\n")
md.append("Bivariate latent class linear mixed models jointly classifying all available waves of S and O (random intercept, class-specific slopes; class number by BIC). Classification uses post-T1 waves (level-plus-trend phenotype; subject to future-information leakage; reported as supportive context only, not used for inference). Cox models for the concordant-declining class are adjusted for age, sex and education only (model-1 covariates); these estimates are exploratory and not part of the primary model-3 specification.\n")
md.append("| Cohort | Classes | Class sizes | Class slopes (S / O per wave) | ADL HR (95% CI) for concordant-declining class | BIC (ng=2 vs ng=1) |")
md.append("|---|---|---|---|---|---|")
md.append("| HRS | 2 (ng=3 not convergent) | stable 3599 / concordant-declining 349 | stable: +0.008 / \u22120.010; declining: \u22120.079 / \u22120.041 | 1.87 (1.58\u20132.20); P<.001 | 193 861 vs 195 837 |")
md.append("| ELSA | 2 (ng=3 not convergent) | stable 3238 / concordant-declining 478 | stable: +0.005 / \u22120.005; declining: \u22120.068 / \u22120.033 | 1.97 (1.71\u20132.27); P<.001 | 105 450 vs 106 536 |")
md.append("| CHARLS | ng=2 not convergent (objective measures at 3 waves only) | \u2014 | \u2014 | not estimable | \u2014 |")

# ---- eTable 4. Domain-matched cognition sub-analysis ----
cmm = pd.read_csv(RB + r"\cog_matched_meta.csv")
cmc = pd.read_csv(RB + r"\cog_matched_cohorts.csv")
cmv = pd.read_csv(RB + r"\cog_matched_coverage.csv")
md.append("\n## eTable 4. Domain-matched cognition sub-analysis: self-rated memory (subjective) vs cognitive test performance (objective), model-3 HR\n")
md.append("| Outcome | Group | Pooled HR (95% CI); P; I² | CHARLS | HRS | ELSA |")
md.append("|---|---|---|---|---|---|")
for oc in ["ADL5", "IADL4"]:
    for g in GRPS:
        r = cmm[(cmm.outcome == oc) & (cmm.group == g)]
        pooled = "%s; P=%s; I²=%s" % (hrci(r.pooled_HR.iloc[0], r.lo.iloc[0], r.hi.iloc[0]), pfmt(r.p.iloc[0]), i2fmt(r.I2.iloc[0])) if len(r) else "—"
        md.append("| %s | %s | %s | %s | %s | %s |" % (oc, GLAB[g], pooled,
                  ccell(cmc, oc, g, "CHARLS"), ccell(cmc, oc, g, "HRS"), ccell(cmc, oc, g, "ELSA")))
vtxt = ", ".join("%s %d/%d" % (r.cohort, r.n_complete, r.n_panel) for _, r in cmv.iterrows())
md.append("\nNote: four-group trajectory classification repeated within the cognition domain only (threshold 0.5 SD of the change distribution; same model-3 covariates plus baseline self-rated memory and cognitive-test z scores). Complete-pair coverage: %s.\n" % vtxt)

# ---- eTable 5. Post-registration exploratory analyses ----
cvs_c = pd.read_csv(RB + r"\composite_vs_streams_c.csv")
cvs_l = pd.read_csv(RB + r"\composite_vs_streams_lrt.csv")
cvh = pd.read_csv(RB + r"\current_vs_history_c.csv")
md.append("\n## eTable 5. Post-registration exploratory analyses\n")
md.append("\n### 5a. Fixed-weight composite change score vs freely varying composition (dual-baseline specification)\n")
md.append("| Cohort | Outcome | AIC (composite) | AIC (free composition) | C, CV (composite) | C, CV (free) | \u0394C, CV | Composition HR (95% CI) | LR P | LR P (equal weights) | LR P (baseline-composite-only spec) |")
md.append("|---|---|---|---|---|---|---|---|---|---|---|")
for _, r in cvs_l.iterrows():
    cc = cvs_c[(cvs_c.cohort == r.cohort) & (cvs_c.outcome == r.outcome)]
    aic_c = cc[cc.model == "comp"].AIC.iloc[0]; aic_d = cc[cc.model == "dual"].AIC.iloc[0]
    cv_c = cc[cc.model == "comp"].C_cv.iloc[0]; cv_d = cc[cc.model == "dual"].C_cv.iloc[0]
    md.append("| %s | %s | %.0f | %.0f | %.4f | %.4f | %+.4f | %s | %s | %s | %s |" % (
        r.cohort, r.outcome.upper(), aic_c, aic_d, cv_c, cv_d, cv_d - cv_c,
        hrci(r.HR_dDiff, r.lo, r.hi), pfmt(r.LR_p_dual_vs_comp),
        pfmt(r.LR_p_equal_weight), pfmt(r.LR_p_v1_spec)))
md.append("\nNote: all models include model-3 covariates, baseline subjective (S0) and objective (O0) levels, and the fixed-weight composite change (dIC = [3dS + 4dO]/7); the free-composition model enters dS and dO separately. Composition HR is per 1-unit increase in dS - dO (higher values = relatively preserved subjective indicators and relatively greater objective-stream deterioration); P values are likelihood-ratio tests. The baseline-composite-only specification (controlling IC0 instead of S0 and O0 separately) is shown for transparency only; estimates are specification-sensitive and the dual-baseline specification is the formal one. C, CV = 10-fold cross-validated concordance.\n")
md.append("\n### 5b. Four-year change history beyond current (T1) capacity levels\n")
md.append("| Cohort | Outcome | Model | AIC | C (apparent) | C (CV) | \u0394C (CV) vs base | LR P vs base |")
md.append("|---|---|---|---|---|---|---|---|")
HLAB = {"base": "T1 levels (S1 + O1) + covariates", "plusS": "+ subjective change (dS)",
        "plusO": "+ objective change (dO)", "plusSO": "+ both change scores"}
for _, r in cvh.iterrows():
    md.append("| %s | %s | %s | %.0f | %.4f | %.4f | %s | %s |" % (
        r.cohort, r.outcome.upper(), HLAB[r.model], r.AIC, r.C_apparent, r.C_cv,
        "\u2014" if r.model == "base" else "%+.4f" % r.deltaC_cv_vs_base,
        "\u2014" if pd.isna(r.LR_p_vs_base) else pfmt(r.LR_p_vs_base)))
md.append("\nNote: base model contains current (T1) subjective and objective levels plus model-3 covariates; change scores are dS, dO (T1 - T0). All models use the same sample within each cohort-outcome pair. This analysis differs from eTable 2h, which benchmarks increments over baseline (T0) levels.\n")

io.open(OUT + r"\supplement_v3.md", "w", encoding="utf-8").write("\n".join(md))
print("supplement_v3.md saved, lines:", len(md))

# ================= docx =================
doc = Document()
st = doc.styles["Normal"]; st.font.name = "Times New Roman"; st.font.size = Pt(10)
def _set_three_line(t):
    """三线表：顶线/底线粗(1.5pt)，表头下横线细(0.5pt)，无竖线、无内部横线。"""
    from docx.oxml import OxmlElement
    from docx.oxml.ns import qn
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
    t = doc.add_table(rows=len(rows), cols=len(rows[0]))
    _set_three_line(t)
    for i, row in enumerate(rows):
        for j, v in enumerate(row):
            cellp = t.cell(i, j).paragraphs[0]
            run = cellp.add_run(str(v)); run.font.size = Pt(8.5)
            if i == 0: run.bold = True
    doc.add_paragraph("")
doc.add_heading("Supplementary Online Content", level=0)
doc.add_paragraph("Composition of Four-Year Change in Intrinsic Capacity Indicators and Subsequent Functional Difficulty in Three Ageing Cohorts")
doc.add_paragraph("All estimates follow the model-3 covariate specification unless noted. Pooled estimates use DerSimonian\u2013Laird random-effects meta-analysis across cohorts.")


doc.add_heading("eMethods. Supplementary methods", level=1)
for _para in EMETHODS.split("\n\n")[1:]:
    doc.add_paragraph(_para.replace("**", ""))
doc.add_heading("eTable 1. HRS half-sample selection: included vs age-eligible excluded participants", level=1)
rows = [["Characteristic", "Included (n=%s)" % format(int(inc_r.n), ","), "Excluded (n=%s)" % format(int(exc_r.n), ","), "SMD"]]
for a, b, c, s in [("Age, mean (SD), y", "%.1f (%.1f)" % (inc_r.age_mean, inc_r.age_sd), "%.1f (%.1f)" % (exc_r.age_mean, exc_r.age_sd), smd[smd.variable=="age"].SMD.iloc[0]),
        ("Women, %", "%.1f" % inc_r.female_pct, "%.1f" % exc_r.female_pct, smd[smd.variable=="female"].SMD.iloc[0]),
        ("Education, mean level", "%.2f" % inc_r.educ_mean, "%.2f" % exc_r.educ_mean, smd[smd.variable=="educ"].SMD.iloc[0]),
        ("Self-rated health, mean", "%.2f" % inc_r.shlta_mean, "%.2f" % exc_r.shlta_mean, smd[smd.variable=="shlta"].SMD.iloc[0]),
        ("Depressive symptoms (CES-D), mean", "%.2f" % inc_r.cesd_mean, "%.2f" % exc_r.cesd_mean, smd[smd.variable=="cesd10"].SMD.iloc[0]),
        ("Any ADL difficulty, %", "%.1f" % inc_r.adl_any_pct, "%.1f" % exc_r.adl_any_pct, smd[smd.variable=="adla_any"].SMD.iloc[0]),
        ("Grip-strength data missing, %", "%.1f" % inc_r.grip_miss_pct, "%.1f" % exc_r.grip_miss_pct, np.nan)]:
    rows.append([a, b, c, "\u2014" if pd.isna(s) else "%.2f" % s])
add_table(rows)
doc.add_paragraph("Note: included corresponds exactly to the analytic sample (n = %s); the 66 participants with no post-T1 observation and no recorded death are classified among the age-eligible excluded (total excluded n = %s). Grip-strength data are missing for %.1f%% of excluded participants, consistent with the rotating half-sample design of physical performance measurement." % (format(int(inc_r.n), ","), format(int(exc_r.n), ","), exc_r.grip_miss_pct))

doc.add_heading("eTable 1b. CHARLS and ELSA selection: included vs age-eligible excluded participants at T0", level=1)
rows = [["Characteristic", "CHARLS included (n=%s)" % format(int(ci.n), ","), "CHARLS excluded (n=%s)" % format(int(ce.n), ","), "SMD",
         "ELSA included (n=%s)" % format(int(ei.n), ","), "ELSA excluded (n=%s)" % format(int(ee.n), ","), "SMD"]]
for r in sel_rows:
    rows.append([r[0], r[1], r[2], "\u2014" if pd.isna(r[3]) else "%.2f" % r[3], r[4], r[5], "\u2014" if pd.isna(r[6]) else "%.2f" % r[6]])
add_table(rows)
doc.add_paragraph("Note: measured at T0. Exclusion reasons (cascade order)\u2014CHARLS: incomplete IC %.1f%%; no T1 participation %.1f%%; ADL difficulty at T0/T1 (risk-set design) %.1f%%; zero follow-up %.1f%%. ELSA: no T1 participation %.1f%%; incomplete IC %.1f%%; ADL difficulty at T0/T1 %.1f%%; zero follow-up %.1f%%. CES-D scales differ (CHARLS 0-30; ELSA 0-8). The ADL-difficulty contrast partly reflects the risk-set definition."
          % (rc["IC_incomplete"], rc["no_T1_participation"], rc["ADL_positive_T0T1"], rc["zero_followup"],
             re_["no_T1_participation"], re_["IC_incomplete"], re_["ADL_positive_T0T1"], re_["zero_followup"]))

doc.add_heading("eTable 2. Robustness and sensitivity analyses (model-3 specification)", level=1)
doc.add_heading("2a. Exposure/outcome definition variants, pooled HR (95% CI); P; I\u00b2", level=2)
rows = [["Variant", "Outcome"] + [GLAB[g] for g in GRPS]]
for oc in ["ADL5", "IADL4"]:
    rows.append([VARLAB["S1"], oc, cell(s1, oc, GRPS[0]), cell(s1, oc, GRPS[1]), cell(s1, oc, GRPS[2])])
for v in ["S2_baselineSD", "S3_anchorT0", "S4_dropBMI", "S5_complete4", "S6_nativeADL", "S7_right", "S7_old05", "S8_anchor_baseSD", "S9_maskO"]:
    sub = sensm[sensm.variant == v]
    ocs = ["adl"] if v.startswith("S7") or v == "S6_nativeADL" else ["adl", "iadl"]
    for oc in ocs:
        rows.append([VARLAB[v], oc.upper(), cell(sub, oc, GRPS[0]), cell(sub, oc, GRPS[1]), cell(sub, oc, GRPS[2])])
t0m3 = t0m[t0m.model == 3]
for oc in ["ADL5", "IADL4"]:
    rows.append(["Covariates measured at T0 (start of change window) instead of T1", oc, cell(t0m3, oc, GRPS[0]), cell(t0m3, oc, GRPS[1]), cell(t0m3, oc, GRPS[2])])
add_table(rows)

doc.add_heading("2b. Household cluster-robust variance, pooled model-3 HR", level=2)
rows = [["Outcome", "Group", "Pooled HR (95% CI), cluster-robust", "I\u00b2"]]
for oc in ["ADL5", "IADL4"]:
    for g in GRPS:
        r = mc5[(mc5.outcome == oc) & (mc5.group == g)].iloc[0]
        rows.append([oc, GLAB[g], hrci(r.pooled_HR, r.lo, r.hi), i2fmt(r.I2)])
add_table(rows)

doc.add_heading("2c. Fine-Gray subdistribution HRs", level=2)
rows = [["Cohort", "Outcome", "Group", "sHR (95% CI)", "P", "Deaths"]]
for _, r in fg.iterrows():
    rows.append([r.cohort, r.outcome.upper(), GLAB[r.group], hrci(r.sHR, r.lo, r.hi), pfmt(r.p), "%d" % r.n_death])
add_table(rows)
doc.add_paragraph("Note: death counts differ between ADL (908 in HRS) and IADL (791 in HRS) risk sets because the IADL risk set additionally requires freedom from IADL difficulty at both waves. Death times are approximated at death year − 0.5 (year-precision records); for approximately 10% of HRS competing events (93 ADL, 84 IADL) this approximation precedes the participant's last alive observation, and those competing events are timed at the last observation so that event times never precede the last alive observation.")

doc.add_heading("2d. Multiple imputation (m=20) repeating model 3", level=2)
rows = [["Cohort", "Outcome", "Group", "HR (95% CI)", "P"]]
for _, r in mic.iterrows():
    rows.append([r.cohort, r.outcome.upper(), GLAB[r.group], hrci(r.HR, r.lo, r.hi), pfmt(r.p)])
add_table(rows)
doc.add_paragraph("Pooled (DL): " + "; ".join("%s %s %s (P=%s, I\u00b2=%s)" % (r.outcome.upper(), GLAB[r.group],
      hrci(r.pooled_HR, r.lo, r.hi), pfmt(r.p), i2fmt(r.I2)) for _, r in mim.iterrows()))

doc.add_heading("2e. Proportional-hazards tests (Schoenfeld residuals, model 3)", level=2)
rows = [["Cohort", "Outcome", "GLOBAL chi2 (df)", "GLOBAL P", "Terms with P<.05"]]
for (c, o), sub in ph.groupby(["cohort", "outcome"]):
    g = sub[sub.term == "GLOBAL"].iloc[0]
    flagged = ", ".join("%s (P=%s)" % (r.term, pfmt(r.p)) for _, r in sub[(sub.term != "GLOBAL") & (sub.p < 0.05)].iterrows()) or "none"
    rows.append([c, o.upper(), "%.1f (%d)" % (g.chisq, g.df), pfmt(g.p), flagged])
add_table(rows)
doc.add_paragraph("Note: no trajectory-group term violated the proportional-hazards assumption in any cohort or outcome.")

doc.add_heading("2f. E-values for pooled model-3 estimates", level=2)
rows = [["Outcome", "Group", "HR", "E-value (raw)", "E-value (CI bound)", "E-value (HR converted)", "E-value (converted, CI bound)"]]
for _, r in ev.iterrows():
    rows.append([r.outcome, GLAB[r.group], "%.2f" % r.HR, "%.2f" % r.eval_raw,
                 "\u2014" if pd.isna(r.eval_ci) else "%.2f" % r.eval_ci, "%.2f" % r.eval_hrcommon,
                 "\u2014" if pd.isna(r.eval_hrcommon_ci) else "%.2f" % r.eval_hrcommon_ci])
doc.add_paragraph("Note: raw E-values treat the HR as an approximate risk ratio. For these non-rare outcomes, HRs were additionally converted to approximate risk ratios using RR = (1 − 0.5^√HR)/(1 − 0.5^(1/√HR)) (VanderWeele & Ding 2017, Table 2) before applying the E-value formula.")
add_table(rows)

doc.add_heading("2g. Interaction tests", level=2)
rows = [["Outcome", "Term", "Pooled beta (95% CI)", "P", "I\u00b2"]]
for _, r in intm.iterrows():
    rows.append([r.outcome.upper(), r.term, "%.3f (%.3f\u2013%.3f)" % (r.pooled_beta, r.lo, r.hi), pfmt(r.p), i2fmt(r.I2)])
add_table(rows)
rows = [["Cohort", "Outcome", "RERI (95% CI)", "P", "AP"]]
for _, r in reri.iterrows():
    rows.append([r.cohort, r.outcome.upper(), "%.3f (%.3f\u2013%.3f)" % (r.RERI, r["RERI_lo.V1"], r["RERI_hi.V1"]), pfmt(r["RERI_p.V1"]), "%.3f" % r.AP])
add_table(rows)

doc.add_heading("2h. Incremental discrimination (10-fold cross-validated concordance)", level=2)
rows = [["Cohort", "Outcome", "Model", "C (apparent)", "C (CV)", "\u0394C (CV) vs base", "LR P vs base"]]
for _, r in inc.iterrows():
    rows.append([r.cohort, r.outcome.upper(), MLAB[r.model], "%.3f" % r.C_apparent, "%.3f" % r.C_cv,
                 "\u2014" if r.model == "base" else "%+.4f" % r.deltaC_cv,
                 "\u2014" if pd.isna(r.LR_p_vs_base) else pfmt(r.LR_p_vs_base)])
add_table(rows)

doc.add_heading("2i. Decision-relevant contrasts, model-3 HR vs objective-only decline", level=2)
rows = [["Outcome", "Group vs objective-only", "Pooled HR (95% CI); P; I²", "CHARLS", "HRS", "ELSA"]]
for oc in ["ADL5", "IADL4"]:
    for g in ["concordant_decline", "subj_only", "stable"]:
        r = ctm[(ctm.outcome == oc) & (ctm.group == g)]
        pooled = "%s; P=%s; I²=%s" % (hrci(r.pooled_HR.iloc[0], r.lo.iloc[0], r.hi.iloc[0]), pfmt(r.p.iloc[0]), i2fmt(r.I2.iloc[0])) if len(r) else "—"
        rows.append([oc, GLAB2[g], pooled, ccell(ctc, oc, g, "CHARLS"), ccell(ctc, oc, g, "HRS"), ccell(ctc, oc, g, "ELSA")])
add_table(rows)

doc.add_heading("2j. Inverse-probability-of-inclusion weighting, pooled model-3 HR", level=2)
rows = [["Outcome", "Group", "Pooled HR (95% CI); P; I²"]]
for _, r in ipwm.iterrows():
    rows.append([r.outcome, GLAB[r.group], "%s; P=%s; I²=%s" % (hrci(r.pooled_HR, r.lo, r.hi), pfmt(r.p), i2fmt(r.I2))])
add_table(rows)
doc.add_paragraph("Note: weights = 1/P(included) from T0-characteristic selection models, truncated at the 1st/99th percentiles. Included/frame: %s." % wtxt)

doc.add_heading("2k. ELSA follow-up truncated at 2012 (complete death-registration window), model-3 estimates", level=2)
rows = [["Outcome", "Model", "Group", "HR (95% CI); P", "Events", "Deaths"]]
for _, r in e12.iterrows():
    rows.append([r.outcome.upper(), "Cox" if r.model.startswith("cox") else "Fine-Gray", GLAB[r.group],
                 "%s; P=%s" % (hrci(r.HR, r.lo, r.hi), pfmt(r.p)), int(r.ev), int(r.n_death)])
add_table(rows)

doc.add_heading("eTable 3. Exploratory multivariate latent class trajectory models (multlcmm)", level=1)
doc.add_paragraph("Bivariate latent class linear mixed models jointly classifying all available waves of S and O (random intercept, class-specific slopes; class number by BIC). Classification uses post-T1 waves (level-plus-trend phenotype; subject to future-information leakage; reported as supportive context only, not used for inference). Cox models for the concordant-declining class are adjusted for age, sex and education only (model-1 covariates); these estimates are exploratory and not part of the primary model-3 specification.")
rows = [["Cohort", "Classes", "Class sizes", "Class slopes (S/O per wave)", "ADL HR (95% CI), declining class", "BIC (ng=2 vs ng=1)"],
        ["HRS", "2 (ng=3 not convergent)", "stable 3599 / declining 349", "stable: +0.008/\u22120.010; declining: \u22120.079/\u22120.041", "1.87 (1.58\u20132.20); P<.001", "193 861 vs 195 837"],
        ["ELSA", "2 (ng=3 not convergent)", "stable 3238 / declining 478", "stable: +0.005/\u22120.005; declining: \u22120.068/\u22120.033", "1.97 (1.71\u20132.27); P<.001", "105 450 vs 106 536"],
        ["CHARLS", "ng=2 not convergent", "\u2014", "\u2014", "not estimable", "\u2014"]]
add_table(rows)

doc.add_heading("eTable 4. Domain-matched cognition sub-analysis: self-rated memory vs cognitive test performance, model-3 HR", level=1)
rows = [["Outcome", "Group", "Pooled HR (95% CI); P; I²", "CHARLS", "HRS", "ELSA"]]
for oc in ["ADL5", "IADL4"]:
    for g in GRPS:
        r = cmm[(cmm.outcome == oc) & (cmm.group == g)]
        pooled = "%s; P=%s; I²=%s" % (hrci(r.pooled_HR.iloc[0], r.lo.iloc[0], r.hi.iloc[0]), pfmt(r.p.iloc[0]), i2fmt(r.I2.iloc[0])) if len(r) else "—"
        rows.append([oc, GLAB[g], pooled, ccell(cmc, oc, g, "CHARLS"), ccell(cmc, oc, g, "HRS"), ccell(cmc, oc, g, "ELSA")])
add_table(rows)
doc.add_paragraph("Note: trajectory classification repeated within the cognition domain only; same model-3 covariates plus baseline self-rated memory and cognitive-test scores. Complete-pair coverage: %s." % vtxt)

doc.add_heading("eTable 5. Post-registration exploratory analyses", level=1)
doc.add_heading("5a. Fixed-weight composite change score vs freely varying composition (dual-baseline specification)", level=2)
rows = [["Cohort", "Outcome", "AIC (composite)", "AIC (free)", "C, CV (composite)", "C, CV (free)", "\u0394C, CV",
         "Composition HR (95% CI)", "LR P", "LR P (equal weights)", "LR P (baseline-composite-only spec)"]]
for _, r in cvs_l.iterrows():
    cc = cvs_c[(cvs_c.cohort == r.cohort) & (cvs_c.outcome == r.outcome)]
    aic_c = cc[cc.model == "comp"].AIC.iloc[0]; aic_d = cc[cc.model == "dual"].AIC.iloc[0]
    cv_c = cc[cc.model == "comp"].C_cv.iloc[0]; cv_d = cc[cc.model == "dual"].C_cv.iloc[0]
    rows.append([r.cohort, r.outcome.upper(), "%.0f" % aic_c, "%.0f" % aic_d, "%.4f" % cv_c, "%.4f" % cv_d,
                 "%+.4f" % (cv_d - cv_c), hrci(r.HR_dDiff, r.lo, r.hi), pfmt(r.LR_p_dual_vs_comp),
                 pfmt(r.LR_p_equal_weight), pfmt(r.LR_p_v1_spec)])
add_table(rows)
doc.add_paragraph("Note: all models include model-3 covariates, baseline subjective (S0) and objective (O0) levels, and the fixed-weight composite change (dIC = [3dS + 4dO]/7); the free-composition model enters dS and dO separately. Composition HR is per 1-unit increase in dS - dO (higher values = relatively preserved subjective indicators and relatively greater objective-stream deterioration); P values are likelihood-ratio tests. The baseline-composite-only specification (controlling IC0 instead of S0 and O0 separately) is shown for transparency only; estimates are specification-sensitive and the dual-baseline specification is the formal one. C, CV = 10-fold cross-validated concordance.")

doc.add_heading("5b. Four-year change history beyond current (T1) capacity levels", level=2)
rows = [["Cohort", "Outcome", "Model", "AIC", "C (apparent)", "C (CV)", "\u0394C (CV) vs base", "LR P vs base"]]
for _, r in cvh.iterrows():
    rows.append([r.cohort, r.outcome.upper(), HLAB[r.model], "%.0f" % r.AIC, "%.4f" % r.C_apparent, "%.4f" % r.C_cv,
                 "\u2014" if r.model == "base" else "%+.4f" % r.deltaC_cv_vs_base,
                 "\u2014" if pd.isna(r.LR_p_vs_base) else pfmt(r.LR_p_vs_base)])
add_table(rows)
doc.add_paragraph("Note: base model contains current (T1) subjective and objective levels plus model-3 covariates; change scores are dS, dO (T1 - T0). All models use the same sample within each cohort-outcome pair. This analysis differs from eTable 2h, which benchmarks increments over baseline (T0) levels.")

doc.save(OUT + r"\supplement_v3.docx")
print("supplement_v3.docx saved")
