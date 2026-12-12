# -*- coding: utf-8 -*-
"""生成 STROBE (cohort) 核对表: strobe_checklist.md + strobe_checklist.docx
按 manuscript_v2.md 定稿逐项标注报告位置。"""
import os
from docx import Document
from docx.shared import Pt, Inches

BASE = os.path.dirname(os.path.abspath(__file__))
TITLE = "STROBE Statement—Checklist of items that should be included in reports of cohort studies"
SUBTITLE = ("Subjective and Objective Indicator Streams of Intrinsic Capacity and Risk of Incident Functional Difficulty: "
            "A Harmonised Analysis of Three National Ageing Cohorts")

ITEMS = [
 ("1  Title and abstract", "(a) Indicate the study's design with a commonly used term in the title or the abstract",
  "Title (\u201cA Harmonised Analysis of Three National Ageing Cohorts\u201d) and Abstract (Design: \u201cHarmonised cohort analysis pooled by random-effects meta-analysis\u201d) state the cohort design"),
 ("", "(b) Provide in the abstract an informative and balanced summary of what was done and what was found",
  "Structured abstract (Background / Objective / Design / Setting / Subjects / Methods / Results / Conclusions)"),
 ("2  Background/rationale", "Explain the scientific background and rationale for the investigation being reported",
  "Introduction, paragraphs 1\u20132 (WHO IC framework; ICOPE questionnaire-first architecture; unknown prognostic relationship of the two streams)"),
 ("3  Objectives", "State specific objectives, including any prespecified hypotheses",
  "Introduction, final paragraph (three explicit hypotheses: graded association; additive structure with chance-level overlap; functional-outcome specificity)"),
 ("4  Study design", "Present key elements of study design early in the paper",
  "Methods, \u201cStudy Design and Data Sources\u201d (harmonised three-cohort design; landmark analysis anchored at T1; cohorts pooled by random-effects meta-analysis)"),
 ("5  Setting", "Describe the setting, locations, and relevant dates, including periods of recruitment, exposure, follow-up, and data collection",
  "Methods, \u201cStudy Design and Data Sources\u201d (CHARLS 2011\u20132023; HRS 2006/2008\u20132020; ELSA 2004/2005\u20132022/2023; T0/T1 windows and follow-up waves per cohort)"),
 ("6  Participants", "(a) Give the eligibility criteria, and the sources and methods of selection of participants. Describe methods of follow-up",
  "Methods, \u201cParticipants\u201d (six-step uniform eligibility cascade); Results Figure 1 (stepwise counts and reasons); outcome follow-up from harmonised wave files"),
 ("", "(b) For matched studies, give matching criteria and number of exposed and unexposed",
  "Not applicable (no matching)"),
 ("7  Variables", "Clearly define all outcomes, exposures, predictors, potential confounders, and effect modifiers. Give diagnostic criteria, if applicable",
  "Methods \u201cMeasurement of Subjective and Objective Indicator Streams\u201d (exposures), \u201cJoint Trajectory Groups\u201d (thresholds), \u201cOutcomes\u201d (ADL5/IADL4 harmonised definitions, CVD specificity outcomes, competing-risk handling), \u201cCovariates\u201d (M1\u2013M3 sets)"),
 ("8  Data sources/measurement", "For each variable of interest, give sources of data and details of methods of assessment (measurement). Describe comparability of assessment methods if there is more than one group",
  "Methods, \u201cStudy Design and Data Sources\u201d (harmonised data products: Harmonized CHARLS D, RAND HRS 1992\u20132022 v2, Harmonized ELSA H); \u201cMeasurement of Subjective and Objective Indicator Streams\u201d (item-level harmonisation; wave-specific z-standardisation; cohort-specific cognitive test batteries noted)"),
 ("9  Bias", "Describe any efforts to address potential sources of bias",
  "Methods \u201cStatistical Analysis\u201d (sensitivity battery); Results \u201cParticipant Selection and Characteristics\u201d + eTables 1/1b (selection comparisons), eTable 2j (inverse-probability weighting), eTable 2k (ELSA death-ascertainment window); outcome-specificity analyses (CVD null)"),
 ("10  Study size", "Explain how the study size was arrived at",
  "Eligibility cascade applied to all age-eligible respondents (no sample-size calculation; fixed cohorts); Results Figure 1 (n = 12 375 analytic sample, 3 444 ADL events)"),
 ("11  Quantitative variables", "Explain how quantitative variables were handled in the analyses. If applicable, describe which groupings were chosen and why",
  "Methods \u201cMeasurement of Subjective and Objective Indicator Streams\u201d (z scores within cohort and wave), \u201cJoint Trajectory Groups\u201d (primary threshold 0.5 SD of the cohort-specific change distribution; 0.25 SD and baseline-SD thresholds in sensitivity analyses)"),
 ("12  Statistical methods", "(a) Describe all statistical methods, including those used to control for confounding",
  "Methods \u201cStatistical Analysis\u201d (cohort-specific Cox models, nested adjustment M1\u2013M3; DL random-effects pooling with REML/HKSJ; prediction intervals)"),
 ("", "(b) Describe any methods used to examine subgroups and interactions",
  "Methods \u201cStatistical Analysis\u201d (continuous \u0394S\u00d7\u0394O multiplicative interaction; RERI with delta-method CIs)"),
 ("", "(c) Explain how missing data were addressed",
  "Methods (complete-IC eligibility; covariate missingness handled by indicator/median rules) and \u201cStatistical Analysis\u201d (multiple imputation, m = 20, repeating model 3; eTable 2d)"),
 ("", "(d) If applicable, explain how loss to follow-up was addressed",
  "Methods \u201cOutcomes\u201d (interval-midpoint event times; censoring at last observation or death; zero-follow-up exclusion); sensitivity analyses: inverse-probability-of-inclusion weighting (eTable 2j)"),
 ("", "(e) Describe any sensitivity analyses",
  "Methods \u201cStatistical Analysis\u201d (threshold, standardisation, domain composition, outcome definition, event-time, T0-covariate, Fine-Gray, multiple imputation, PH tests, E-values, IPW, ELSA truncation, domain-matched cognition); supplement eTables 2a\u20132k and eTable 4"),
 ("13  Participants", "(a) Report numbers of individuals at each stage of study\u2014eg numbers potentially eligible, examined for eligibility, confirmed eligible, included in the study, completing follow-up, and analysed",
  "Figure 1 (STROBE flow; per-cohort step counts)"),
 ("", "(b) Give reasons for non-participation at each stage",
  "Figure 1 (mutually exclusive exclusion reasons per cohort) and eTable 1b note; eTable 1 (HRS half-sample design)"),
 ("", "(c) Consider use of a flow diagram",
  "Figure 1 (flow diagram with per-stage counts and reasons)"),
 ("14  Descriptive data", "(a) Give characteristics of study participants (eg demographic, clinical, social) and information on exposures and potential confounders",
  "Table 1 (per-cohort baseline characteristics); eTables 1/1b (included vs excluded)"),
 ("", "(b) Indicate number of participants with missing data for each variable of interest",
  "eTables 1/1b (grip-strength missingness); eTable 4 note (domain-matched coverage); Methods (HRS half-sample design)"),
 ("", "(c) Summarise follow-up time (eg average and total amount)",
  "Results \u201cParticipant Selection and Characteristics\u201d (median follow-up 6.0/9.0/10.0 years by cohort)"),
 ("15  Outcome data", "Report numbers of outcome events or summary measures over time",
  "Results \u201cParticipant Selection and Characteristics\u201d (ADL 1 385/997/1 062; IADL 964/728; deaths 410/908/142); Table 3 (age-standardised cumulative incidence)"),
 ("16  Main results", "(a) Give unadjusted estimates and, if applicable, confounder-adjusted estimates and their precision (eg, 95% confidence interval). Make clear which confounders were adjusted for and why they were included",
  "Table 2 (M1/M2/M3 nested adjustment, all cells with 95% CI); Figure 2 (M3 with cohort estimates and prediction intervals); adjustment rationale in Methods \u201cCovariates\u201d"),
 ("", "(b) Report category boundaries when continuous variables were categorized",
  "Methods \u201cJoint Trajectory Groups\u201d (0.5 SD of change distribution; alternatives in eTable 2a)"),
 ("", "(c) If relevant, consider translating estimates of relative risk into absolute risk for a meaningful time period",
  "Table 3 (age-standardised cumulative incidence by group: concordant vs stable 27.5% vs 23.1% CHARLS, 29.7% vs 23.8% HRS, 29.3% vs 22.2% ELSA); Results \u201cAbsolute Risks\u201d"),
 ("17  Other analyses", "Report other analyses done\u2014eg analyses of subgroups and interactions, and sensitivity analyses",
  "Results \u201cOutcome Specificity\u201d, \u201cJoint Structure\u201d, \u201cIncrement Over the Objective Stream\u201d, \u201cDomain-Matched Cognition Sub-Analysis\u201d, \u201cRobustness Analyses\u201d; supplement eTables 2a\u20132k, eTables 3\u20134"),
 ("18  Key results", "Summarise key results with reference to study objectives",
  "Discussion, first paragraph (three main findings mapped to the three hypotheses)"),
 ("19  Limitations", "Discuss limitations of the study, taking into account sources of potential bias or imprecision. Discuss both direction and magnitude of any potential bias",
  "Discussion \u201cLimitations\u201d (four grouped limitations: selection [HRS half-sample design, unweighted analyses, IPW-reproduced estimates]; measurement [relative-to-peers change, non-domain-matched streams partially mitigated by the cognition sub-analysis, linear BMI coding, two-wave change as a noisy trajectory proxy, self-reported outcomes with interval-approximated event times]; statistical precision [imprecise heterogeneity with k = 2\u20133 cohorts, HKSJ-marginal ADL concordant-decline contrast, ELSA death linkage ending in 2012, IADL harmonisable only in HRS and ELSA]; residual confounding despite extensive adjustment and E-value robustness)"),
 ("20  Interpretation", "Give a cautious overall interpretation of results considering objectives, limitations, multiplicity of analyses, results from similar studies, and other relevant evidence",
  "Discussion \u201cInterpretation\u201d and \u201cImplications\u201d (risk-marker rather than screening-tool framing; multiplicity statement in Methods; comparison with prior IC and Yin et al. cognition literature)"),
 ("21  Generalisability", "Discuss the generalisability (external validity) of the study results",
  "Discussion \u201cLimitations\u201d (unweighted analyses; relative-to-peers exposure; analytic-sample generalisation); \u201cImplications\u201d (resource-limited settings)"),
 ("22  Funding", "Give the source of funding and the role of the funders for the present study and, if applicable, for the original study on which the present article is based",
  "Declarations \u2014 Funding/Support: \u201cStroke Prevention and Treatment Technology Research\u201d project [grant number WKZX2023CZ0303], Medical and Health Science and Technology Development Research Center, National Health Commission of China; funder role statement included"),
]

# ---------- markdown ----------
md = ["# " + TITLE, "", "*" + SUBTITLE + "*", "",
      "| Item | Recommendation | Location / Response |", "|---|---|---|"]
for no, rec, loc in ITEMS:
    md.append("| %s | %s | %s |" % (no, rec, loc.replace("|", "\\|")))
open(os.path.join(BASE, "strobe_checklist.md"), "w", encoding="utf-8").write("\n".join(md))

# ---------- docx ----------
doc = Document()
for sec in doc.sections:
    sec.top_margin = sec.bottom_margin = Inches(0.8)
    sec.left_margin = sec.right_margin = Inches(0.8)
st = doc.styles["Normal"]; st.font.name = "Times New Roman"; st.font.size = Pt(9)
doc.add_heading(TITLE, level=1)
doc.add_paragraph(SUBTITLE).runs[0].italic = True
t = doc.add_table(rows=1, cols=3); t.style = "Table Grid"
hdr = t.rows[0].cells
for j, h in enumerate(["Item", "Recommendation", "Location / Response"]):
    r = hdr[j].paragraphs[0].add_run(h); r.bold = True; r.font.size = Pt(9)
for no, rec, loc in ITEMS:
    cells = t.add_row().cells
    for j, v in enumerate([no, rec, loc]):
        r = cells[j].paragraphs[0].add_run(v); r.font.size = Pt(8.5)
doc.save(os.path.join(BASE, "strobe_checklist.docx"))
print("saved strobe_checklist.md / strobe_checklist.docx, items:", len(ITEMS))
