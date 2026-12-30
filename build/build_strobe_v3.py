# -*- coding: utf-8 -*-
"""生成 STROBE (cohort) 核对表 v3: strobe_checklist_v3.md + strobe_checklist_v3.docx
按 manuscript_v3_EJE.md 定稿逐项标注报告位置。"""
import os
from docx import Document
from docx.shared import Pt, Inches

BASE = os.path.dirname(os.path.abspath(__file__))
TITLE = "STROBE Statement—Checklist of items that should be included in reports of cohort studies"
SUBTITLE = ("Composition of Four-Year Change in Intrinsic Capacity Indicators and Subsequent "
            "Functional Difficulty in Three Ageing Cohorts")

ITEMS = [
 ("1  Title and abstract", "(a) Indicate the study's design with a commonly used term in the title or the abstract",
  "Abstract, first sentence (\u201cWe harmonised three national ageing cohorts (CHARLS, HRS, ELSA) \u2026 using Cox models pooled by random-effects meta-analysis\u201d) states the harmonised cohort design"),
 ("", "(b) Provide in the abstract an informative and balanced summary of what was done and what was found",
  "Single-paragraph structured abstract (design, participants, exposure, outcomes, primary and secondary results, post-registration exploratory analyses, conclusion) with key words"),
 ("2  Background/rationale", "Explain the scientific background and rationale for the investigation being reported",
  "Introduction, paragraphs 1\u20133 (WHO IC framework and composite scoring; untested assumption that total decline carries the same meaning regardless of composition; two measurement streams in the ICOPE basic assessment; gap in the literature)"),
 ("3  Objectives", "State specific objectives, including any prespecified hypotheses",
  "Introduction, final paragraph (three explicit research questions\u2014composition beyond a fixed-weight composite; joint-trajectory high-risk phenotype; change beyond current levels); hypotheses for the joint-trajectory question (graded association; composition effects varying across cohorts and outcomes) follow the registered analysis plan, while the scoring-composition and change-history questions were added after registration and analysed as exploratory"),
 ("4  Study design", "Present key elements of study design early in the paper",
  "Methods, \u201cStudy Design and Data Sources\u201d (harmonised three-cohort design; landmark analysis anchored at T1; cohort-specific models pooled by random-effects meta-analysis)"),
 ("5  Setting", "Describe the setting, locations, and relevant dates, including periods of recruitment, exposure, follow-up, and data collection",
  "Methods, \u201cStudy Design and Data Sources\u201d (CHARLS 2011\u20132023; HRS 2006\u20132020; ELSA 2004\u20132021; T0/T1 windows and follow-up waves per cohort)"),
 ("6  Participants", "(a) Give the eligibility criteria, and the sources and methods of selection of participants. Describe methods of follow-up",
  "Methods, \u201cParticipants\u201d (uniform eligibility cascade; outcome-specific risk sets); Results, Figure 1 (stepwise counts and reasons, including nested IADL subsamples); outcome follow-up from harmonised wave files"),
 ("", "(b) For matched studies, give matching criteria and number of exposed and unexposed",
  "Not applicable (no matching)"),
 ("7  Variables", "Clearly define all outcomes, exposures, predictors, potential confounders, and effect modifiers. Give diagnostic criteria, if applicable",
  "Methods \u201cMeasurement of Subjective and Objective Indicator Streams\u201d (exposures), \u201cJoint Trajectory Groups and Composite Change Scores\u201d (thresholds; composite change scores), \u201cOutcomes\u201d (ADL5 primary / IADL4 secondary harmonised definitions, CVD specificity outcomes, competing-risk handling), \u201cCovariates\u201d (M1\u2013M3 sets)"),
 ("8  Data sources/measurement", "For each variable of interest, give sources of data and details of methods of assessment (measurement). Describe comparability of assessment methods if there is more than one group",
  "Methods, \u201cStudy Design and Data Sources\u201d (harmonised data products: Harmonized CHARLS D, RAND HRS 1992\u20132022 v2, Harmonized ELSA H); \u201cMeasurement of Subjective and Objective Indicator Streams\u201d (item-level harmonisation; wave-specific z-standardisation; cohort-specific cognitive test batteries noted)"),
 ("9  Bias", "Describe any efforts to address potential sources of bias",
  "Methods \u201cStatistical Analysis\u201d (robustness battery); Results \u201cParticipant Selection and Characteristics\u201d + eTables 1/1b (selection comparisons), eTable 2j (inverse-probability weighting), eTable 2k (ELSA death-ascertainment window); outcome-specificity analyses (CVD null)"),
 ("10  Study size", "Explain how the study size was arrived at",
  "Eligibility cascade applied to all age-eligible respondents (no sample-size calculation; fixed cohorts); Results Figure 1 (n = 12 375 analytic sample; nested IADL subsamples 3 563/3 436)"),
 ("11  Quantitative variables", "Explain how quantitative variables were handled in the analyses. If applicable, describe which groupings were chosen and why",
  "Methods \u201cMeasurement of Subjective and Objective Indicator Streams\u201d (z scores within cohort and wave), \u201cJoint Trajectory Groups and Composite Change Scores\u201d (primary threshold 0.5 SD of the cohort-specific change distribution; fixed-weight composite change score; 0.25 SD and baseline-SD thresholds in sensitivity analyses)"),
 ("12  Statistical methods", "(a) Describe all statistical methods, including those used to control for confounding",
  "Methods \u201cStatistical Analysis\u201d (cohort-specific Cox models, nested adjustment M1\u2013M3 including baseline S0/O0 levels; DL random-effects pooling with REML/HKSJ; prediction intervals for three-cohort cells)"),
 ("", "(b) Describe any methods used to examine subgroups and interactions",
  "Methods \u201cStatistical Analysis\u201d (continuous \u0394S\u00d7\u0394O multiplicative interaction; RERI with delta-method CIs; composition term \u0394S\u2212\u0394O with likelihood-ratio tests, labelled post-registration exploratory)"),
 ("", "(c) Explain how missing data were addressed",
  "Methods (complete-IC eligibility; minimal covariate missingness) and \u201cStatistical Analysis\u201d (multiple imputation of raw covariates, m = 20, repeating model 3; eTable 2d)"),
 ("", "(d) If applicable, explain how loss to follow-up was addressed",
  "Methods \u201cOutcomes\u201d (interval-midpoint event times; censoring at last observation or death; zero-follow-up exclusion); sensitivity analyses: inverse-probability-of-inclusion weighting (eTable 2j)"),
 ("", "(e) Describe any sensitivity analyses",
  "Methods \u201cStatistical Analysis\u201d (threshold, standardisation, domain composition, outcome definition, event-time, T0-covariate, Fine-Gray, multiple imputation, PH tests, E-values, IPW, ELSA truncation, domain-matched cognition); supplement eTables 2a\u20132k and eTable 4"),
 ("13  Participants", "(a) Report numbers of individuals at each stage of study\u2014eg numbers potentially eligible, examined for eligibility, confirmed eligible, included in the study, completing follow-up, and analysed",
  "Figure 1 (STROBE flow; per-cohort step counts, including nested IADL risk sets)"),
 ("", "(b) Give reasons for non-participation at each stage",
  "Figure 1 (mutually exclusive exclusion reasons per cohort) and eTables 1/1b notes; eTable 1 (HRS half-sample design)"),
 ("", "(c) Consider use of a flow diagram",
  "Figure 1 (flow diagram with per-stage counts and reasons)"),
 ("14  Descriptive data", "(a) Give characteristics of study participants (eg demographic, clinical, social) and information on exposures and potential confounders",
  "Table 1 (per-cohort baseline characteristics); eTables 1/1b (included vs excluded)"),
 ("", "(b) Indicate number of participants with missing data for each variable of interest",
  "eTables 1/1b (grip-strength missingness); eTable 4 note (domain-matched coverage); eMethods (covariate missingness 0\u20130.6%); Methods (HRS half-sample design)"),
 ("", "(c) Summarise follow-up time (eg average and total amount)",
  "Results \u201cParticipant Selection and Characteristics\u201d (median follow-up 6.0/9.0/10.0 years by cohort)"),
 ("15  Outcome data", "Report numbers of outcome events or summary measures over time",
  "Results \u201cParticipant Selection and Characteristics\u201d (incident ADL difficulty 28.2%/25.7%/29.7%; IADL 770/641 events in nested subsamples); eTable 2c (competing deaths); Table 3 (age-standardised cumulative incidence)"),
 ("16  Main results", "(a) Give unadjusted estimates and, if applicable, confounder-adjusted estimates and their precision (eg, 95% confidence interval). Make clear which confounders were adjusted for and why they were included",
  "Table 2 (M1/M2/M3 nested adjustment, all cells with 95% CI); Figure 2 (M3 with cohort estimates and prediction intervals); adjustment rationale in Methods \u201cCovariates\u201d"),
 ("", "(b) Report category boundaries when continuous variables were categorized",
  "Methods \u201cJoint Trajectory Groups and Composite Change Scores\u201d (0.5 SD of change distribution; alternatives in eTable 2a)"),
 ("", "(c) If relevant, consider translating estimates of relative risk into absolute risk for a meaningful time period",
  "Table 3 (age-standardised cumulative incidence by group: concordant vs stable 27.5% vs 23.1% CHARLS, 29.7% vs 23.8% HRS, 29.3% vs 22.2% ELSA); Results \u201cAbsolute Risks\u201d"),
 ("17  Other analyses", "Report other analyses done\u2014eg analyses of subgroups and interactions, and sensitivity analyses",
  "Results \u201cDoes a Fixed-Weight Composite Retain the Composition of Change?\u201d (Table 4; post-registration exploratory), \u201cChange History Beyond Current Levels\u201d, \u201cOutcome Specificity\u201d, \u201cJoint Structure\u201d, \u201cIncrement Over the Objective Stream\u201d, \u201cDomain-Matched Cognition Sub-Analysis\u201d, \u201cRobustness Analyses\u201d; supplement eTables 2a\u20132k, eTables 3\u20135"),
 ("18  Key results", "Summarise key results with reference to study objectives",
  "Discussion, \u201cPrincipal Findings\u201d (main findings mapped to the three research questions)"),
 ("19  Limitations", "Discuss limitations of the study, taking into account sources of potential bias or imprecision. Discuss both direction and magnitude of any potential bias",
  "Discussion \u201cStrengths and Limitations\u201d (four grouped limitations: selection [HRS half-sample design, unweighted analyses, IPW-reproduced estimates]; measurement [relative-to-peers change, non-domain-matched streams partially mitigated by the cognition sub-analysis, linear BMI coding, two-wave change as a noisy trajectory proxy, self-reported outcomes with interval-approximated event times]; statistical precision [imprecise heterogeneity with two to three cohorts, HKSJ-marginal primary ADL contrast, ELSA death linkage ending in 2012, IADL harmonisable only in HRS and ELSA]; residual confounding despite extensive adjustment and E-value robustness)"),
 ("20  Interpretation", "Give a cautious overall interpretation of results considering objectives, limitations, multiplicity of analyses, results from similar studies, and other relevant evidence",
  "Discussion \u201cInterpretation\u201d and \u201cImplications\u201d (composite scores mask composition-dependent associations; negligible gain in individual-level discrimination; research/monitoring rather than screening framing; comparison with prior IC and cognition literature in \u201cComparison With Prior Work\u201d)"),
 ("21  Generalisability", "Discuss the generalisability (external validity) of the study results",
  "Discussion \u201cStrengths and Limitations\u201d (unweighted analyses; relative-to-peers exposure; analytic-sample generalisation); \u201cImplications\u201d (retaining both streams in research and long-term monitoring)"),
 ("22  Funding", "Give the source of funding and the role of the funders for the present study and, if applicable, for the original study on which the present article is based",
  "Article Information \u2014 Funding/Support: \u201cStroke Prevention and Treatment Technology Research\u201d project [grant number WKZX2023CZ0303], Medical and Health Science and Technology Development Research Center, National Health Commission of China; funder role statement included"),
]

# ---------- markdown ----------
md = ["# " + TITLE, "", "*" + SUBTITLE + "*", "",
      "| Item | Recommendation | Location / Response |", "|---|---|---|"]
for no, rec, loc in ITEMS:
    md.append("| %s | %s | %s |" % (no, rec, loc.replace("|", "\\|")))
open(os.path.join(BASE, "strobe_checklist_v3.md"), "w", encoding="utf-8").write("\n".join(md))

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
doc.save(os.path.join(BASE, "strobe_checklist_v3.docx"))
print("saved strobe_checklist_v3.md / strobe_checklist_v3.docx, items:", len(ITEMS))
