# Composition of Four-Year Change in Intrinsic Capacity Indicators and Subsequent Functional Difficulty in Three Ageing Cohorts

Analysis code for the manuscript (v3, 2026).

**Study**: Four joint trajectory groups of the subjective (self-reported) and objective (performance-based) indicator streams of intrinsic capacity (4-year change window; primary decline threshold 0.5 SD of the cohort-specific change distribution) related to incident ADL difficulty (primary outcome; 5 harmonized common items; 3,444 events) and incident IADL difficulty (secondary outcome; 4 harmonized common items, HRS + ELSA; 1,411 events in outcome-specific nested risk sets free of IADL difficulty at both waves) in N = 12,375 community-dwelling adults aged ≥ 50 years from CHARLS, HRS and ELSA. Cohort-specific Cox models are pooled by DerSimonian–Laird random-effects meta-analysis, with a prespecified robustness battery (competing risk, multiple imputation, proportional-hazards diagnostics, E-values, inverse-probability weighting, additive interaction, incremental discrimination) and two post-registration exploratory analyses (fixed-weight composite vs free change composition; change history beyond current levels).

**Authors**: Yong Chen, Gan Zhang (co-first), Can Sun, Kailin Xia, Dongsheng Fan, Yu Fu (corresponding, lilac_fu@126.com), Department of Neurology, Peking University Third Hospital, Beijing, China.

---

## 1. Data access

Cohort data are **not** included in this repository (restricted-access). Registered researchers can obtain them:

- **CHARLS** (Harmonized CHARLS version D): <https://charls.pku.edu.cn>
- **HRS** (RAND HRS Longitudinal File 1992–2022, version 2): <https://hrs.isr.umich.edu>
- **ELSA** (Harmonized ELSA version H): <https://www.elsa-project.ac.uk> / UK Data Service

The analysis pipeline starts from participant-level intermediate files under `data/` that were built from these harmonized products. Because those intermediates are derived cohort data, they are **not redistributed**; rebuild them from the raw harmonized files. Expected inputs (working directory layout: `data/` for inputs, `out/rebuild/` for outputs):

| File | Content |
|---|---|
| `charls_long_ext.csv`, `hrs_long.csv`, `elsa_long.csv` | Person-wave long panels: id, wave, subjective domains (self-rated vision, self-rated hearing, CES-D), objective domains (grip strength, gait speed, cognition items, BMI), covariates |
| `common_adl_iadl.csv` | Harmonized common-item ADL (5 items) / IADL (4 items) difficulty indicators per person-wave |
| `cluster.csv` | Household cluster identifier per id (CHARLS hhid / HRS hhid / ELSA hh2hhid; single-person fallback) |
| `death_maps.json` | Death year per id (CHARLS exit interview; HRS wave indicators) |
| `covar_CHARLS.csv`, `covar_HRS.csv`, `covar_ELSA.csv` | T1 covariates (age, sex, education, marital status, smoking, alcohol, chronic conditions, self-rated health, urban residence) |
| `covar_t0_CHARLS.csv`, `covar_t0_HRS.csv`, `covar_t0_ELSA.csv` | T0 covariates (sensitivity analyses) |

`covar_extract_t0.py` and `extract_slfmem.py` regenerate the T0-covariate and self-rated-memory inputs from the harmonized products.

T0/T1 wave anchors: CHARLS W1 (2011) / W3 (2015), follow-up W4–W6 (through 2023); HRS W8 (2006) / W10 (2010), follow-up through W15 (2020); ELSA W2 (2004) / W4 (2008), follow-up through W10 (2021).

## 2. Software requirements

- **R 4.6.2** with packages `data.table, jsonlite, survival, cmprsk, metafor, mice, lcmm`
- **Python ≥ 3.10** with `pandas, numpy, matplotlib` (figure and submission-document builders only, not the statistical analyses)
- Scripts using randomness set explicit seeds (`set.seed(20261204)` / `set.seed(20261209)` / `set.seed(20261229)`; multiple imputation uses `mice(seed = 20261229)`); the 20 multiple imputations are exactly reproducible.

## 3. Run order

Run from the pipeline working directory (the directory containing `data/`; scripts write to `out/rebuild/`). Steps 1–12 plus support scripts produce every number in the manuscript and supplement; the builders regenerate figures and submission documents.

| # | Script | What it produces |
|---|---|---|
| 1 | `code/r10_rebuild_panels.R` | Analytic panels (`panels_common.rds`, panel CSVs), STROBE cascade counts (`strobe_flow_common.csv`); six-step eligibility cascade; **outcome-specific risk sets** (IADL analyses additionally require freedom from IADL difficulty at both waves: HRS 3,563 / ELSA 3,436); event-time midpoint refinement; household cluster IDs |
| 2 | `code/r11_main_models.R` | **Primary models**: cohort-specific Cox M1/M2/M3 + DL/REML/HKSJ pooling (`cox_common_all.csv`, `meta_common_all.csv`) |
| 3 | `code/r12_sensitivities.R` | Sensitivity battery: threshold (k = 0.25), standardization anchor, objective-domain composition (BMI exclusion), outcome definition, event-time convention |
| 4 | `code/r13_robustness.R` | Fine–Gray competing risk (all cohorts), Schoenfeld PH tests, E-values. Note: its multiple-imputation section imputed covariates after simple 0/median fills and is **superseded by `r24_mi_proper.R`** |
| 5 | `code/r14_interactions.R` | Continuous ΔS × ΔO multiplicative interaction; RERI (additive interaction) |
| 6 | `code/r15_report_tables.R` | Manuscript Table 2 (pooled HRs, I², HKSJ P) and report tables |
| 7 | `code/r16_cvd.R` | Outcome specificity: incident CVD/stroke/heart disease |
| 8 | `code/r17_t0cov_sensitivity.R` | T0-covariate sensitivity set |
| 9 | `code/r18_contrast_vs_objonly.R` | Decision-relevant contrast: concordant vs objective-only decline |
| 10 | `code/r19_ipw_sensitivity.R` | Inverse-probability-of-inclusion weighting (selection analysis) |
| 11 | `code/r20_elsa2012_sensitivity.R` | ELSA follow-up truncated at 2012 (death-ascertainment window) |
| 12 | `code/r21_cog_matched.R` | Domain-matched cognition sub-analysis (self-rated memory vs objective cognition) |
| 13 | `code/r22_composite_vs_streams.R` | **Post-registration exploratory**: fixed-weight composite change score vs freely varying composition (dual-baseline specification; equal-weight and baseline-composite-only specifications as sensitivity) — manuscript Table 4, eTable 5a |
| 14 | `code/r23_current_vs_history.R` | **Post-registration exploratory**: four-year change history beyond current (T1) levels — eTable 5b |
| 15 | `code/r24_mi_proper.R` | Multiple imputation of **raw (unfilled) covariates** (m = 20; outcome and exposure in the imputation model) — replaces the MI section of `r13` |
| V | `code/compare_old_new.R` | Verification: old vs new outputs after the IADL risk-set correction (backup under `out/rebuild_v2_backup_20261229/`) |
| S | `code/s01_table1.R` | **SUPERSEDED** by `r15_report_tables.R` (Table 1 producer); kept for provenance only |
| S | `code/s02_evalue.R` | E-value report tables |
| S | `code/s03_meta_heterogeneity.R` | Heterogeneity / prediction-interval report |
| S | `code/s04_std_cif.R` | **SUPERSEDED** by `r15_report_tables.R` (CIF producer); kept for provenance only |
| S | `code/s05_hrs_selection.R`, `code/s09_selection_charls_elsa.R` | eTable 1 / 1b: included vs excluded comparisons (HRS half-sample design) |
| S | `code/s06_w6_composition.R` | **NOT USED** in manuscript; kept for provenance only |
| S | `code/s07_strobe.R` | STROBE flow counts cross-check |
| S | `code/s08_multlcmm.R` | **Exploratory**: multivariate latent-class joint trajectory models (supportive context only) |
| F | `build/make_figures_v3.py` | Figure 1 (STROBE flow with nested IADL risk sets) and Figure 2 (M3 forest plot), PNG 300 dpi + vector PDF |
| F | `build/md2docx_v3.py`, `build/build_strobe_v3.py`, `build/build_supplement_v3.py`, `build/md2docx_cover.py` | Submission documents: manuscript DOCX, STROBE checklist DOCX, supplementary online content DOCX, cover letter DOCX (`md2docx_v2.py` / `build_strobe.py` kept for provenance) |

> Debugging/verification scratch scripts (files prefixed `_dbg`, `verify_*`, `s08_debug*`) are intentionally **not** part of this repository; every reported number regenerates from the scripts above alone.

## 4. Reproducibility notes

- Primary pooled estimates (M3, k = 0.5 SD, DL): ADL concordant decline HR 1.35 (95% CI 1.14–1.60), subjective-only 1.19 (1.08–1.31), objective-only 1.12 (0.97–1.29); IADL (outcome-specific nested risk sets) 1.58 (1.34–1.87), 1.17 (1.00–1.38), 1.46 (1.27–1.67).
- Some scripts set local absolute working-directory paths (e.g. `D:/CHARLS/...`) near the top; point them at the local folder containing `data/` before running.
- The analysis plan is retrospectively registered on the Open Science Framework (DOI: 10.17605/OSF.IO/FX5GN).
- The frozen code version accompanying the European Journal of Epidemiology submission is pinned at branch `eje-submission-v3`.
- Funding: "Stroke Prevention and Treatment Technology Research" project (WKZX2023CZ0303), Medical and Health Science and Technology Development Research Center, National Health Commission of China.
