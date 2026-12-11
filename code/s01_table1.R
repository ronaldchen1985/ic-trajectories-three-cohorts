# SUPERSEDED by r15_report_tables.R (Table 1 实际生产者, 读 out/rebuild/table1_common.csv) — do not use. 保留仅供历史追溯。
# S1: Table 1 一键重生成 —— 三队列总体 + 按轨迹组特征（k=0.5 主口径）
# 输入: data/panel_R_{CHARLS,HRS,ELSA}_k0.5.csv + data/covar_*.csv
# 输出: out/table1_overall.csv, out/table1_by_group.csv
library(data.table)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
if (!dir.exists("out")) dir.create("out")
DATA <- "data"

cohorts <- c("CHARLS", "HRS", "ELSA")
summ_one <- function(nm) {
  P <- fread(file.path(DATA, sprintf("panel_R_%s_k0.5.csv", nm)))
  C <- fread(file.path(DATA, sprintf("covar_%s.csv", nm)))
  C[, id := as.character(id)]
  P[, id := as.character(id)]
  D <- merge(P, C, by = "id", all.x = TRUE)
  D[, cohort := nm]

  gsum <- function(d) {
    data.table(
      n           = nrow(d),
      age_med     = median(d$age1, na.rm = TRUE),
      age_q1      = quantile(d$age1, .25, na.rm = TRUE),
      age_q3      = quantile(d$age1, .75, na.rm = TRUE),
      female_pct  = 100 * mean(d$female == 1, na.rm = TRUE),
      educ_med    = median(d$educ, na.rm = TRUE),
      educ_q1     = quantile(d$educ, .25, na.rm = TRUE),
      educ_q3     = quantile(d$educ, .75, na.rm = TRUE),
      married_pct = 100 * mean(d$married == 1, na.rm = TRUE),
      smoken_pct  = 100 * mean(d$smoken == 1, na.rm = TRUE),
      drink_pct   = 100 * mean(d$drink == 1, na.rm = TRUE),
      shlta_med   = median(d$shlta, na.rm = TRUE),
      ncomor_mean = mean(d$ncomor, na.rm = TRUE),
      urban_pct   = if ("urban" %in% names(d)) 100 * mean(d$urban == 1, na.rm = TRUE) else NA_real_,
      S0_mean     = mean(d$S0, na.rm = TRUE),
      S0_sd       = sd(d$S0, na.rm = TRUE),
      O0_mean     = mean(d$O0, na.rm = TRUE),
      O0_sd       = sd(d$O0, na.rm = TRUE),
      fu_med      = median(d$time, na.rm = TRUE),
      adl_ev      = sum(d$event == 1),
      adl_ev_pct  = 100 * mean(d$event == 1),
      deaths      = sum(d$died == TRUE)
    )
  }
  overall <- cbind(cohort = nm, grp = "ALL", gsum(D))
  bygrp <- rbindlist(lapply(c("stable", "concordant_decline", "subj_only", "obj_only"),
                            function(g) cbind(cohort = nm, grp = g, gsum(D[grp == g]))))
  list(overall = overall, bygrp = bygrp)
}

res <- lapply(cohorts, summ_one)
T1o <- rbindlist(lapply(res, `[[`, "overall"))
T1g <- rbindlist(lapply(res, `[[`, "bygrp"))
fwrite(T1o, "out/table1_overall.csv")
fwrite(T1g, "out/table1_by_group.csv")
print(T1o)
