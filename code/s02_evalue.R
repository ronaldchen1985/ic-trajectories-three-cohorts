# S2: E-value —— 未测量混杂稳健性（VanderWeele & Ding 2017）
# 对 master_results.csv 中的关键合并 HR 计算 E-value（点估计 + CI 近 1 侧）
# 输出: out/evalue.csv
library(data.table)
if (!dir.exists("out")) dir.create("out")
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
M <- fread("data/master_results.csv")

evalue_pt <- function(hr) ifelse(hr >= 1, hr + sqrt(hr * (hr - 1)), (1 / hr) + sqrt((1 / hr) * (1 / hr - 1)))
evalue_ci <- function(hr, lo, hi) {
  if (lo > 1) return(evalue_pt(lo))
  if (hi < 1) return(evalue_pt(1 / hi))
  1.0
}

keep <- M[analysis %in% c("MAIN_primary", "M3_baseline_adjusted", "SENS_multiple_imputation",
                          "SENS_no_CESD") & outcome %in% c("adla", "iadl")]
R <- keep[, .(analysis, outcome, model, group, pooled_HR = round(pooled_HR, 3),
              lo = round(lo, 3), hi = round(hi, 3), p = signif(p, 3), I2 = round(I2, 1),
              Evalue_point = round(evalue_pt(pooled_HR), 2),
              Evalue_CI    = round(mapply(evalue_ci, pooled_HR, lo, hi), 2))]
setorder(R, analysis, outcome, model, group)
fwrite(R, "out/evalue.csv")
print(R)
