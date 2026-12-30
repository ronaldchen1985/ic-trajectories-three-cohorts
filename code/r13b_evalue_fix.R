# =====================================================================
# r13b_evalue_fix.R — 仅重算 E-value (修正常见结局 HR→RR 换算)
# 依据 VanderWeele & Ding 2017 Table 2:
#   RR ≈ (1 - 0.5^sqrt(HR)) / (1 - 0.5^(1/sqrt(HR)))  [HR >= 1]
# 输入: out/rebuild/meta_common_all.csv (既有 M3 合并结果, 不变)
# =====================================================================
suppressMessages(library(data.table))
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

ev_fun <- function(rr) rr + sqrt(rr*(rr-1))
hr2rr <- function(hr) (1 - 0.5^sqrt(hr)) / (1 - 0.5^(1/sqrt(hr)))

M3 <- fread("out/rebuild/meta_common_all.csv")[k == 0.5 & model == 3]
EV <- M3[, .(outcome, group, HR = pooled_HR, lo)]
EV[, eval_raw := ev_fun(HR)][, eval_ci := ev_fun(lo)]
EV[, eval_hrcommon := ev_fun(hr2rr(HR))][, eval_hrcommon_ci := ev_fun(hr2rr(lo))]
fwrite(EV, "out/rebuild/evalue_common.csv")
print(EV[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)], nrows = 10)
