# S5: HRS 体测半样本轮换 —— 纳入 vs 排除选择偏倚表（R2-m11, v2 口径统一）
# hrs_long.csv: HRS 全部受访者波次; 纳入者 = out/rebuild/panel_common_HRS_k0.5.csv 的 id_key（重建面板，与分析样本同口径 n=3,882）
# 比较基线 W8 (2006) 年龄≥50 受访者中 纳入 vs 排除 的特征
library(data.table)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
if (!dir.exists("out")) dir.create("out")

L <- fread("data/hrs_long.csv")
L[, id := as.character(id)]
L[, id_key := gsub("[^0-9]", "", id)]
P <- fread("out/rebuild/panel_common_HRS_k0.5.csv",
           colClasses = list(character = "id_key"))

W8 <- L[wave == 8 & age >= 50]
W8[, included := id_key %in% P$id_key]
# 排除原因细分（可解释性）: 是否缺体测 (grip), 是否缺认知 (tr20), 基线ADL
W8[, miss_grip := is.na(grip)]
W8[, miss_cog := is.na(tr20)]
W8[, adl_any := !is.na(adla) & adla >= 1]

cmp <- function(d) {
  d[, .(n = .N,
        age_mean = mean(age, na.rm = TRUE), age_sd = sd(age, na.rm = TRUE),
        female_pct = 100 * mean(female == TRUE | female == 1, na.rm = TRUE),
        educ_mean = mean(educ, na.rm = TRUE),
        shlta_mean = mean(shlta, na.rm = TRUE),
        cesd_mean = mean(cesd10, na.rm = TRUE),
        adl_any_pct = 100 * mean(adl_any, na.rm = TRUE),
        grip_miss_pct = 100 * mean(miss_grip),
        cog_miss_pct = 100 * mean(miss_cog)),
    by = included]
}
R <- cmp(W8)
# 标准化均差 (SMD) for continuous, risk diff for binary
inc <- W8[included == TRUE]; exc <- W8[included == FALSE]
smd <- function(x1, x0) (mean(x1, na.rm = TRUE) - mean(x0, na.rm = TRUE)) /
  sqrt((var(x1, na.rm = TRUE) + var(x0, na.rm = TRUE)) / 2)
SMD <- data.table(
  variable = c("age", "female", "educ", "shlta", "cesd10", "adla_any"),
  SMD = c(smd(inc$age, exc$age),
          smd(as.numeric(inc$female == TRUE | inc$female == 1), as.numeric(exc$female == TRUE | exc$female == 1)),
          smd(inc$educ, exc$educ), smd(inc$shlta, exc$shlta), smd(inc$cesd10, exc$cesd10),
          smd(as.numeric(inc$adl_any), as.numeric(exc$adl_any))))
fwrite(R, "out/hrs_halfsample_compare.csv")
fwrite(SMD, "out/hrs_halfsample_smd.csv")
print(R); print(SMD)
