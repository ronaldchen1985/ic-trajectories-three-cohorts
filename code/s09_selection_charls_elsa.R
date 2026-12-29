# =====================================================================
# s09_selection_charls_elsa.R — CHARLS/ELSA 选择偏倚对比 (镜像 HRS eTable 1)
# 口径: T0 波年龄≥50 受访者中, 最终分析样本(included) vs 其余(excluded)
# 变量: T0 波 age/female/educ/shlta/cesd10/任意ADL/握力缺失; SMD 同 s05 公式
# 另输出排除原因分解: 未参加T1 / IC不完整 / T0或T1 ADL阳性 / 零随访
# =====================================================================
suppressMessages(library(data.table))
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

smd <- function(x1, x0) (mean(x1, na.rm = TRUE) - mean(x0, na.rm = TRUE)) /
  sqrt((var(x1, na.rm = TRUE) + var(x0, na.rm = TRUE)) / 2)

CFG <- list(
  CHARLS = list(f = "charls_long_ext.csv", w0 = 1L, w1 = 3L, gait = "gait",    cog = c("tr20","ser7")),
  ELSA   = list(f = "elsa_long.csv",       w0 = 2L, w1 = 4L, gait = "gait_sec", cog = c("tr20","orient"))
)
zsc <- function(x) { mu <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE); if (is.na(s) || s <= 0) rep(NA_real_, length(x)) else (x - mu)/s }

out_cmp <- list(); out_reason <- list()
for (nm in names(CFG)) {
  cfg <- CFG[[nm]]
  L <- fread(file.path("data", cfg$f), colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, id_key := gsub("[^0-9]", "", id)]
  L[, ndup := .N, by = .(id_key, wave)]
  if (any(L$ndup > 1)) L <- L[, .SD[1], by = .(id_key, wave)]
  L[, ndup := NULL]
  # ELSA 长数据无 shlta: 并入 T0 协变量文件中的 wave2 hehelf
  if (nm == "ELSA") {
    cv <- fread("data/covar_t0_ELSA.csv", colClasses = list(character = "id"))
    cv[, id_key := gsub("[^0-9]", "", id)]
    L <- merge(L, cv[, .(id_key, shlta_w2 = shlta)], by = "id_key", all.x = TRUE)
    L[wave == cfg$w0, shlta := shlta_w2]
  }
  # ---- IC 完整性判定 (与 r10 相同公式) ----
  L[, vis := 6 - as.numeric(sight)]
  L[, hear_s := 6 - as.numeric(hear)]
  L[, cesd_n := -as.numeric(cesd10)]
  czcols <- paste0("cz_", cfg$cog)
  L[, (czcols) := lapply(cfg$cog, function(cc) zsc(get(cc))), by = wave]
  L[, cog := rowMeans(.SD, na.rm = TRUE), .SDcols = czcols]
  L[, cog_n := rowSums(!is.na(.SD)), .SDcols = czcols]
  L[cog_n == 0, cog := NA_real_]
  L[, gait_v := if (nm == "CHARLS") as.numeric(get(cfg$gait)) else -as.numeric(get(cfg$gait))]
  for (v in c("vis","hear_s","cesd_n","gait_v")) L[, paste0("z_", v) := zsc(get(v)), by = wave]
  L[, z_grip := zsc(as.numeric(grip)), by = wave]
  L[, z_bmi := zsc(as.numeric(mbmi)), by = wave]
  L[, z_cog := cog]
  L[, S_ok := (!is.na(z_vis)) + (!is.na(z_hear_s)) + (!is.na(z_cesd_n)) >= 3]
  L[, O_ok := (!is.na(z_grip)) + (!is.na(z_gait_v)) + (!is.na(z_cog)) + (!is.na(z_bmi)) >= 3]

  P <- fread(sprintf("out/rebuild/panel_common_%s_k0.5.csv", nm), colClasses = list(character = "id_key"))
  W0 <- L[wave == cfg$w0 & age >= 50]
  W1 <- L[wave == cfg$w1, .(id_key, at_t1 = TRUE, adla_t1 = adla, grip_t1 = grip)]
  W0 <- merge(W0, W1, by = "id_key", all.x = TRUE)
  W0[, included := id_key %in% P$id_key]

  # ---- 纳入 vs 排除特征对比 ----
  W0[, adl_any := !is.na(adla) & adla >= 1]
  W0[, miss_grip := is.na(grip)]
  W0[, miss_cog := is.na(get(cfg$cog[1]))]
  cmp <- W0[, .(n = .N,
    age_mean = mean(age, na.rm = TRUE), age_sd = sd(age, na.rm = TRUE),
    female_pct = 100 * mean(female == TRUE | female == 1, na.rm = TRUE),
    educ_mean = mean(educ, na.rm = TRUE),
    shlta_mean = mean(shlta, na.rm = TRUE),
    cesd_mean = mean(cesd10, na.rm = TRUE),
    adl_any_pct = 100 * mean(adl_any, na.rm = TRUE),
    grip_miss_pct = 100 * mean(miss_grip),
    cog_miss_pct = 100 * mean(miss_cog)), by = included]
  cmp[, cohort := nm]
  out_cmp[[nm]] <- cmp

  inc <- W0[included == TRUE]; exc <- W0[included == FALSE]
  SMD <- data.table(cohort = nm,
    variable = c("age","female","educ","shlta","cesd10","adla_any"),
    SMD = c(smd(inc$age, exc$age),
            smd(as.numeric(inc$female == TRUE | inc$female == 1), as.numeric(exc$female == TRUE | exc$female == 1)),
            smd(inc$educ, exc$educ), smd(inc$shlta, exc$shlta),
            smd(inc$cesd10, exc$cesd10),
            smd(as.numeric(inc$adl_any), as.numeric(exc$adl_any))))
  out_cmp[[paste0(nm, "_smd")]] <- SMD

  # ---- 排除原因分解: 直接复用主 STROBE 级联差分 (canonical, 与 r10 完全一致) ----
  CF <- fread("out/rebuild/strobe_flow_common.csv")
  cf <- CF[cohort == nm][1]   # 流程表按 k 值各有一行, 数值相同, 取首行
  rr <- data.table(
    reason = c("no_T1_participation", "IC_incomplete", "ADL_positive_T0T1", "zero_followup"),
    N = c(cf$age50 - cf$both, cf$both - cf$ic_complete, cf$ic_complete - cf$adl5_free, cf$zero_fu_drop))
  rr[, pct := round(100 * N / sum(N), 1)]
  rr[, cohort := nm]
  out_reason[[nm]] <- rr
  cat(sprintf("\n[%s] T0年龄>=50: %d, 纳入 %d, 排除 %d\n", nm, nrow(W0), nrow(inc), nrow(exc)))
  print(SMD); print(rr)
}

CMP <- rbindlist(lapply(out_cmp, function(x) x), fill = TRUE)
RSN <- rbindlist(out_reason)
fwrite(CMP, "out/rebuild/selection_charls_elsa.csv")
fwrite(RSN, "out/rebuild/selection_reasons_charls_elsa.csv")
cat("\nsaved selection_charls_elsa.csv / selection_reasons_charls_elsa.csv\n")
