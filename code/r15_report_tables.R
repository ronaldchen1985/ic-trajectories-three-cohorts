# =====================================================================
# r15_report_tables.R — Table 1 / 重叠检验 / 标化 AJ-CIF (重建面板, k=0.5)
# =====================================================================
suppressMessages({library(data.table); library(cmprsk)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
GRPS4 <- c("stable","concordant_decline","subj_only","obj_only")
HORIZ <- list(CHARLS = c(5, 8), HRS = c(5, 10), ELSA = c(5, 8))

prep_cov <- function(d, cohn) {
  d <- merge(d, COV[[cohn]], by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(d)) d[is.na(d[[cc]]), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(d)) { md <- median(d[[cc]], na.rm = TRUE); d[is.na(d[[cc]]), (cc) := md] }
  if ("urban" %in% names(d)) d[is.na(d[["urban"]]), urban := 0]
  d
}

# ---------- Table 1 ----------
t1 <- list(); ov <- list(); cif <- list()
for (cohn in c("CHARLS","HRS","ELSA")) {
  D <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  D <- D[adl_time > 0 & !adl_zero]
  D[, grp := factor(grp, levels = GRPS4)]
  summ <- function(x, f) tapply(x, D$grp, f)
  for (g in GRPS4) {
    d <- D[grp == g]
    t1[[length(t1)+1]] <- data.table(cohort = cohn, group = g, n = nrow(d),
      age_med = median(d$age1, na.rm = TRUE), age_q1 = quantile(d$age1, .25, na.rm = TRUE),
      age_q3 = quantile(d$age1, .75, na.rm = TRUE),
      female_pct = 100*mean(d$female == 1, na.rm = TRUE),
      educ_med = median(d$educ, na.rm = TRUE),
      married_pct = 100*mean(d$married == 1, na.rm = TRUE),
      smokev_pct = 100*mean(d$smokev == 1, na.rm = TRUE),
      drink_pct = 100*mean(d$drink == 1, na.rm = TRUE),
      ncomor_med = median(d$ncomor, na.rm = TRUE),
      shlta_mean = mean(d$shlta, na.rm = TRUE),
      S0_mean = mean(d$S0, na.rm = TRUE), O0_mean = mean(d$O0, na.rm = TRUE),
      fu_med = median(d$adl_time, na.rm = TRUE),
      adl_ev = sum(d$adl_event), died = sum(d$adl_died, na.rm = TRUE))
  }
  # ---------- 重叠检验 ----------
  decS <- as.integer(D$grp %in% c("concordant_decline","subj_only"))
  decO <- as.integer(D$grp %in% c("concordant_decline","obj_only"))
  pS <- mean(decS); pO <- mean(decO)
  obs <- mean(decS == 1 & decO == 1); exp_ind <- pS*pO
  phi <- cor(decS, decO); pphi <- cor.test(decS, decO)$p.value
  ov[[length(ov)+1]] <- data.table(cohort = cohn, n = nrow(D), p_decS = pS, p_decO = pO,
    obs_concord = obs, exp_concord = exp_ind, phi = phi, phi_p = pphi)
  # ---------- AJ-CIF 粗 + 年龄标化 ----------
  # [v2 修正] 死亡晚于末次观察者, 竞争事件时间取死亡时点 (与 r13 FG 口径一致)
  D[, ftime := adl_time]
  didx <- which(D$adl_event == 0 & D$adl_died == TRUE)
  if (length(didx)) D[didx, ftime := pmax(death_year - 0.5, adl_lastobs, na.rm = TRUE) - yrT1]
  D[, fstatus := fifelse(adl_event == 1, 1, fifelse(adl_died == TRUE, 2, 0))]
  D[, ageband := cut(age1, c(50, 65, 75, Inf), right = FALSE)]
  wts <- D[, .N, by = ageband][, wt := N/sum(N)]
  for (hz in HORIZ[[cohn]]) {
    # 粗 CIF
    ci <- cuminc(D$ftime, D$fstatus, group = D$grp)
    for (g in GRPS4) {
      nmv <- paste0(g, " 1")
      if (nmv %in% names(ci)) {
        idx <- max(which(ci[[nmv]]$time <= hz))
        crude <- ci[[nmv]]$est[idx]
      } else crude <- NA_real_
      # 标化: 各年龄带 CIF 加权
      std <- 0; wsum <- 0
      for (ab in levels(D$ageband)) {
        dab <- D[ageband == ab]
        if (nrow(dab) < 20) next
        cab <- try(cuminc(dab$ftime, dab$fstatus, group = dab$grp), silent = TRUE)
        if (inherits(cab, "try-error") || !(nmv %in% names(cab))) next
        idx2 <- max(which(cab[[nmv]]$time <= hz))
        w <- wts[ageband == ab]$wt
        std <- std + w*cab[[nmv]]$est[idx2]; wsum <- wsum + w
      }
      cif[[length(cif)+1]] <- data.table(cohort = cohn, horizon = hz, group = g,
        CIF_crude = crude, CIF_std = if (wsum > 0.99) std else NA_real_)
    }
  }
}
T1 <- rbindlist(t1); OV <- rbindlist(ov); CIF <- rbindlist(cif)
fwrite(T1, "out/rebuild/table1_common.csv")
fwrite(OV, "out/rebuild/overlap_common.csv")
fwrite(CIF, "out/rebuild/cif_common.csv")
cat("===== Table 1 摘要 (CHARLS 示例) =====\n"); print(T1[cohort == "CHARLS"], digits = 3)
cat("\n===== 重叠检验 =====\n"); print(OV, digits = 3)
cat("\n===== AJ-CIF (%) =====\n"); print(CIF[, .(cohort, horizon, group,
  crude = round(100*CIF_crude, 1), std = round(100*CIF_std, 1))], nrows = 40)
cat("saved table1/overlap/cif outputs\n")
