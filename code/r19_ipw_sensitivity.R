# =====================================================================
# r19_ipw_sensitivity.R — IPW 逆概率加权选择敏感性 (三队列)
# 选择模型: T0 波年龄>=50 受访者中, 纳入分析样本 ~ T0 特征
# 权重 = 1/P(纳入), 1%/99% 截尾; 加权 Cox M3 + 家户聚类 SE; DL 合并
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

CFG <- list(
  CHARLS = list(f = "charls_long_ext.csv", w0 = 1L),
  HRS    = list(f = "hrs_long.csv",        w0 = 8L),
  ELSA   = list(f = "elsa_long.csv",       w0 = 2L))
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
GRPS <- c("concordant_decline", "subj_only", "obj_only")

res <- list(); wstats <- list()
for (nm in names(CFG)) {
  cfg <- CFG[[nm]]
  L <- fread(file.path("data", cfg$f), colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, id_key := gsub("[^0-9]", "", id)]
  L[, ndup := .N, by = .(id_key, wave)]
  if (any(L$ndup > 1)) L <- L[, .SD[1], by = .(id_key, wave)]
  if (nm == "ELSA") {  # ELSA 长数据无 shlta: 并入 T0 提取
    cv0 <- fread("data/covar_t0_ELSA.csv", colClasses = list(character = "id"))
    cv0[, id_key := gsub("[^0-9]", "", id)]
    L <- merge(L, cv0[, .(id_key, shlta_t0 = shlta)], by = "id_key", all.x = TRUE)
    L[wave == cfg$w0, shlta := shlta_t0]
  }
  P <- readRDS("out/rebuild/panels_common.rds")[[paste(nm, 0.5)]]
  W <- L[wave == cfg$w0 & age >= 50]
  W[, included := id_key %in% P$id_key]
  W[, adl_any := as.numeric(!is.na(adla) & adla >= 1)]
  W[, fem := as.numeric(female == TRUE | female == 1)]
  # 选择模型预测变量缺失插补 (中位数/众数)
  for (cc in c("educ","shlta","cesd10")) W[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
  W[is.na(adl_any), adl_any := 0]
  W[is.na(fem), fem := 0]
  fit <- glm(included ~ age + fem + educ + shlta + cesd10 + adl_any, data = W, family = binomial,
             na.action = na.exclude)
  W[, ps := predict(fit, type = "response")]
  W[, wt := ifelse(included, 1 / ps, NA_real_)]
  qs <- quantile(W$wt[W$included], c(0.01, 0.99), na.rm = TRUE)
  W[included == TRUE, wt := pmin(pmax(wt, qs[1]), qs[2])]
  wstats[[nm]] <- data.table(cohort = nm, n_frame = nrow(W), n_incl = sum(W$included),
    wt_min = round(min(W$wt, na.rm = TRUE), 2), wt_max = round(max(W$wt, na.rm = TRUE), 2),
    wt_mean = round(mean(W$wt, na.rm = TRUE), 2))
  # 加权 Cox M3
  D <- merge(P, W[included == TRUE, .(id_key, wt)], by = "id_key")
  cv <- COV[[nm]]
  D <- merge(D, cv, by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(D)) D[is.na(get(cc)), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(D)) D[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
  if ("urban" %in% names(D)) D[is.na(urban), urban := 0]
  D$educ[is.na(D$educ)] <- median(D$educ, na.rm = TRUE)
  D[, grp := factor(grp, levels = c("stable", GRPS))]
  outs <- if (nm == "CHARLS") c("adl") else c("adl","iadl")
  for (oc in outs) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event")
    d <- D[get(tcol) > 0 & !get(sub("_time", "_zero", tcol)) & !is.na(get(tcol))]
    base <- "grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta"
    if (nm == "CHARLS") base <- paste0(base, " + urban")
    fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", base, " + S0 + O0"))
    m <- coxph(fml, data = d, weights = wt, cluster = cluster, robust = TRUE)
    s <- summary(m)
    for (g in GRPS) {
      nm2 <- paste0("grp", g)
      b <- s$coefficients[nm2, "coef"]; se <- s$coefficients[nm2, "robust se"]
      res[[length(res)+1]] <- data.table(cohort = nm, outcome = oc, group = g,
        HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
        p = s$coefficients[nm2, grep("^Pr", colnames(s$coefficients))[1]])
    }
  }
}
R <- rbindlist(res)
R[, outcome := ifelse(outcome == "adl", "ADL5", "IADL4")]
fwrite(R, "out/rebuild/ipw_cohorts.csv")
WS <- rbindlist(wstats); fwrite(WS, "out/rebuild/ipw_weights.csv")

metas <- list()
for (oc in unique(R$outcome)) for (g in GRPS) {
  sub <- R[outcome == oc & group == g]
  if (nrow(sub) < 2) next
  b <- log(sub$HR); se <- (log(sub$hi) - log(sub$lo)) / (2*1.96)
  r <- try(rma(yi = b, sei = se, method = "DL"), silent = TRUE)
  if (inherits(r, "try-error")) next
  metas[[length(metas)+1]] <- data.table(outcome = oc, group = g, ncohort = nrow(sub),
    pooled_HR = exp(r$b[1]), lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval, I2 = max(0, r$I2))
}
M <- rbindlist(metas)
fwrite(M, "out/rebuild/ipw_meta.csv")
cat("\n===== IPW 权重概况 =====\n"); print(WS)
cat("\n===== IPW 加权 M3 合并 =====\n")
print(M[, .(outcome, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3),
  hi = round(hi,3), p = signif(p,3), I2 = round(I2,1))])
cat("\nsaved ipw_*.csv\n")
