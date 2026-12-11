# =====================================================================
# r11_main_models.R — 重建版主模型 (M1/M2/M3) + 合并 (DL主/REML/HKSJ + PI + I² CI)
# M3 = M2 全部协变量 (人口学+婚姻+吸烟+饮酒+共病+自评健康+CHARLS城乡) + S0 + O0
# 结局: ADL5 三队列; IADL4 仅 HRS+ELSA
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
dir.create("out/rebuild", showWarnings = FALSE, recursive = TRUE)

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
GRPS <- c("concordant_decline", "subj_only", "obj_only")
KS <- c(0.5, 0.25)

prep <- function(D, cohn) {
  d <- copy(D)
  d[, grp := factor(grp, levels = c("stable", GRPS))]
  cv <- COV[[cohn]]
  d <- merge(d, cv, by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(d)) d[is.na(get(cc)), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(d)) d[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
  if ("urban" %in% names(d)) d[is.na(urban), urban := 0]
  d$educ[is.na(d$educ)] <- median(d$educ, na.rm = TRUE)
  d
}

fit_one <- function(d, tcol, ecol, model, cohn) {
  d <- d[get(tcol) > 0 & !get(sub("_time", "_zero", tcol))]
  d <- d[!is.na(get(tcol))]
  if (!nrow(d)) return(NULL)
  base <- "grp + age1 + female + educ"
  if (model >= 2) base <- paste0(base, " + married + smokev + smoken + drink + ncomor + shlta",
                                 if (cohn == "CHARLS") " + urban" else "")
  if (model == 3) base <- paste0(base, " + S0 + O0")
  fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", base))
  m <- coxph(fml, data = d)
  s <- summary(m)
  # [v2 新增] 家户聚类稳健 SE (同一模型, cluster = 家户标识)
  mc <- coxph(fml, data = d, cluster = cluster)
  sc <- summary(mc)
  out <- list()
  for (g in GRPS) {
    nm <- paste0("grp", g)
    if (!nm %in% rownames(s$coefficients)) next
    b <- s$coefficients[nm, "coef"]; se <- s$coefficients[nm, "se(coef)"]
    ser <- sc$coefficients[nm, "robust se"]
    out[[g]] <- data.table(cohort = cohn, outcome = tcol, model = model, group = g,
      n = nrow(d), ev = sum(d[[ecol]]), HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
      p = s$coefficients[nm, grep("^Pr", colnames(s$coefficients))[1]],
      se_rob = ser, lo_rob = exp(b-1.96*ser), hi_rob = exp(b+1.96*ser),
      p_rob = sc$coefficients[nm, grep("^Pr", colnames(sc$coefficients))[1]],
      n_cluster = uniqueN(d$cluster))
  }
  rbindlist(out)
}

res <- list()
for (k in KS) for (cohn in c("CHARLS","HRS","ELSA")) {
  D <- prep(P[[paste(cohn, k)]], cohn)
  outs <- if (cohn == "CHARLS") c("adl") else c("adl","iadl")
  for (oc in outs) for (mdl in 1:3) {
    f <- fit_one(D, paste0(oc, "_time"), paste0(oc, "_event"), mdl, cohn)
    if (!is.null(f)) { f[, k := k]; res[[length(res)+1]] <- f }
  }
}
R <- rbindlist(res)
R[, outcome := ifelse(outcome == "adl_time", "ADL5", "IADL4")]
fwrite(R, "out/rebuild/cox_common_all.csv")

# ---- meta: DL(主) / REML / HKSJ + 预测区间 + I² CI ----
metas <- list()
for (kk in KS) for (oc in unique(R$outcome)) for (mdl in 1:3) for (g in GRPS) {
  sub <- R[k == kk & outcome == oc & model == mdl & group == g]
  if (nrow(sub) < 2) next
  b <- log(sub$HR); se <- (log(sub$hi) - log(sub$lo)) / (2*1.96)
  r_dl  <- try(rma(yi = b, sei = se, method = "DL"), silent = TRUE)
  r_ml  <- try(rma(yi = b, sei = se, method = "REML"), silent = TRUE)
  r_hk  <- try(rma(yi = b, sei = se, method = "DL", test = "knha"), silent = TRUE)
  if (inherits(r_dl, "try-error")) next
  ci2 <- try(confint(r_dl)$random["I^2(%)", ], silent = TRUE)
  pr  <- try(predict(r_dl), silent = TRUE)
  metas[[length(metas)+1]] <- data.table(
    k = kk, outcome = oc, model = mdl, group = g, ncohort = nrow(sub),
    pooled_HR = exp(r_dl$b[1]), lo = exp(r_dl$ci.lb), hi = exp(r_dl$ci.ub), p = r_dl$pval,
    I2 = max(0, r_dl$I2), I2_lo = if (inherits(ci2,"try-error")) NA_real_ else ci2[1],
    I2_hi = if (inherits(ci2,"try-error")) NA_real_ else ci2[2], tau2 = r_dl$tau2,
    pi_lo = if (inherits(pr,"try-error")) NA_real_ else exp(pr$pi.lb),
    pi_hi = if (inherits(pr,"try-error")) NA_real_ else exp(pr$pi.ub),
    HR_reml = if (inherits(r_ml,"try-error")) NA_real_ else exp(r_ml$b[1]),
    lo_reml = if (inherits(r_ml,"try-error")) NA_real_ else exp(r_ml$ci.lb),
    hi_reml = if (inherits(r_ml,"try-error")) NA_real_ else exp(r_ml$ci.ub),
    p_hksj = if (inherits(r_hk,"try-error")) NA_real_ else r_hk$pval,
    lo_hksj = if (inherits(r_hk,"try-error")) NA_real_ else exp(r_hk$ci.lb),
    hi_hksj = if (inherits(r_hk,"try-error")) NA_real_ else exp(r_hk$ci.ub))
}
M <- rbindlist(metas)
fwrite(M, "out/rebuild/meta_common_all.csv")

# ---- [v2 新增] 聚类稳健 SE 的 M3 合并 (DL) ----
mrob <- list()
for (kk in KS) for (oc in unique(R$outcome)) for (g in GRPS) {
  sub <- R[k == kk & outcome == oc & model == 3 & group == g]
  if (nrow(sub) < 2) next
  b <- log(sub$HR)
  r <- try(rma(yi = b, sei = sub$se_rob, method = "DL"), silent = TRUE)
  if (inherits(r, "try-error")) next
  pr <- try(predict(r), silent = TRUE)
  mrob[[length(mrob)+1]] <- data.table(
    k = kk, outcome = oc, model = 3, group = g, ncohort = nrow(sub),
    pooled_HR = exp(r$b[1]), lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval,
    I2 = max(0, r$I2), tau2 = r$tau2,
    pi_lo = if (inherits(pr,"try-error")) NA_real_ else exp(pr$pi.lb),
    pi_hi = if (inherits(pr,"try-error")) NA_real_ else exp(pr$pi.ub))
}
MROB <- rbindlist(mrob)
fwrite(MROB, "out/rebuild/meta_common_cluster.csv")
cat("\n===== 重建版主模型 M3 (k=0.5, DL合并) =====\n")
print(M[k == 0.5 & model == 3, .(outcome, group, pooled_HR = round(pooled_HR,3),
  lo = round(lo,3), hi = round(hi,3), p = signif(p,3), I2 = round(I2,1),
  pi_lo = round(pi_lo,2), pi_hi = round(pi_hi,2), p_hksj = signif(p_hksj,3))], nrows = 30)
cat("\n===== M1/M2 对照 =====\n")
print(M[k == 0.5 & model != 3, .(outcome, model, group, pooled_HR = round(pooled_HR,3),
  lo = round(lo,3), hi = round(hi,3), p = signif(p,3))], nrows = 30)
cat("saved cox_common_all.csv / meta_common_all.csv\n")
