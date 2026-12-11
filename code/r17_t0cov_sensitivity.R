# =====================================================================
# r17_t0cov_sensitivity.R — P1-3: T0 时点协变量平行敏感性
# 与 r11 主模型 M3 的唯一区别: 时变协变量(婚姻/吸烟/饮酒/共病/自评健康)与年龄
# 取 T0 波测量值, 而非 T1 波。S0/O0、female、educ、urban 不变。
# 结局: ADL5 三队列; IADL4 仅 HRS+ELSA。k = 0.5 SD (主口径)。
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_t0_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
GRPS <- c("concordant_decline", "subj_only", "obj_only")

prep <- function(D, cohn) {
  d <- copy(D)
  d[, grp := factor(grp, levels = c("stable", GRPS))]
  cv <- COV[[cohn]]
  d <- merge(d, cv, by = "id_key", all.x = TRUE, suffixes = c("", "_t0"))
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
  base <- "grp + age0 + female + educ"
  if (model >= 2) base <- paste0(base, " + married + smokev + smoken + drink + ncomor + shlta",
                                 if (cohn == "CHARLS") " + urban" else "")
  if (model == 3) base <- paste0(base, " + S0 + O0")
  fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", base))
  m <- coxph(fml, data = d)
  s <- summary(m)
  out <- list()
  for (g in GRPS) {
    nm <- paste0("grp", g)
    if (!nm %in% rownames(s$coefficients)) next
    b <- s$coefficients[nm, "coef"]; se <- s$coefficients[nm, "se(coef)"]
    out[[g]] <- data.table(cohort = cohn, outcome = tcol, model = model, group = g,
      n = nrow(d), ev = sum(d[[ecol]]), HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
      p = s$coefficients[nm, grep("^Pr", colnames(s$coefficients))[1]])
  }
  rbindlist(out)
}

res <- list()
for (cohn in c("CHARLS","HRS","ELSA")) {
  D <- prep(P[[paste(cohn, 0.5)]], cohn)
  outs <- if (cohn == "CHARLS") c("adl") else c("adl","iadl")
  for (oc in outs) for (mdl in 2:3) {
    f <- fit_one(D, paste0(oc, "_time"), paste0(oc, "_event"), mdl, cohn)
    if (!is.null(f)) res[[length(res)+1]] <- f
  }
}
R <- rbindlist(res)
R[, outcome := ifelse(outcome == "adl_time", "ADL5", "IADL4")]
fwrite(R, "out/rebuild/cox_t0cov.csv")

metas <- list()
for (oc in unique(R$outcome)) for (mdl in 2:3) for (g in GRPS) {
  sub <- R[outcome == oc & model == mdl & group == g]
  if (nrow(sub) < 2) next
  b <- log(sub$HR); se <- (log(sub$hi) - log(sub$lo)) / (2*1.96)
  r_dl <- try(rma(yi = b, sei = se, method = "DL"), silent = TRUE)
  if (inherits(r_dl, "try-error")) next
  pr <- try(predict(r_dl), silent = TRUE)
  metas[[length(metas)+1]] <- data.table(
    outcome = oc, model = mdl, group = g, ncohort = nrow(sub),
    pooled_HR = exp(r_dl$b[1]), lo = exp(r_dl$ci.lb), hi = exp(r_dl$ci.ub), p = r_dl$pval,
    I2 = max(0, r_dl$I2), tau2 = r_dl$tau2,
    pi_lo = if (inherits(pr,"try-error")) NA_real_ else exp(pr$pi.lb),
    pi_hi = if (inherits(pr,"try-error")) NA_real_ else exp(pr$pi.ub))
}
M <- rbindlist(metas)
fwrite(M, "out/rebuild/meta_t0cov.csv")

cat("\n===== T0 协变量敏感性: 合并 HR (k=0.5, DL) =====\n")
print(M[, .(outcome, model, group, ncohort, pooled_HR = round(pooled_HR,3),
  lo = round(lo,3), hi = round(hi,3), p = signif(p,3), I2 = round(I2,1),
  pi_lo = round(pi_lo,2), pi_hi = round(pi_hi,2))], nrows = 30)
cat("\n===== 队列级 M3 =====\n")
print(R[model == 3, .(cohort, outcome, group, n, ev, HR = round(HR,3),
  lo = round(lo,3), hi = round(hi,3), p = signif(p,3))], nrows = 30)
cat("\nsaved cox_t0cov.csv / meta_t0cov.csv\n")

# 覆盖率报告
for (cohn in c("CHARLS","HRS","ELSA")) {
  D <- prep(P[[paste(cohn, 0.5)]], cohn)
  raw <- COV[[cohn]]
  m <- D$id_key %in% raw$id_key
  cat(sprintf("%s: 分析样本 %d, 匹配到 T0 协变量 %d (%.1f%%)\n",
      cohn, nrow(D), sum(m), 100*mean(m)))
}
