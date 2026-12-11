# =====================================================================
# r18_contrast_vs_objonly.R — 决策相关对比: concordant/subj_only vs obj_only
# 与 r11 主模型 M3 完全同设定, 仅把参照组由 stable 改为 obj_only
# 回答 ICOPE 问题: 已测客观流后, 主观流是否仍有增量 (concordant vs obj_only)
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]

prep <- function(D, cohn) {
  d <- copy(D)
  d[, grp := factor(grp, levels = c("obj_only", "stable", "concordant_decline", "subj_only"))]
  cv <- COV[[cohn]]
  d <- merge(d, cv, by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(d)) d[is.na(get(cc)), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(d)) d[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
  if ("urban" %in% names(d)) d[is.na(urban), urban := 0]
  d$educ[is.na(d$educ)] <- median(d$educ, na.rm = TRUE)
  d
}

res <- list()
for (cohn in c("CHARLS","HRS","ELSA")) {
  D <- prep(P[[paste(cohn, 0.5)]], cohn)
  outs <- if (cohn == "CHARLS") c("adl") else c("adl","iadl")
  for (oc in outs) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event")
    d <- D[get(tcol) > 0 & !get(sub("_time", "_zero", tcol)) & !is.na(get(tcol))]
    base <- "grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta"
    if (cohn == "CHARLS") base <- paste0(base, " + urban")
    fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", base, " + S0 + O0"))
    m <- coxph(fml, data = d)
    s <- summary(m)
    for (g in c("concordant_decline", "subj_only", "stable")) {
      nm <- paste0("grp", g)
      b <- s$coefficients[nm, "coef"]; se <- s$coefficients[nm, "se(coef)"]
      res[[length(res)+1]] <- data.table(cohort = cohn, outcome = oc, group = g,
        HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
        p = s$coefficients[nm, grep("^Pr", colnames(s$coefficients))[1]])
    }
  }
}
R <- rbindlist(res)
R[, outcome := ifelse(outcome == "adl", "ADL5", "IADL4")]
fwrite(R, "out/rebuild/contrast_vs_objonly_cohorts.csv")

metas <- list()
for (oc in unique(R$outcome)) for (g in c("concordant_decline","subj_only","stable")) {
  sub <- R[outcome == oc & group == g]
  if (nrow(sub) < 2) next
  b <- log(sub$HR); se <- (log(sub$hi) - log(sub$lo)) / (2*1.96)
  r <- try(rma(yi = b, sei = se, method = "DL"), silent = TRUE)
  if (inherits(r, "try-error")) next
  metas[[length(metas)+1]] <- data.table(outcome = oc, group = g, ncohort = nrow(sub),
    pooled_HR = exp(r$b[1]), lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval, I2 = max(0, r$I2))
}
M <- rbindlist(metas)
fwrite(M, "out/rebuild/contrast_vs_objonly_meta.csv")
cat("\n===== 合并对比 (参照 = 仅客观下降) =====\n")
print(M[, .(outcome, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3),
  hi = round(hi,3), p = signif(p,3), I2 = round(I2,1))])
cat("\n===== 队列级 =====\n")
print(R[, .(cohort, outcome, group, HR = round(HR,3), lo = round(lo,3), hi = round(hi,3), p = signif(p,3))], nrows = 20)
cat("\nsaved contrast_vs_objonly_*.csv\n")
