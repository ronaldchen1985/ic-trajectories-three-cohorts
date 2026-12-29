# =====================================================================
# r24_mi_proper.R — 多重插补 v2 (替代 r13 中的无效 MI)
# 问题: r13 先经 prep_cov 用 0/中位数填平协变量缺失再进 mice, 插补模型
#   无缺失可补, MI 沦为完整病例复刻。
# v2: 协变量保留原始缺失进 mice (m=20, maxit=10), 结局时间/事件与暴露
#   分组作为预测变量进入插补模型但不插补; 逐插补集拟合 M3, Rubin 合并,
#   再跨队列 DL 合并。
# =====================================================================
suppressMessages({library(data.table); library(survival); library(mice); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
GRPS <- c("concordant_decline", "subj_only", "obj_only")
OUTS <- list(CHARLS = "adl", HRS = c("adl","iadl"), ELSA = c("adl","iadl"))
M <- 20

mi_out <- list()
for (cohn in c("CHARLS","HRS","ELSA")) {
  # 不调用 prep_cov: 保留原始缺失
  D0 <- merge(copy(P[[paste(cohn, 0.5)]]), COV[[cohn]], by = "id_key",
              all.x = TRUE, suffixes = c("", "_c"))
  for (oc in OUTS[[cohn]]) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event"); zcol <- paste0(oc, "_zero")
    D <- D0[get(tcol) > 0 & !get(zcol) & !is.na(get(tcol))]
    D[, grp := factor(grp, levels = c("stable", GRPS))]
    keep <- c(tcol, ecol, "grp","age1","female","educ",
              "married","smokev","smoken","drink","ncomor","shlta","S0","O0")
    if (cohn == "CHARLS") keep <- c(keep, "urban")
    dd <- as.data.frame(D[, ..keep])
    for (v in c("married","smokev","smoken","drink","female")) dd[[v]] <- factor(dd[[v]], levels = c(0,1))
    if ("urban" %in% names(dd)) dd[["urban"]] <- factor(dd[["urban"]], levels = c(0,1))
    n_miss <- colSums(is.na(dd))
    cat(sprintf("--- %s / %s: n=%d, 缺失: %s\n", cohn, oc, nrow(dd),
                paste(sprintf("%s=%d", names(n_miss)[n_miss>0], n_miss[n_miss>0]), collapse=", ")))
    meth <- mice::make.method(dd)
    for (v in c("married","smokev","smoken","drink","female")) meth[v] <- "logreg"
    for (v in c("educ","ncomor","shlta","S0","O0","age1")) meth[v] <- "pmm"
    if ("urban" %in% names(dd)) meth["urban"] <- "logreg"
    # 无缺失变量不插补 (make.method 默认已是 ""), 结局/暴露本无缺失
    imp <- mice(dd, m = M, maxit = 10, method = meth, printFlag = FALSE, seed = 20261229)
    rhs <- paste0("grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta",
                  if (cohn == "CHARLS") " + urban" else "", " + S0 + O0")
    fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", rhs))
    bs <- matrix(NA_real_, M, length(GRPS), dimnames = list(NULL, GRPS))
    vs <- matrix(NA_real_, M, length(GRPS))
    for (i in 1:M) {
      di <- mice::complete(imp, i); di$grp <- factor(di$grp, levels = c("stable", GRPS))
      fi <- coxph(fml, data = di); sf <- summary(fi)
      for (g in GRPS) {
        nm <- paste0("grp", g)
        if (nm %in% rownames(sf$coefficients)) {
          bs[i, match(g, GRPS)] <- sf$coefficients[nm, "coef"]
          vs[i, match(g, GRPS)] <- sf$coefficients[nm, "se(coef)"]^2
        }
      }
    }
    for (g in GRPS) {
      bi <- bs[, match(g, GRPS)]; vi <- vs[, match(g, GRPS)]
      if (all(is.na(bi))) next
      m_ <- mean(bi); W <- mean(vi); B <- var(bi); V <- W + (1 + 1/M)*B
      mi_out[[length(mi_out)+1]] <- data.table(cohort = cohn, outcome = oc, group = g,
        HR = exp(m_), lo = exp(m_-1.96*sqrt(V)), hi = exp(m_+1.96*sqrt(V)),
        p = 2*pnorm(-abs(m_/sqrt(V))))
    }
  }
}
MI <- rbindlist(mi_out)
fwrite(MI, "out/rebuild/mi_v2_cohorts.csv")
mim <- list()
for (oc in unique(MI$outcome)) for (g in GRPS) {
  x <- MI[outcome == oc & group == g]
  if (nrow(x) < 2) next
  r <- rma(yi = log(x$HR), sei = (log(x$hi)-log(x$lo))/(2*1.96), method = "DL")
  mim[[length(mim)+1]] <- data.table(outcome = oc, group = g, pooled_HR = exp(r$b[1]),
    lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval, I2 = max(0, r$I2))
}
MIM <- rbindlist(mim); fwrite(MIM, "out/rebuild/mi_v2_meta.csv")
cat("\n===== MI v2 (真插补, m=20) 逐队列 =====\n")
print(MI[, .(cohort, outcome, group, HR = round(HR,3), lo = round(lo,3),
             hi = round(hi,3), p = signif(p,3))], nrows = 40)
cat("\n===== MI v2 meta =====\n")
print(MIM[, .(outcome, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3),
              hi = round(hi,3), p = signif(p,3), I2 = round(I2,1))], nrows = 20)
cat("saved mi_v2_*.csv\n")
