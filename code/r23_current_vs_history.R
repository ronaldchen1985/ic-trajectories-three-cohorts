# =====================================================================
# r23_current_vs_history.R — 比较1: 当次水平 vs 当次水平+4年变化史
# 问题: 在已掌握 T1 当次主观/客观水平后, 加入 T0->T1 变化史还有多少
#       额外信息? (回答"复测值不值得"以及自报变化记录的增量价值)
# 设计 (同条目/同样本/同验证, 与 r22 共用面板与协变量框架):
#   base  : Surv ~ S1 + O1 + M3协变量            (仅当次水平)
#   plusS : base + dS                            (+主观变化史)
#   plusO : base + dO                            (+客观变化史)
#   plusSO: base + dS + dO                       (+两条变化史)
# 指标: LR p (相对 base), 表观 C, 10折交叉验证 C, CV ΔC vs base
# 注: 与 r14 increment_c (以 S0/O0 为基线) 口径不同, 不可混用
# =====================================================================
suppressMessages({library(data.table); library(survival)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
OUTS <- list(CHARLS = "adl", HRS = c("adl","iadl"), ELSA = c("adl","iadl"))

prep_cov <- function(d, cohn) {
  d <- merge(d, COV[[cohn]], by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(d)) d[is.na(d[[cc]]), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(d)) { md <- median(d[[cc]], na.rm = TRUE); d[is.na(d[[cc]]), (cc) := md] }
  if ("urban" %in% names(d)) d[is.na(d[["urban"]]), urban := 0]
  if (any(is.na(d[["educ"]]))) d[is.na(d[["educ"]]), educ := median(d[["educ"]], na.rm = TRUE)]
  d
}
cov_str <- function(cohn)
  paste0("age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta",
         if (cohn == "CHARLS") " + urban" else "")

out <- list(); lrt <- list()
set.seed(20261229)
for (cohn in c("CHARLS","HRS","ELSA")) {
  D0 <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  for (oc in OUTS[[cohn]]) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event"); zcol <- paste0(oc, "_zero")
    D <- D0[get(tcol) > 0 & !get(zcol) & !is.na(get(tcol)) & !is.na(S1) & !is.na(O1)]
    bc <- cov_str(cohn); sv <- paste0("Surv(", tcol, ", ", ecol, ")")
    fml_str <- list(
      base   = paste0(sv, " ~ S1 + O1 + ", bc),
      plusS  = paste0(sv, " ~ S1 + O1 + dS + ", bc),
      plusO  = paste0(sv, " ~ S1 + O1 + dO + ", bc),
      plusSO = paste0(sv, " ~ S1 + O1 + dS + dO + ", bc))
    fits <- lapply(fml_str, function(s) coxph(as.formula(s), data = D))
    appC <- sapply(fits, function(f) concordance(f)$concordance)
    aic  <- sapply(fits, AIC)
    # LR 检验: 每个加变化史模型 vs base
    lr <- sapply(c("plusS","plusO","plusSO"), function(fn)
      anova(fits$base, fits[[fn]])$`Pr(>|Chi|)`[2])
    # 10 折 CV
    K <- 10; n <- nrow(D); fold <- sample(rep(1:K, length.out = n))
    cvC <- matrix(NA_real_, K, length(fits), dimnames = list(NULL, names(fits)))
    for (kk in 1:K) {
      tr <- D[fold != kk]; te <- D[fold == kk]
      for (fn in names(fits)) {
        ftr <- try(coxph(as.formula(fml_str[[fn]]), data = tr), silent = TRUE)
        if (inherits(ftr, "try-error")) next
        lp <- try(predict(ftr, newdata = te), silent = TRUE)
        if (inherits(lp, "try-error")) next
        cvC[kk, fn] <- 1 - concordance(Surv(te[[tcol]], te[[ecol]]) ~ lp)$concordance
      }
    }
    cv_mean <- colMeans(cvC, na.rm = TRUE)
    for (fn in names(fits))
      out[[length(out)+1]] <- data.table(cohort = cohn, outcome = oc, model = fn,
        AIC = aic[fn], C_apparent = appC[fn], C_cv = cv_mean[fn],
        deltaC_cv_vs_base = cv_mean[fn] - cv_mean["base"],
        LR_p_vs_base = if (fn == "base") NA_real_ else lr[fn])
  }
}
R <- rbindlist(out)
fwrite(R, "out/rebuild/current_vs_history_c.csv")
cat("===== 当次水平 vs +变化史 (AIC / C / CV-C / ΔC vs base / LR p) =====\n")
print(R, digits = 4)
cat("saved current_vs_history_c.csv\n")
