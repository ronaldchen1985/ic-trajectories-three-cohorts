# =====================================================================
# r22_composite_vs_streams.R v2 — 比较2: 固定权重综合分 vs 保留变化组成
# 问题: 相同幅度的 IC 总分变化, 是否因组成(主观/客观)不同而对应不同风险?
# v2 修订 (2026-12-29): 所有模型分别控制 S0、O0 基线水平 (v1 只控制综合
#   基线 IC0, 规格不当; v1 降为敏感性, 见 sens 输出)。
#   注: diff (dIC+dDiff) 与 dual (dS+dO) 张成同一变化空间, 拟合等价;
#       正式检验为 comp vs dual 的 LR, 组成效应以 dDiff 的 HR 呈现。
# 设计 (同条目/同样本/同验证):
#   comp: Surv ~ S0 + O0 + dIC + M3协变量        (固定 3:4 权重总变化)
#   dual: Surv ~ S0 + O0 + dS + dO + M3协变量    (组成自由)
# 指标: LR p (dual vs comp), dDiff 的 HR, AIC, 表观C, 10折CV C
# 敏感性: 等权 1:1 总变化; v1 规格 (仅控制 IC0)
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
  D0[, IC0 := (3*S0 + 4*O0)/7]
  D0[, dIC := (3*dS + 4*dO)/7]      # 3:4 固定权重总变化
  D0[, dIC_eq := (dS + dO)/2]       # 等权总变化 (敏感性)
  D0[, dDiff := dS - dO]            # 组成差异
  for (oc in OUTS[[cohn]]) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event"); zcol <- paste0(oc, "_zero")
    D <- D0[get(tcol) > 0 & !get(zcol) & !is.na(get(tcol)) & !is.na(dIC)]
    bc <- cov_str(cohn); sv <- paste0("Surv(", tcol, ", ", ecol, ")")
    fml_str <- list(
      comp  = paste0(sv, " ~ S0 + O0 + dIC + ", bc),
      dual  = paste0(sv, " ~ S0 + O0 + dS + dO + ", bc),
      # 敏感性: 等权总变化 / v1 规格
      comp_eq = paste0(sv, " ~ S0 + O0 + dIC_eq + ", bc),
      v1_comp = paste0(sv, " ~ IC0 + dIC + ", bc),
      v1_diff = paste0(sv, " ~ IC0 + dIC + dDiff + ", bc))
    fits <- lapply(fml_str, function(s) coxph(as.formula(s), data = D))
    appC <- sapply(fits, function(f) concordance(f)$concordance)
    aic  <- sapply(fits, AIC)
    # 正式检验: dual vs comp (3:4) 与 dual vs comp_eq (等权)
    lr_main <- anova(fits$comp, fits$dual)$`Pr(>|Chi|)`[2]
    lr_eq   <- anova(fits$comp_eq, fits$dual)$`Pr(>|Chi|)`[2]
    lr_v1   <- anova(fits$v1_comp, fits$v1_diff)$`Pr(>|Chi|)`[2]
    # 组成效应: 在 comp 上追加 dDiff 的 HR (与 dual 等价重参数化)
    fB <- coxph(as.formula(paste0(sv, " ~ S0 + O0 + dIC + dDiff + ", bc)), data = D)
    bd <- summary(fB)$coefficients["dDiff", ]
    # 10 折 CV: comp vs dual
    K <- 10; n <- nrow(D); fold <- sample(rep(1:K, length.out = n))
    cvC <- matrix(NA_real_, K, 2, dimnames = list(NULL, c("comp","dual")))
    for (kk in 1:K) {
      tr <- D[fold != kk]; te <- D[fold == kk]
      for (fn in c("comp","dual")) {
        ftr <- try(coxph(as.formula(fml_str[[fn]]), data = tr), silent = TRUE)
        if (inherits(ftr, "try-error")) next
        lp <- try(predict(ftr, newdata = te), silent = TRUE)
        if (inherits(lp, "try-error")) next
        cvC[kk, fn] <- 1 - concordance(Surv(te[[tcol]], te[[ecol]]) ~ lp)$concordance
      }
    }
    cv_mean <- colMeans(cvC, na.rm = TRUE)
    for (fn in c("comp","dual"))
      out[[length(out)+1]] <- data.table(cohort = cohn, outcome = oc, model = fn,
        AIC = aic[fn], C_apparent = appC[fn], C_cv = cv_mean[fn],
        deltaC_cv_vs_comp = cv_mean[fn] - cv_mean["comp"])
    lrt[[length(lrt)+1]] <- data.table(cohort = cohn, outcome = oc,
      HR_dDiff = exp(bd[1]), lo = exp(bd[1]-1.96*bd[3]), hi = exp(bd[1]+1.96*bd[3]),
      p_dDiff = bd[5], LR_p_dual_vs_comp = lr_main,
      LR_p_equal_weight = lr_eq, LR_p_v1_spec = lr_v1)
  }
}
R <- rbindlist(out); L <- rbindlist(lrt)
fwrite(R, "out/rebuild/composite_vs_streams_c.csv")
fwrite(L, "out/rebuild/composite_vs_streams_lrt.csv")
cat("===== 模型比较 v2 (双基线; comp=固定3:4权重 vs dual=组成自由) =====\n"); print(R, digits = 4)
cat("\n===== 组成差异检验 v2 (dDiff HR; LR: dual vs comp / 等权 / v1规格) =====\n"); print(L, digits = 4)
cat("saved composite_vs_streams_*.csv (v2)\n")
