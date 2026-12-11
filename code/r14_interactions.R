# =====================================================================
# r14_interactions.R — 交互与增量分析 (直接检验审稿问题 #6)
# 1) 连续 ΔS×ΔO 乘法交互 (Cox, M3协变量框架)
# 2) 加法交互 RERI/AP (一致下降 vs 单流下降, delta 法 CI)
# 3) 增量预测: 基线模型 -> +ΔS -> +ΔO -> +两者 -> +四组指示
#    表观 C 统计量 + 10 折交叉验证 C + LR 检验
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
GRPS <- c("concordant_decline", "subj_only", "obj_only")
OUTS <- list(CHARLS = "adl", HRS = c("adl","iadl"), ELSA = c("adl","iadl"))

prep_cov <- function(d, cohn) {
  d <- merge(d, COV[[cohn]], by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(d)) d[is.na(d[[cc]]), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(d)) { md <- median(d[[cc]], na.rm = TRUE); d[is.na(d[[cc]]), (cc) := md] }
  if ("urban" %in% names(d)) d[is.na(d[["urban"]]), urban := 0]
  if (any(is.na(d[["educ"]]))) d[is.na(d[["educ"]]), educ := median(d[["educ"]], na.rm = TRUE)]
  if (any(is.na(d[["age1"]]))) d[is.na(d[["age1"]]), age1 := median(d[["age1"]], na.rm = TRUE)]
  if (any(is.na(d[["female"]]))) d[is.na(d[["female"]]), female := 0]
  d
}
base_cov <- function(cohn)
  paste0("age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta",
         if (cohn == "CHARLS") " + urban" else "", " + S0 + O0")

int_out <- list(); reri_out <- list(); c_out <- list()
set.seed(20261209)
for (cohn in c("CHARLS","HRS","ELSA")) {
  D0 <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  for (oc in OUTS[[cohn]]) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event"); zcol <- paste0(oc, "_zero")
    D <- D0[get(tcol) > 0 & !get(zcol) & !is.na(get(tcol))]
    D[, grp := factor(grp, levels = c("stable", GRPS))]
    bc <- base_cov(cohn); sv <- paste0("Surv(", tcol, ", ", ecol, ")")
    # ---- 1) 乘法交互 (连续) ----
    mi <- coxph(as.formula(paste0(sv, " ~ dS * dO + ", bc)), data = D)
    smi <- summary(mi)
    inm <- "dS:dO"
    if (inm %in% rownames(smi$coefficients)) {
      b <- smi$coefficients[inm, "coef"]; se <- smi$coefficients[inm, "se(coef)"]
      int_out[[length(int_out)+1]] <- data.table(cohort = cohn, outcome = oc, term = "dS:dO",
        beta = b, se = se, p = smi$coefficients[inm, grep("^Pr", colnames(smi$coefficients))[1]])
    }
    # 主效应
    for (t in c("dS","dO")) if (t %in% rownames(smi$coefficients)) {
      b <- smi$coefficients[t, "coef"]; se <- smi$coefficients[t, "se(coef)"]
      int_out[[length(int_out)+1]] <- data.table(cohort = cohn, outcome = oc, term = t,
        beta = b, se = se, p = smi$coefficients[t, grep("^Pr", colnames(smi$coefficients))[1]])
    }
    # ---- 2) 加法交互 RERI ----
    mg <- coxph(as.formula(paste0(sv, " ~ grp + ", bc)), data = D)
    V <- vcov(mg)
    nm <- paste0("grp", GRPS)
    b <- coef(mg)[nm]; Vb <- V[nm, nm]
    reri <- exp(b[1]) - exp(b[2]) - exp(b[3]) + 1   # conc - subj - obj + 1
    grd <- c(exp(b[1]), -exp(b[2]), -exp(b[3]))
    se_reri <- sqrt(t(grd) %*% Vb %*% grd)
    ap <- reri / exp(b[1])
    reri_out[[length(reri_out)+1]] <- data.table(cohort = cohn, outcome = oc,
      RERI = reri, RERI_lo = reri - 1.96*se_reri, RERI_hi = reri + 1.96*se_reri,
      RERI_p = 2*pnorm(-abs(reri/se_reri)), AP = ap)
    # ---- 3) 增量 C ----
    fml_str <- list(
      base   = paste0(sv, " ~ ", bc),
      plusS  = paste0(sv, " ~ dS + ", bc),
      plusO  = paste0(sv, " ~ dO + ", bc),
      plusSO = paste0(sv, " ~ dS + dO + ", bc),
      grp4   = paste0(sv, " ~ grp + ", bc))
    fits <- lapply(fml_str, function(s) coxph(as.formula(s), data = D))
    appC <- sapply(fits, function(f) concordance(f)$concordance)
    lr <- c(NA_real_,
            anova(fits$base, fits$plusS)$`Pr(>|Chi|)`[2],
            anova(fits$base, fits$plusO)$`Pr(>|Chi|)`[2],
            anova(fits$base, fits$plusSO)$`Pr(>|Chi|)`[2],
            anova(fits$base, fits$grp4)$`Pr(>|Chi|)`[2])
    names(lr) <- names(fits)
    # 10 折 CV (风险分数方向取补: 1 - C)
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
    for (i in seq_along(fits)) {
      nm2 <- names(fits)[i]
      c_out[[length(c_out)+1]] <- data.table(cohort = cohn, outcome = oc, model = nm2,
        C_apparent = appC[nm2], C_cv = cv_mean[nm2],
        deltaC_cv = cv_mean[nm2] - cv_mean["base"], LR_p_vs_base = lr[nm2])
    }
  }
}
INT <- rbindlist(int_out); RERI <- rbindlist(reri_out); CT <- rbindlist(c_out)
# 交互系数 DL 合并
mi_meta <- list()
for (oc in unique(INT$outcome)) for (t in unique(INT$term)) {
  x <- INT[outcome == oc & term == t]
  if (nrow(x) < 2) next
  r <- try(rma(yi = x$beta, sei = x$se, method = "DL"), silent = TRUE)
  if (inherits(r, "try-error")) next
  mi_meta[[length(mi_meta)+1]] <- data.table(outcome = oc, term = t, pooled_beta = r$b[1],
    lo = r$ci.lb, hi = r$ci.ub, p = r$pval, I2 = max(0, r$I2))
}
MIM <- rbindlist(mi_meta)
fwrite(INT, "out/rebuild/interaction_mult.csv")
fwrite(RERI, "out/rebuild/interaction_additive.csv")
fwrite(CT, "out/rebuild/increment_c.csv")
fwrite(MIM, "out/rebuild/interaction_mult_meta.csv")
cat("===== 乘法交互 (连续 ΔS×ΔO) 队列级 =====\n"); print(INT[term == "dS:dO"], digits = 3)
cat("\n===== 乘法交互合并 =====\n"); print(MIM, digits = 3)
cat("\n===== 加法交互 RERI =====\n"); print(RERI, digits = 3)
cat("\n===== 增量 C =====\n"); print(CT, digits = 3)
cat("saved interaction/increment outputs\n")
