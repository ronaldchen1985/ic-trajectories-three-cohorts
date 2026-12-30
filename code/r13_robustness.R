# =====================================================================
# r13_robustness.R — 稳健性分析, 全部跟随主模型 M3 规格
# Fine-Gray(M3) / PH检验(M3) / MI(m=20, M3) / E-value(原始+常见结局HR→RR换算校正)
# =====================================================================
suppressMessages({library(data.table); library(survival); library(cmprsk); library(mice); library(metafor)})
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
cov_rhs <- function(cohn)
  paste0("grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta",
         if (cohn == "CHARLS") " + urban" else "", " + S0 + O0")

fg_out <- list(); ph_out <- list(); mi_out <- list()
for (cohn in c("CHARLS","HRS","ELSA")) {
  D0 <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  for (oc in OUTS[[cohn]]) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event")
    dcol <- paste0(oc, "_died"); zcol <- paste0(oc, "_zero")
    D <- D0[get(tcol) > 0 & !get(zcol) & !is.na(get(tcol))]
    D[, grp := factor(grp, levels = c("stable", GRPS))]
    # ---- Fine-Gray M3 ----
    # [v2 修正] 死亡晚于末次观察者, 竞争事件时间取死亡时点 max(死亡年-0.5, 末次观察)-T1
    #          (v1 在末次观察处截尾, 丢失该类竞争事件, 如 CHARLS 112 例)
    loc <- paste0(oc, "_lastobs")
    D[, fgtime := get(tcol)]
    didx <- which(D[[ecol]] == 0 & D[[dcol]] == TRUE)
    if (length(didx)) D[didx, fgtime := pmax(death_year - 0.5, get(loc), na.rm = TRUE) - yrT1]
    D <- D[fgtime > 0]
    fstatus <- with(D, ifelse(get(ecol) == 1, 1, ifelse(get(dcol) == TRUE, 2, 0)))
    cov1 <- model.matrix(as.formula(paste0("~ ", cov_rhs(cohn))), data = D)[, -1]
    cov1 <- cov1[, apply(cov1, 2, function(x) length(unique(x)) > 1), drop = FALSE]
    r <- crr(D$fgtime, fstatus, cov1, failcode = 1, cencode = 0)
    s <- summary(r)
    for (g in GRPS) {
      i <- grep(paste0("^grp", g, "$"), rownames(s$coef))
      if (!length(i)) next
      b <- s$coef[i, "coef"]; se <- s$coef[i, "se(coef)"]
      fg_out[[length(fg_out)+1]] <- data.table(cohort = cohn, outcome = oc, group = g,
        sHR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se), p = s$coef[i, "p-value"],
        n = nrow(D), n_death = sum(fstatus == 2))
    }
    # ---- PH 检验 M3 ----
    m <- coxph(as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", cov_rhs(cohn))), data = D)
    z <- cox.zph(m)
    for (tm in rownames(z$table))
      ph_out[[length(ph_out)+1]] <- data.table(cohort = cohn, outcome = oc, term = tm,
        chisq = z$table[tm,"chisq"], df = z$table[tm,"df"], p = z$table[tm,"p"])
    # ---- MI (m=20) M3 ----
    keep <- c("id_key", tcol, ecol, "grp","age1","female","educ",
              "married","smokev","smoken","drink","ncomor","shlta","S0","O0")
    if (cohn == "CHARLS") keep <- c(keep, "urban")
    dd <- D[, ..keep]
    for (v in c("married","smokev","smoken","drink")) if (v %in% names(dd)) dd[[v]] <- factor(dd[[v]], levels = c(0,1))
    if ("urban" %in% names(dd)) dd[["urban"]] <- factor(dd[["urban"]], levels = c(0,1))
    meth <- mice::make.method(dd)
    for (v in c("married","smokev","smoken","drink")) if (v %in% names(dd)) meth[v] <- "logreg"
    for (v in c("educ","ncomor","shlta","S0","O0")) if (v %in% names(dd)) meth[v] <- "pmm"
    if ("urban" %in% names(dd)) meth["urban"] <- "logreg"
    imp <- mice(dd, m = 20, maxit = 5, method = meth, printFlag = FALSE, seed = 2026)
    fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", cov_rhs(cohn)))
    bs <- matrix(NA_real_, 20, length(GRPS), dimnames = list(NULL, GRPS))
    vs <- matrix(NA_real_, 20, length(GRPS))
    for (i in 1:20) {
      di <- as.data.table(mice::complete(imp, i)); di[, grp := factor(grp, levels = c("stable", GRPS))]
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
      m_ <- mean(bi); W <- mean(vi); B <- var(bi); V <- W + (1 + 1/20)*B
      mi_out[[length(mi_out)+1]] <- data.table(cohort = cohn, outcome = oc, group = g,
        HR = exp(m_), lo = exp(m_-1.96*sqrt(V)), hi = exp(m_+1.96*sqrt(V)),
        p = 2*pnorm(-abs(m_/sqrt(V))))
    }
  }
}
FG <- rbindlist(fg_out); PH <- rbindlist(ph_out); MI <- rbindlist(mi_out)
fwrite(FG, "out/rebuild/fg_common.csv"); fwrite(PH, "out/rebuild/ph_common.csv")
fwrite(MI, "out/rebuild/mi_common_cohorts.csv")
# MI meta
mim <- list()
for (oc in unique(MI$outcome)) for (g in GRPS) {
  x <- MI[outcome == oc & group == g]
  if (nrow(x) < 2) next
  r <- rma(yi = log(x$HR), sei = (log(x$hi)-log(x$lo))/(2*1.96), method = "DL")
  mim[[length(mim)+1]] <- data.table(outcome = oc, group = g, pooled_HR = exp(r$b[1]),
    lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval, I2 = max(0, r$I2))
}
MIM <- rbindlist(mim); fwrite(MIM, "out/rebuild/mi_common_meta.csv")

# ---- E-value (主结果: meta_common_all M3) ----
# 常见结局 HR→RR 换算按 VanderWeele & Ding 2017 Table 2:
#   RR ≈ (1 - 0.5^sqrt(HR)) / (1 - 0.5^(1/sqrt(HR)))   [HR >= 1]
# (此前误用 sqrt(HR) — 该式是 OR 的换算, 不适用于 HR)
ev_fun <- function(rr) rr + sqrt(rr*(rr-1))
hr2rr <- function(hr) (1 - 0.5^sqrt(hr)) / (1 - 0.5^(1/sqrt(hr)))
M3 <- fread("out/rebuild/meta_common_all.csv")[k == 0.5 & model == 3]
EV <- M3[, .(outcome, group, HR = pooled_HR, lo)]
EV[, eval_raw := ev_fun(HR)][, eval_ci := ev_fun(lo)]
EV[, eval_hrcommon := ev_fun(hr2rr(HR))][, eval_hrcommon_ci := ev_fun(hr2rr(lo))]
fwrite(EV, "out/rebuild/evalue_common.csv")

cat("===== Fine-Gray M3 =====\n"); print(FG[, .(cohort, outcome, group, sHR = round(sHR,3),
  lo = round(lo,3), hi = round(hi,3), p = signif(p,3))], nrows = 40)
cat("\n===== MI(m=20) M3 meta =====\n"); print(MIM[, .(outcome, group, pooled_HR = round(pooled_HR,3),
  lo = round(lo,3), hi = round(hi,3), p = signif(p,3))], nrows = 20)
cat("\n===== PH GLOBAL =====\n"); print(PH[term == "GLOBAL"], nrows = 10)
cat("\n===== PH 单项 p<0.05 =====\n"); print(PH[term != "GLOBAL" & p < 0.05], nrows = 30)
cat("\n===== E-value =====\n"); print(EV, digits = 3)
cat("saved fg/ph/mi/evalue outputs\n")
