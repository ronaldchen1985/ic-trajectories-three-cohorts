# =====================================================================
# r20_elsa2012_sensitivity.R — ELSA 随访截断至 2012 (死亡登记窗口内) 敏感性
# 该窗口内 ELSA 死亡登记完整 => Cox 与 Fine-Gray 均无 ascertainment 缺口
# 输出: 单队列 M3 Cox HR + FG sHR (ADL5 / IADL4)
# =====================================================================
suppressMessages({library(data.table); library(survival); library(cmprsk)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")[["ELSA 0.5"]]
cv <- fread("data/covar_ELSA.csv", colClasses = list(character = "id"))
cv[, id_key := gsub("[^0-9]", "", id)]
D <- merge(copy(P), cv, by = "id_key", all.x = TRUE)
for (cc in c("married","smokev","smoken","drink")) D[is.na(get(cc)), (cc) := 0]
for (cc in c("ncomor","shlta")) D[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
D$educ[is.na(D$educ)] <- median(D$educ, na.rm = TRUE)
GRPS <- c("concordant_decline", "subj_only", "obj_only")
D[, grp := factor(grp, levels = c("stable", GRPS))]
D[, t_max := 2012 - yrT1]
RHS <- "grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta + S0 + O0"

out <- list()
for (oc in c("adl","iadl")) {
  tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event")
  dcol <- paste0(oc, "_died"); loc <- paste0(oc, "_lastobs")
  d <- D[get(tcol) > 0 & !get(sub("_time", "_zero", tcol)) & !is.na(get(tcol)) & t_max > 0]
  # 截断: 事件/删失时间 > t_max => t_max 处删失; 窗口外死亡不再计为竞争事件
  d[, t2 := pmin(get(tcol), t_max)]
  d[, e2 := fifelse(get(tcol) <= t_max, as.numeric(get(ecol)), 0)]
  d[, died2 := get(dcol) == TRUE & (death_year - yrT1) <= t_max]
  # Cox M3
  m <- coxph(as.formula(paste0("Surv(t2, e2) ~ ", RHS)), data = d)
  s <- summary(m)
  for (g in GRPS) {
    nm <- paste0("grp", g)
    b <- s$coefficients[nm, "coef"]; se <- s$coefficients[nm, "se(coef)"]
    out[[length(out)+1]] <- data.table(cohort = "ELSA", outcome = oc, model = "cox_M3_trunc2012",
      group = g, HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
      p = s$coefficients[nm, grep("^Pr", colnames(s$coefficients))[1]],
      n = nrow(d), ev = sum(d$e2), n_death = sum(d$died2))
  }
  # Fine-Gray M3 (窗口内死亡登记完整)
  d[, fgtime := t2]
  didx <- which(d$e2 == 0 & d$died2)
  if (length(didx)) d[didx, fgtime := pmax(death_year - 0.5, get(loc), na.rm = TRUE) - yrT1]
  d <- d[fgtime > 0]
  fstatus <- with(d, ifelse(e2 == 1, 1, ifelse(died2, 2, 0)))
  cov1 <- model.matrix(as.formula(paste0("~ ", RHS)), data = d)[, -1]
  cov1 <- cov1[, apply(cov1, 2, function(x) length(unique(x)) > 1), drop = FALSE]
  r <- crr(d$fgtime, fstatus, cov1, failcode = 1, cencode = 0)
  s2 <- summary(r)
  for (g in GRPS) {
    i <- grep(paste0("^grp", g, "$"), rownames(s2$coef))
    b <- s2$coef[i, "coef"]; se <- s2$coef[i, "se(coef)"]
    out[[length(out)+1]] <- data.table(cohort = "ELSA", outcome = oc, model = "fg_M3_trunc2012",
      group = g, HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
      p = s2$coef[i, "p-value"], n = nrow(d), ev = sum(fstatus == 1), n_death = sum(fstatus == 2))
  }
}
R <- rbindlist(out)
fwrite(R, "out/rebuild/elsa2012_meta.csv")
cat("\n===== ELSA 随访截断至 2012 =====\n")
print(R[, .(outcome, model, group, HR = round(HR,3), lo = round(lo,3),
  hi = round(hi,3), p = signif(p,3), n, ev, n_death)], nrows = 20)
cat("\nsaved elsa2012_meta.csv\n")
