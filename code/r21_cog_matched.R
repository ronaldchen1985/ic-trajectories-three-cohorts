# =====================================================================
# r21_cog_matched.R — 域匹配认知子分析: 主观(自评记忆) vs 客观(认知测验)
# 与主管线同构: 逐波 z (全波样本), Δ = T1-T0, 0.5 SD(Δ) 阈值四分组, Cox M3
# 结局: ADL5 三队列, IADL4 HRS+ELSA; 合并 DL
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

CFG <- list(
  CHARLS = list(f = "charls_long_ext.csv", w0 = 1L, w1 = 3L, cog = c("tr20","ser7")),
  HRS    = list(f = "hrs_long.csv",        w0 = 8L, w1 = 10L, cog = c("tr20","ser7")),
  ELSA   = list(f = "elsa_long.csv",       w0 = 2L, w1 = 4L, cog = c("tr20","orient")))
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
P <- readRDS("out/rebuild/panels_common.rds")
GRPS <- c("concordant_decline", "subj_only", "obj_only")
zsc <- function(x) { mu <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE); if (is.na(s) || s <= 0) rep(NA_real_, length(x)) else (x - mu)/s }

res <- list(); covrep <- list()
for (nm in names(CFG)) {
  cfg <- CFG[[nm]]
  L <- fread(file.path("data", cfg$f), colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, id_key := gsub("[^0-9]", "", id)]
  L[, ndup := .N, by = .(id_key, wave)]
  if (any(L$ndup > 1)) L <- L[, .SD[1], by = .(id_key, wave)]
  # 客观认知 z (与 r10 相同: 全波样本内标准化)
  czcols <- paste0("cz_", cfg$cog)
  L[, (czcols) := lapply(cfg$cog, function(cc) zsc(as.numeric(get(cc)))), by = wave]
  L[, Oc := rowMeans(.SD, na.rm = TRUE), .SDcols = czcols]
  L[, Oc_n := rowSums(!is.na(.SD)), .SDcols = czcols]
  L[Oc_n == 0, Oc := NA_real_]
  ocw <- L[wave %in% c(cfg$w0, cfg$w1), .(id_key, wave, Oc)]
  ocw <- dcast(ocw, id_key ~ wave, value.var = "Oc")
  setnames(ocw, c("id_key", "Oc0", "Oc1"))
  # 主观记忆 z (全提取样本内逐波标准化)
  sm <- fread(sprintf("data/slfmem_%s.csv", nm), colClasses = list(character = "id"))
  sm[, id_key := gsub("[^0-9]", "", id)]
  sm[, `:=`(Sc0 = zsc(slfmem_t0), Sc1 = zsc(slfmem_t1))]
  D <- merge(P[[paste(nm, 0.5)]], ocw, by = "id_key")
  D <- merge(D, sm[, .(id_key, Sc0, Sc1)], by = "id_key", all.x = TRUE)
  covrep[[nm]] <- data.table(cohort = nm, n_panel = nrow(D),
    n_complete = nrow(D[!is.na(Sc0) & !is.na(Sc1) & !is.na(Oc0) & !is.na(Oc1)]))
  D <- D[!is.na(Sc0) & !is.na(Sc1) & !is.na(Oc0) & !is.na(Oc1)]
  # 轨迹组
  dS <- D$Sc1 - D$Sc0; dO <- D$Oc1 - D$Oc0
  thrS <- -0.5 * sd(dS); thrO <- -0.5 * sd(dO)
  D[, grpc := factor(fcase(dS <= thrS & dO <= thrO, "concordant_decline",
                           dS <= thrS, "subj_only",
                           dO <= thrO, "obj_only",
                           default = "stable"),
                     levels = c("stable", GRPS))]
  # 协变量 (T1, 与主模型一致)
  cv <- COV[[nm]]
  D <- merge(D, cv, by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(D)) D[is.na(get(cc)), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(D)) D[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
  if ("urban" %in% names(D)) D[is.na(urban), urban := 0]
  D$educ[is.na(D$educ)] <- median(D$educ, na.rm = TRUE)
  outs <- if (nm == "CHARLS") c("adl") else c("adl","iadl")
  for (oc in outs) {
    tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event")
    d <- D[get(tcol) > 0 & !get(sub("_time", "_zero", tcol)) & !is.na(get(tcol))]
    base <- "grpc + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta"
    if (nm == "CHARLS") base <- paste0(base, " + urban")
    fml <- as.formula(paste0("Surv(", tcol, ", ", ecol, ") ~ ", base, " + Sc0 + Oc0"))
    m <- coxph(fml, data = d)
    s <- summary(m)
    for (g in GRPS) {
      nm2 <- paste0("grpc", g)
      b <- s$coefficients[nm2, "coef"]; se <- s$coefficients[nm2, "se(coef)"]
      res[[length(res)+1]] <- data.table(cohort = nm, outcome = oc, group = g,
        n = nrow(d), ev = sum(d[[ecol]]),
        HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
        p = s$coefficients[nm2, grep("^Pr", colnames(s$coefficients))[1]])
    }
  }
}
R <- rbindlist(res)
R[, outcome := ifelse(outcome == "adl", "ADL5", "IADL4")]
fwrite(R, "out/rebuild/cog_matched_cohorts.csv")
CR <- rbindlist(covrep); fwrite(CR, "out/rebuild/cog_matched_coverage.csv")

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
fwrite(M, "out/rebuild/cog_matched_meta.csv")
cat("\n===== 覆盖率 =====\n"); print(CR)
cat("\n===== 域匹配认知子分析: 合并 HR =====\n")
print(M[, .(outcome, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3),
  hi = round(hi,3), p = signif(p,3), I2 = round(I2,1))])
cat("\n===== 队列级 =====\n")
print(R[, .(cohort, outcome, group, n, ev, HR = round(HR,3), lo = round(lo,3), hi = round(hi,3))], nrows = 20)
cat("\nsaved cog_matched_*.csv\n")
