# =====================================================================
# r16_cvd.R — 重建口径下 CVD/卒中/心脏病结局 (新事件时间 + M3 规格)
# 用途: 支撑或降级"结局特异性"叙事 (外部审稿问题 #8 关联项)
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
dm_raw <- jsonlite::fromJSON("data/death_maps.json", simplifyVector = FALSE)
death_map <- lapply(dm_raw, function(x) {
  v <- unlist(x); d <- data.table(id = names(v), dy = as.numeric(v))
  d[, id_key := gsub("[^0-9]", "", id)]; d
})
CFG <- list(CHARLS = list(f = "charls_long_ext.csv", w0 = 1L, w1 = 3L),
            HRS    = list(f = "hrs_long.csv",        w0 = 8L, w1 = 10L),
            ELSA   = list(f = "elsa_long.csv",       w0 = 2L, w1 = 4L))
GRPS <- c("concordant_decline", "subj_only", "obj_only")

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

res <- list()
for (cohn in c("CHARLS","HRS","ELSA")) {
  cfg <- CFG[[cohn]]
  L <- fread(file.path("data", cfg$f), colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, id_key := gsub("[^0-9]", "", id)]
  L[, ndup := .N, by = .(id_key, wave)]
  if (any(L$ndup > 1)) L <- L[, .SD[1], by = .(id_key, wave)]
  L[, ndup := NULL]
  D <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  D[, grp := factor(grp, levels = c("stable", GRPS))]
  yrT1v <- setNames(D$yrT1, D$id_key)
  dytab <- death_map[[cohn]]
  # T1 基线患病 (排除既往)
  base1 <- L[wave == cfg$w1, .(id_key, stroke1 = as.numeric(stroke), heart1 = as.numeric(hearte))]
  D <- merge(D, base1, by = "id_key", all.x = TRUE)
  fol <- L[wave > cfg$w1 & id_key %in% D$id_key, .(id_key, year,
        stroke = as.numeric(stroke), heart = as.numeric(hearte))]
  fol[, cvd := pmax(stroke, heart, na.rm = FALSE)]
  mk <- function(fol, vcol) {
    f <- fol[!is.na(get(vcol)), .(id_key, year, v = get(vcol))]
    setorder(f, id_key, year)
    ev1 <- f[v == 1][, .SD[1], by = id_key][, .(id_key, year, v)]
    negpre <- merge(ev1[, .(id_key, fy = year)], f[v == 0, .(id_key, ny = year)],
                    by = "id_key", all.x = TRUE)
    negpre <- negpre[!is.na(ny) & ny < fy]                      # [v2 修复] 仅首阳之前的阴性
    lastneg <- negpre[, .(lastneg = max(ny)), by = id_key]
    ev1 <- merge(ev1, lastneg, by = "id_key", all.x = TRUE)
    ev1[, time := (fifelse(is.na(lastneg), yrT1v[id_key], lastneg) + year)/2 - yrT1v[id_key]]
    seen_max <- f[, .(lastobs = max(year)), by = id_key]
    list(ev = ev1[, .(id_key, time)], seen = seen_max)
  }
  outs <- list(cvd = mk(fol, "cvd"), stroke = mk(fol, "stroke"), heart = mk(fol, "heart"))
  base_expr <- list(cvd = quote(stroke1 == 1 | heart1 == 1), stroke = quote(stroke1 == 1), heart = quote(heart1 == 1))
  for (oc in c("cvd","stroke","heart")) {
    d <- D[eval(base_expr[[oc]]) == FALSE | is.na(eval(base_expr[[oc]]))]
    d[, dyi := if (!is.null(dytab)) dytab$dy[match(id_key, dytab$id_key)] else NA_real_]
    ev <- outs[[oc]]$ev; seen <- outs[[oc]]$seen
    d <- merge(d, ev, by = "id_key", all.x = TRUE)
    d <- merge(d, seen, by = "id_key", all.x = TRUE)
    setnames(d, "time", "otime")
    d[, event := as.integer(!is.na(otime))]
    d[event == 0, otime := {
      died_i <- !is.na(dyi) & dyi > yrT1
      fifelse(died_i, fifelse(is.na(lastobs), dyi - 0.5, pmin(lastobs, dyi - 0.5)), lastobs) - yrT1
    }]
    d <- d[otime > 0 & !(event == 0 & is.na(lastobs) & !(!is.na(dyi) & dyi > yrT1))]
    fml <- as.formula(paste0("Surv(otime, event) ~ grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta",
                             if (cohn == "CHARLS") " + urban" else "", " + S0 + O0"))
    m <- coxph(fml, data = d)
    s <- summary(m)
    for (g in GRPS) {
      nm <- paste0("grp", g)
      if (!nm %in% rownames(s$coefficients)) next
      b <- s$coefficients[nm, "coef"]; se <- s$coefficients[nm, "se(coef)"]
      res[[length(res)+1]] <- data.table(cohort = cohn, outcome = oc, group = g,
        n = nrow(d), ev = sum(d$event), HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
        p = s$coefficients[nm, grep("^Pr", colnames(s$coefficients))[1]])
    }
  }
}
R <- rbindlist(res)
mres <- list()
for (oc in c("cvd","stroke","heart")) for (g in GRPS) {
  x <- R[outcome == oc & group == g]
  if (nrow(x) < 2) next
  r <- try(rma(yi = log(x$HR), sei = (log(x$hi)-log(x$lo))/(2*1.96), method = "DL"), silent = TRUE)
  if (inherits(r, "try-error")) next
  mres[[length(mres)+1]] <- data.table(outcome = oc, group = g, pooled_HR = exp(r$b[1]),
    lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval, I2 = max(0, r$I2))
}
M <- rbindlist(mres)
fwrite(R, "out/rebuild/cvd_common_cohorts.csv"); fwrite(M, "out/rebuild/cvd_common_meta.csv")
cat("===== CVD/卒中/心脏病 (重建口径, M3, DL合并) =====\n")
print(M[, .(outcome, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3), hi = round(hi,3),
  p = signif(p,3), I2 = round(I2,1))][order(outcome, group)], nrows = 30)
cat("saved cvd outputs\n")
