# =====================================================================
# r12_sensitivities.R — 敏感性分析全套, 均跟随主模型 M3 规格 (M2协变量+S0+O0)
# S2 基线SD阈值 | S3 基线锚定标准化 | S4 剔除BMI | S5 完整4/4域
# S6 原生结局定义 | S7 事件时间约定 | (S1 k=0.25 已在 r11 输出)
# 结局: ADL5 三队列; IADL4 仅 HRS+ELSA (除 S6 仅 ADL 原生)
# =====================================================================
suppressMessages({library(data.table); library(survival); library(metafor); library(jsonlite)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
dir.create("out/rebuild", showWarnings = FALSE, recursive = TRUE)

P <- readRDS("out/rebuild/panels_common.rds")
COV <- lapply(c("CHARLS","HRS","ELSA"), function(n)
  fread(sprintf("data/covar_%s.csv", n), colClasses = list(character = "id")))
names(COV) <- c("CHARLS","HRS","ELSA")
for (nm in names(COV)) COV[[nm]][, id_key := gsub("[^0-9]", "", id)]
dm_raw <- jsonlite::fromJSON("data/death_maps.json", simplifyVector = FALSE)
death_map <- lapply(dm_raw, function(x) {
  v <- unlist(x); d <- data.table(id = names(v), dy = as.numeric(v))
  d[, id_key := gsub("[^0-9]", "", id)]
  d
})
CFG <- list(
  CHARLS = list(f = "charls_long_ext.csv", w0 = 1L, w1 = 3L, gait = "gait",    cog = c("tr20","ser7")),
  HRS    = list(f = "hrs_long.csv",        w0 = 8L, w1 = 10L, gait = "gait_sec", cog = c("tr20","ser7")),
  ELSA   = list(f = "elsa_long.csv",       w0 = 2L, w1 = 4L, gait = "gait_sec", cog = c("tr20","orient"))
)
GRPS <- c("concordant_decline", "subj_only", "obj_only")
zsc <- function(x) { mu <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE); if (is.na(s) || s <= 0) rep(NA_real_, length(x)) else (x - mu)/s }

prep_cov <- function(d, cohn) {
  d <- merge(d, COV[[cohn]], by = "id_key", all.x = TRUE, suffixes = c("", "_c"))
  for (cc in c("married","smokev","smoken","drink")) if (cc %in% names(d)) d[is.na(get(cc)), (cc) := 0]
  for (cc in c("ncomor","shlta")) if (cc %in% names(d)) d[is.na(get(cc)), (cc) := median(get(cc), na.rm = TRUE)]
  if ("urban" %in% names(d)) d[is.na(urban), urban := 0]
  d$educ[is.na(d$educ)] <- median(d$educ, na.rm = TRUE)
  d
}

fml_m3 <- function(oc, cohn)
  as.formula(paste0("Surv(", oc, "_time, ", oc, "_event) ~ grp + age1 + female + educ + married + smokev + smoken + drink + ncomor + shlta",
                    if (cohn == "CHARLS") " + urban" else "", " + S0 + O0"))

fit_m3 <- function(d, oc, cohn, variant) {
  tcol <- paste0(oc, "_time"); ecol <- paste0(oc, "_event"); zcol <- paste0(oc, "_zero")
  d <- d[get(tcol) > 0 & !get(zcol) & !is.na(get(tcol))]
  if (!nrow(d)) return(NULL)
  d[, grp := factor(grp, levels = c("stable", GRPS))]
  m <- coxph(fml_m3(oc, cohn), data = d)
  s <- summary(m)
  out <- list()
  for (g in GRPS) {
    nm <- paste0("grp", g)
    if (!nm %in% rownames(s$coefficients)) next
    b <- s$coefficients[nm, "coef"]; se <- s$coefficients[nm, "se(coef)"]
    out[[g]] <- data.table(variant = variant, cohort = cohn, outcome = oc, group = g,
      n = nrow(d), ev = sum(d[[ecol]]), HR = exp(b), lo = exp(b-1.96*se), hi = exp(b+1.96*se),
      p = s$coefficients[nm, grep("^Pr", colnames(s$coefficients))[1]])
  }
  rbindlist(out)
}

meta_dl <- function(Rsub) {
  outs <- list()
  for (vt in unique(Rsub$variant)) for (oc in unique(Rsub$outcome)) for (g in GRPS) {
    x <- Rsub[variant == vt & outcome == oc & group == g]
    if (nrow(x) < 2) next
    b <- log(x$HR); se <- (log(x$hi)-log(x$lo))/(2*1.96)
    r <- try(rma(yi = b, sei = se, method = "DL"), silent = TRUE)
    if (inherits(r, "try-error")) next
    outs[[length(outs)+1]] <- data.table(variant = vt, outcome = oc, group = g, ncohort = nrow(x),
      pooled_HR = exp(r$b[1]), lo = exp(r$ci.lb), hi = exp(r$ci.ub), p = r$pval, I2 = max(0, r$I2))
  }
  rbindlist(outs)
}

classify <- function(dS, dO, k) {
  thrS <- -k * sd(dS, na.rm = TRUE); thrO <- -k * sd(dO, na.rm = TRUE)
  decS <- dS <= thrS; decO <- dO <= thrO
  fcase(decS & decO, "concordant_decline", decS & !decO, "subj_only",
        !decS & decO, "obj_only", default = "stable")
}

res <- list()
OUTS <- list(CHARLS = "adl", HRS = c("adl","iadl"), ELSA = c("adl","iadl"))

for (cohn in c("CHARLS","HRS","ELSA")) {
  D <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  # ---- S2: 基线 SD 阈值 ----
  d2 <- copy(D); d2[, grp := classify(S1 - S0 <= 0, O1 - O0 <= 0, 0.5)]  # 占位, 下句覆盖
  thrS0 <- -0.5 * sd(d2$S0, na.rm = TRUE); thrO0 <- -0.5 * sd(d2$O0, na.rm = TRUE)
  d2[, grp := fcase((S1 - S0) <= thrS0 & (O1 - O0) <= thrO0, "concordant_decline",
                    (S1 - S0) <= thrS0, "subj_only",
                    (O1 - O0) <= thrO0, "obj_only", default = "stable")]
  for (oc in OUTS[[cohn]]) res[[length(res)+1]] <- fit_m3(d2, oc, cohn, "S2_baselineSD")

  # ---- S4: 剔除 BMI (O=握力+步速+认知, 3/3) ----
  d4 <- copy(D)
  d4[, O_nb0 := rowMeans(.SD, na.rm = TRUE), .SDcols = c("z_grip0","z_gait0","z_cog0")]
  d4[, O_nb1 := rowMeans(.SD, na.rm = TRUE), .SDcols = c("z_grip1","z_gait1","z_cog1")]
  n0 <- rowSums(!is.na(d4[, c("z_grip0","z_gait0","z_cog0")])); n1 <- rowSums(!is.na(d4[, c("z_grip1","z_gait1","z_cog1")]))
  d4[n0 < 3 | n1 < 3, grp := NA_character_]
  d4[, O0 := O_nb0]; d4[, O1 := O_nb1]
  d4[!is.na(grp), grp := classify(S1 - S0, O1 - O0, 0.5)]
  d4 <- d4[!is.na(grp)]
  for (oc in OUTS[[cohn]]) res[[length(res)+1]] <- fit_m3(d4, oc, cohn, "S4_dropBMI")

  # ---- S5: 完整 4/4 客观域 ----
  d5 <- copy(D)[ok0 == 4 & ok1 == 4]
  for (oc in OUTS[[cohn]]) res[[length(res)+1]] <- fit_m3(d5, oc, cohn, "S5_complete4")

  # ---- [v2 新增] S9: O 域组成跨波一致 (对方口径, 原始 z + Δ-SD 阈值) ----
  d9 <- copy(D)
  m0 <- apply(!is.na(d9[, .(z_grip0, z_gait0, z_cog0, z_bmi0)]), 1, paste, collapse = "")
  m1 <- apply(!is.na(d9[, .(z_grip1, z_gait1, z_cog1, z_bmi1)]), 1, paste, collapse = "")
  d9 <- d9[m0 == m1]
  for (oc in OUTS[[cohn]]) res[[length(res)+1]] <- fit_m3(d9, oc, cohn, "S9_maskO")

  # ---- S7: 事件时间约定 (仅 ADL) ----
  for (cv in c("right","old05")) {
    d7 <- copy(D)
    d7[, adl_time := if (cv == "right") adl_firstpos - yrT1 else adl_firstpos - yrT1 - 0.5]
    d7[adl_event == 0, adl_time := D$adl_time[D$adl_event == 0]]
    d7 <- d7[adl_time > 0]
    res[[length(res)+1]] <- fit_m3(d7, "adl", cohn, paste0("S7_", cv))
  }
}

# ---- S3: 基线锚定标准化 (从 long 数据重建) ----
for (cohn in c("CHARLS","HRS","ELSA")) {
  cfg <- CFG[[cohn]]
  L <- fread(file.path("data", cfg$f), colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, id_key := gsub("[^0-9]", "", id)]
  L[, ndup := .N, by = .(id_key, wave)]
  if (any(L$ndup > 1)) L <- L[, .SD[1], by = .(id_key, wave)]
  L[, ndup := NULL]
  L[, vis := 6 - as.numeric(sight)]; L[, hear_s := 6 - as.numeric(hear)]
  L[, gait_v := if (cohn == "CHARLS") as.numeric(get(cfg$gait)) else -as.numeric(get(cfg$gait))]
  L[, cesd_n := -as.numeric(cesd10)]
  for (cc in cfg$cog) L[, paste0("raw_", cc) := as.numeric(get(cc))]
  # T0 锚: 用该队列 T0 波全部 50+ 受访者的均值/SD
  T0 <- L[wave == cfg$w0 & age >= 50]
  anch <- sapply(c("vis","hear_s","cesd_n","grip","gait_v","mbmi", paste0("raw_", cfg$cog)),
                 function(v) c(mean(as.numeric(T0[[v]]), na.rm = TRUE), sd(as.numeric(T0[[v]]), na.rm = TRUE)))
  for (v in c("vis","hear_s","cesd_n","grip","gait_v","mbmi", paste0("raw_", cfg$cog))) {
    mu <- anch[1, v]; sdd <- anch[2, v]
    L[, paste0("za_", v) := (as.numeric(get(v)) - mu)/sdd]
  }
  zc <- paste0("za_raw_", cfg$cog)
  L[, cog_a := rowMeans(.SD, na.rm = TRUE), .SDcols = zc]
  L[, cn := rowSums(!is.na(.SD)), .SDcols = zc]; L[cn == 0, cog_a := NA_real_]
  L[, S_a := fifelse((!is.na(za_vis)) + (!is.na(za_hear_s)) + (!is.na(za_cesd_n)) >= 3,
                     (za_vis + za_hear_s + za_cesd_n)/3, NA_real_)]
  L[, ok_a := (!is.na(za_grip)) + (!is.na(za_gait_v)) + (!is.na(cog_a)) + (!is.na(za_mbmi))]
  L[, O_a := fifelse(ok_a >= 3, rowMeans(.SD, na.rm = TRUE), NA_real_),
    .SDcols = c("za_grip","za_gait_v","cog_a","za_mbmi")]
  g0 <- L[wave == cfg$w0, .(id_key, S0 = S_a, O0 = O_a)]
  g1 <- L[wave == cfg$w1, .(id_key, S1 = S_a, O1 = O_a)]
  D0 <- copy(P[[paste(cohn, 0.5)]])[, .(id_key)]
  D3 <- merge(D0, g0, by = "id_key"); D3 <- merge(D3, g1, by = "id_key")
  D3 <- merge(D3, P[[paste(cohn, 0.5)]][, .(id_key, age1, female, educ, yrT1,
        adl_time, adl_event, adl_died, adl_zero, iadl_time, iadl_event, iadl_died, iadl_zero)], by = "id_key")
  D3 <- D3[!is.na(S0) & !is.na(O0) & !is.na(S1) & !is.na(O1)]
  D3[, grp := classify(S1 - S0, O1 - O0, 0.5)]
  D3 <- prep_cov(D3, cohn)
  for (oc in OUTS[[cohn]]) res[[length(res)+1]] <- fit_m3(D3, oc, cohn, "S3_anchorT0")

  # ---- [v2 新增] S8: 锚定 z + 基线 SD 阈值 (对方主口径复刻) ----
  D8 <- copy(D3)
  thrS8 <- -0.5 * sd(D8$S0, na.rm = TRUE); thrO8 <- -0.5 * sd(D8$O0, na.rm = TRUE)
  D8[, grp := fcase((S1 - S0) <= thrS8 & (O1 - O0) <= thrO8, "concordant_decline",
                    (S1 - S0) <= thrS8, "subj_only",
                    (O1 - O0) <= thrO8, "obj_only", default = "stable")]
  for (oc in OUTS[[cohn]]) res[[length(res)+1]] <- fit_m3(D8, oc, cohn, "S8_anchor_baseSD")

  # ---- S6: 原生 ADL 结局 (同一中点口径) ----
  dytab <- death_map[[cohn]]
  fol <- L[wave > cfg$w1 & id_key %in% D0$id_key, .(id_key, year, v = as.numeric(adla))]
  fol <- fol[!is.na(v)]
  setorder(fol, id_key, year)
  ev1 <- fol[v >= 1][, .SD[1], by = id_key][, .(id_key, year, v)]
  negpre <- merge(ev1[, .(id_key, fy = year)], fol[v == 0, .(id_key, ny = year)],
                  by = "id_key", all.x = TRUE)
  negpre <- negpre[!is.na(ny) & ny < fy]                        # [v2 修复] 仅首阳之前的阴性
  lastneg <- negpre[, .(lastneg = max(ny)), by = id_key]
  ev1 <- merge(ev1, lastneg, by = "id_key", all.x = TRUE)
  yrT1v <- setNames(D3$yrT1, D3$id_key)
  ev1[, time := (fifelse(is.na(lastneg), yrT1v[id_key], lastneg) + year)/2 - yrT1v[id_key]]
  seen_max <- fol[, .(lastobs = max(year)), by = id_key]
  D6 <- prep_cov(copy(P[[paste(cohn, 0.5)]]), cohn)
  D6[, adl_time := NULL][, adl_event := NULL][, adl_zero := NULL]
  D6 <- merge(D6, rbindlist(list(
    data.table(id_key = ev1$id_key, time = ev1$time, event = 1L, zero = FALSE),
    data.table(id_key = setdiff(D6$id_key, ev1$id_key), time = NA_real_, event = 0L, zero = FALSE))), by = "id_key")
  D6 <- merge(D6, seen_max, by = "id_key", all.x = TRUE)
  D6[, dyi := if (!is.null(dytab)) dytab$dy[match(id_key, dytab$id_key)] else NA_real_]
  D6[, died_i := !is.na(dyi) & dyi > yrT1]
  D6[event == 0, time := fifelse(died_i, fifelse(is.na(lastobs), dyi - 0.5, pmin(lastobs, dyi - 0.5)), lastobs) - yrT1]
  D6[event == 0 & is.na(time), zero := TRUE]
  D6 <- D6[(time > 0 & !zero) | event == 1]
  setnames(D6, c("time","event","zero"), c("adl_time","adl_event","adl_zero"))
  res[[length(res)+1]] <- fit_m3(D6, "adl", cohn, "S6_nativeADL")
}

R <- rbindlist(res, fill = TRUE)
M <- meta_dl(R)
fwrite(R, "out/rebuild/sens_variants_cohorts.csv")
fwrite(M, "out/rebuild/sens_variants_meta.csv")
cat("===== 敏感性分析 (M3 规格, DL合并, ADL=ADL5) =====\n")
print(M[outcome == "adl", .(variant, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3),
  hi = round(hi,3), p = signif(p,3), I2 = round(I2,1))][order(variant, group)], nrows = 60)
cat("\n===== IADL4 =====\n")
print(M[outcome == "iadl", .(variant, group, pooled_HR = round(pooled_HR,3), lo = round(lo,3),
  hi = round(hi,3), p = signif(p,3), I2 = round(I2,1))][order(variant, group)], nrows = 60)
cat("saved sens_variants_*.csv\n")
