# S7: STROBE 流程图逐步排除数字（复刻 01_build_cohort.R 的纳排逻辑，逐级计数）
# 输出: out/strobe_flow.csv
library(data.table); library(jsonlite)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
if (!dir.exists("out")) dir.create("out")

dm_raw <- fromJSON("data/death_maps.json", simplifyVector = FALSE)
death_map <- lapply(dm_raw, function(x) { v <- unlist(x); data.table(id = names(v), dy = as.numeric(v)) })

CFG <- list(
  CHARLS = list(f = "data/charls_long_ext.csv", w0 = 1L, w1 = 3L, gait = "gait",     cog = c("tr20","ser7")),
  HRS    = list(f = "data/hrs_long.csv",        w0 = 8L, w1 = 10L, gait = "gait_sec", cog = c("tr20","ser7")),
  ELSA   = list(f = "data/elsa_long.csv",       w0 = 2L, w1 = 4L, gait = "gait_sec", cog = c("tr20","orient"))
)
zsc <- function(x) { mu <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE); if (is.na(s) || s <= 0) rep(NA_real_, length(x)) else (x - mu)/s }

flow_all <- list()
for (nm in names(CFG)) {
  cfg <- CFG[[nm]]
  L <- fread(cfg$f, colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, vis := 6 - as.numeric(sight)]; L[, hear_s := 6 - as.numeric(hear)]
  L[, gait_v := if (nm == "CHARLS") as.numeric(get(cfg$gait)) else -as.numeric(get(cfg$gait))]
  L[, cesd_n := -as.numeric(cesd10)]
  czcols <- paste0("cz_", cfg$cog)
  L[, (czcols) := lapply(cfg$cog, function(cc) zsc(get(cc))), by = wave]
  L[, cog := rowMeans(.SD, na.rm = TRUE), .SDcols = czcols]
  L[, cog_n := rowSums(!is.na(.SD)), .SDcols = czcols]; L[cog_n == 0, cog := NA_real_]
  L[, z_vis := zsc(vis), by = wave]; L[, z_hear := zsc(hear_s), by = wave]; L[, z_cesd := zsc(cesd_n), by = wave]
  L[, z_grip := zsc(as.numeric(grip)), by = wave]; L[, z_gait := zsc(gait_v), by = wave]
  L[, z_cog := cog]; L[, z_bmi := zsc(as.numeric(mbmi)), by = wave]
  L[, S := fifelse((!is.na(z_vis)) + (!is.na(z_hear)) + (!is.na(z_cesd)) >= 3, (z_vis + z_hear + z_cesd)/3, NA_real_)]
  L[, ok_n := (!is.na(z_grip)) + (!is.na(z_gait)) + (!is.na(z_cog)) + (!is.na(z_bmi))]
  L[, O := fifelse(ok_n >= 3, rowMeans(.SD, na.rm = TRUE), NA_real_), .SDcols = c("z_grip","z_gait","z_cog","z_bmi")]

  g0 <- L[wave == cfg$w0, .(id, S0 = S, O0 = O, age0 = age, adl0 = adla)]
  g1 <- L[wave == cfg$w1, .(id, S1 = S, O1 = O, adl1 = adla, yrT1 = year)]
  n0 <- nrow(g0)                                   # step 0: T0 波全部受访者
  g0a <- g0[age0 >= 50]; n_age <- nrow(g0a)        # step 1: 年龄≥50
  D <- merge(g0a, g1, by = "id"); n_both <- nrow(D)                 # step 2: T0∩T1 两波均在
  Dc <- D[!is.na(S0) & !is.na(O0) & !is.na(S1) & !is.na(O1)]; n_ic <- nrow(Dc)  # step 3: 双时点 IC 完整
  Da <- Dc[adl0 == 0 & adl1 == 0]; n_adlfree <- nrow(Da)            # step 4: 双时点无 ADL 困难

  # step 5: 随访时间>0（死亡截尾后）
  fol <- L[wave > cfg$w1, .(id, wave, year, adla)]
  dytab <- death_map[[nm]]
  if (!is.null(dytab)) fol[, dy := dytab$dy[match(id, dytab$id)]] else fol[, dy := NA_real_]
  fol_f <- fol[is.na(dy) | year <= dy]
  ev1 <- fol_f[!is.na(adla) & adla >= 1][, .SD[which.min(year)], by = id]
  seen <- fol_f[adla == 0 | is.na(adla)][, .(seen_yr = max(year)), by = id]
  yT1 <- setNames(Da$yrT1, Da$id)
  nev <- Da[!id %in% ev1$id]
  nev[, dyi := if (!is.null(dytab)) dytab$dy[match(id, dytab$id)] else NA_real_]
  nev <- merge(nev, seen_max <- seen, by = "id", all.x = TRUE)
  nev[, t := fifelse(!is.na(dyi) & dyi > yrT1,
        fifelse(is.na(seen_yr), pmax(0.5, dyi - yrT1 - 0.5), pmax(0.5, dyi - yrT1)),
        fifelse(is.na(seen_yr), 0.5, seen_yr - yrT1 + 0.5))]
  times <- c(ev1$year - yT1[ev1$id] - 0.5, nev$t)
  n_na <- sum(is.na(times))
  n_final <- sum(times > 0, na.rm = TRUE)
  if (n_na > 0) cat(nm, ": NA follow-up times =", n_na, "\n")

  flow_all[[nm]] <- data.table(
    cohort = nm,
    step = c("T0 wave respondents", "Aged >=50 at T0", "Present at both T0 and T1",
             "Complete subjective+objective IC at both waves", "Free of ADL difficulty at T0 and T1",
             "Follow-up time >0 (analytic sample)"),
    n = c(n0, n_age, n_both, n_ic, n_adlfree, n_final),
    excluded = c(NA, n0 - n_age, n_age - n_both, n_both - n_ic, n_ic - n_adlfree, n_adlfree - n_final))
}
F <- rbindlist(flow_all)
fwrite(F, "out/strobe_flow.csv")
print(F)
