# =====================================================================
# r10_rebuild_panels.R — 重建版队列构建 (共同条目结局 + 修正事件时间)
# 修复点 (对应外部审稿):
#   [结局] 共同条目 ADL5 (三队列同构 5 项, difficulty), IADL4 (HRS+ELSA)
#   [时间] 事件时间 = (末次阴性波年 + 首次阳性波年)/2 - T1年 (真实区间中点)
#   [删失] 非事件: 最后有效观察波年 - T1年; NA 结局波不计入观察;
#          无任何 T1 后有效结局记录且未死亡 => 排除 (零随访);
#          死亡无结局记录 => 删失于 死亡年-T1年-0.5
#   [风险集] T0/T1 共同条目 ADL5 均=0; [v3] IADL4 独立风险集 T0/T1 均=0 (结局特异)
#   [暴露] 与原 01 一致: 逐波 z, S=3域全需, O>=3/4域, Δ<=-k*SD(Δ), k=0.5/0.25
# 输出: out/rebuild/panels_common.rds, panel CSV, strobe_flow_common.csv
# =====================================================================
suppressMessages({library(data.table); library(jsonlite)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
dir.create("out/rebuild", showWarnings = FALSE, recursive = TRUE)

dm_raw <- jsonlite::fromJSON("data/death_maps.json", simplifyVector = FALSE)
death_map <- lapply(dm_raw, function(x) {
  v <- unlist(x); d <- data.table(id = names(v), dy = as.numeric(v))
  d[, id_key := gsub("[^0-9]", "", id)]  # 与面板 id_key 同口径 (HRS id 含连字符)
  d
})

CFG <- list(
  CHARLS = list(f = "charls_long_ext.csv", w0 = 1L, w1 = 3L, gait = "gait",    cog = c("tr20","ser7"),   age50 = 50),
  HRS    = list(f = "hrs_long.csv",        w0 = 8L, w1 = 10L, gait = "gait_sec", cog = c("tr20","ser7"),   age50 = 50),
  ELSA   = list(f = "elsa_long.csv",       w0 = 2L, w1 = 4L, gait = "gait_sec", cog = c("tr20","orient"), age50 = 50)
)
KS <- c(0.5, 0.25)
zsc <- function(x) { mu <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE); if (is.na(s) || s <= 0) rep(NA_real_, length(x)) else (x - mu)/s }

common <- fread("data/common_adl_iadl.csv", colClasses = list(character = "id_key"))
common[, wave := as.integer(wave)]
# [v2 新增] 家户聚类标识 (CHARLS hhid / HRS hhid / ELSA hh2hhid, 缺失退化为单人簇)
clu <- fread("data/cluster.csv", colClasses = list(character = c("id_key", "cluster")))

build <- function(name, cfg, k, dm) {
  L <- fread(file.path("data", cfg$f), colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, id_key := gsub("[^0-9]", "", id)]
  # 去重: 每个 id_key+wave 只保留一行 (CHARLS W6 多文件夹来源)
  L[, ndup := .N, by = .(id_key, wave)]
  if (any(L$ndup > 1)) L <- L[, .SD[1], by = .(id_key, wave)]
  L[, ndup := NULL]
  # ---- 暴露 (与原管线一致) ----
  L[, vis    := 6 - as.numeric(sight)]
  L[, hear_s := 6 - as.numeric(hear)]
  L[, gait_v := if (name == "CHARLS") as.numeric(get(cfg$gait)) else -as.numeric(get(cfg$gait))]
  L[, cesd_n := -as.numeric(cesd10)]
  czcols <- paste0("cz_", cfg$cog)
  L[, (czcols) := lapply(cfg$cog, function(cc) zsc(get(cc))), by = wave]
  L[, cog := rowMeans(.SD, na.rm = TRUE), .SDcols = czcols]
  L[, cog_n := rowSums(!is.na(.SD)), .SDcols = czcols]
  L[cog_n == 0, cog := NA_real_]
  L[, z_vis := zsc(vis), by = wave]
  L[, z_hear := zsc(hear_s), by = wave]
  L[, z_cesd := zsc(cesd_n), by = wave]
  L[, z_grip := zsc(as.numeric(grip)), by = wave]
  L[, z_gait := zsc(gait_v), by = wave]
  L[, z_cog  := cog]
  L[, z_bmi  := zsc(as.numeric(mbmi)), by = wave]
  L[, S := fifelse((!is.na(z_vis)) + (!is.na(z_hear)) + (!is.na(z_cesd)) >= 3,
                   (z_vis + z_hear + z_cesd)/3, NA_real_)]
  L[, ok_n := (!is.na(z_grip)) + (!is.na(z_gait)) + (!is.na(z_cog)) + (!is.na(z_bmi))]
  L[, O := fifelse(ok_n >= 3, rowMeans(.SD, na.rm = TRUE), NA_real_),
    .SDcols = c("z_grip","z_gait","z_cog","z_bmi")]

  # ---- 共同条目结局 (带年份) ----
  cm <- common[cohort == name, .(id_key, wave, adl5, iadl4)]
  ymap <- unique(L[!is.na(year), .(id_key, wave, year)])
  cm <- merge(cm, ymap, by = c("id_key","wave"), all.x = TRUE)
  wymap <- L[!is.na(year), .(yr = as.integer(round(median(year, na.rm = TRUE)))), by = wave]
  cm <- merge(cm, wymap, by = "wave", all.x = TRUE)
  cm[, year := fifelse(is.na(year), yr, year)][, yr := NULL]

  # ---- 宽表: T0/T1 暴露 + 共同条目风险集 ----
  cmw <- cm[wave %in% c(cfg$w0, cfg$w1)]
  a0 <- cmw[wave == cfg$w0, .(id_key, adl5_0 = adl5, iadl4_0 = iadl4)]
  a1 <- cmw[wave == cfg$w1, .(id_key, adl5_1 = adl5, iadl4_1 = iadl4)]
  g0 <- L[wave == cfg$w0, .(id_key, S0 = S, O0 = O, age0 = age,
        z_grip0 = z_grip, z_gait0 = z_gait, z_cog0 = z_cog, z_bmi0 = z_bmi, ok0 = ok_n)]
  g1 <- L[wave == cfg$w1, .(id_key, S1 = S, O1 = O, age1 = age, female, educ, yrT1 = year,
        z_grip1 = z_grip, z_gait1 = z_gait, z_cog1 = z_cog, z_bmi1 = z_bmi, ok1 = ok_n)]
  D <- Reduce(function(x, y) merge(x, y, by = "id_key"), list(g0, g1, a0, a1))
  n_t0 <- uniqueN(L[wave == cfg$w0]$id_key); n_age <- uniqueN(L[wave == cfg$w0 & age >= cfg$age50]$id_key)
  both_id <- merge(g0, g1, by = "id_key")
  n_both <- sum(!is.na(both_id$age0) & both_id$age0 >= cfg$age50)
  D <- D[!is.na(S0) & !is.na(O0) & !is.na(S1) & !is.na(O1) & age0 >= cfg$age50]
  n_ic <- nrow(D)
  D <- D[adl5_0 == 0 & adl5_1 == 0]
  n_risk <- nrow(D)

  # ---- 轨迹组 ----
  dS <- D$S1 - D$S0; dO <- D$O1 - D$O0
  thrS <- -k * sd(dS, na.rm = TRUE); thrO <- -k * sd(dO, na.rm = TRUE)
  decS <- dS <= thrS; decO <- dO <= thrO
  D[, grp := fcase(decS & decO, "concordant_decline",
                   decS & !decO, "subj_only",
                   !decS & decO, "obj_only",
                   default = "stable")]
  D[, `:=`(dS = dS, dO = dO)]

  # ---- 随访结局: 真实区间中点 ----
  # [v2 修复] 末次阴性仅限首阳之前的阴性波 (v1 误取全部阴性含首阳后, 影响 39-50% 事件)
  # [v2 新增] lastobs 对事件者同样取全程最后有效观察 (供 Fine-Gray 死亡时点修正)
  dytab <- dm[[name]]
  fol <- cm[wave > cfg$w1 & id_key %in% D$id_key]
  mk_ev <- function(fol, ycol, D, yrT1v) {
    f <- fol[!is.na(get(ycol)), .(id_key, year, v = get(ycol))]
    setorder(f, id_key, year)
    seen_max <- f[, .(lastobs = max(year)), by = id_key]        # 最后有效观察 (NA 不计)
    ev1 <- f[v >= 1][, .SD[1], by = id_key][, .(id_key, year, v)] # 首个阳性波
    negpre <- merge(ev1[, .(id_key, fy = year)], f[v == 0, .(id_key, ny = year)],
                    by = "id_key", all.x = TRUE)
    negpre <- negpre[!is.na(ny) & ny < fy]                      # 仅首阳之前的阴性
    lastneg <- negpre[, .(lastneg = max(ny)), by = id_key]
    ev1 <- merge(ev1, lastneg, by = "id_key", all.x = TRUE)
    ev1[, etime := (fifelse(is.na(lastneg), yrT1v[id_key], lastneg) + year)/2 - yrT1v[id_key]]
    ev1 <- merge(ev1, seen_max, by = "id_key", all.x = TRUE)
    nev <- D[!id_key %in% ev1$id_key]
    nev[, dyi := if (!is.null(dytab)) dytab$dy[match(id_key, dytab$id_key)] else NA_real_]
    nev <- merge(nev, seen_max, by = "id_key", all.x = TRUE)
    nev[, died_i := !is.na(dyi) & dyi > yrT1v[id_key]]
    nev[, ctime := fifelse(died_i,
             fifelse(is.na(lastobs), dyi - 0.5, pmin(lastobs, dyi - 0.5)),
             lastobs) - yrT1v[id_key]]
    nev[, zero_fu := !died_i & is.na(lastobs)]                  # 零随访标记
    E <- rbindlist(list(
      data.table(id_key = ev1$id_key, time = ev1$etime, event = 1L, died = FALSE, zero_fu = FALSE,
                 firstpos = ev1$year, lastneg = ev1$lastneg, lastobs = ev1$lastobs),
      data.table(id_key = nev$id_key, time = nev$ctime, event = 0L, died = nev$died_i, zero_fu = nev$zero_fu,
                 firstpos = NA_real_, lastneg = NA_real_, lastobs = nev$lastobs)
    ))
    E
  }
  yrT1v <- setNames(D$yrT1, D$id_key)
  Eadl <- mk_ev(fol, "adl5", D, yrT1v)
  setnames(Eadl, c("time","event","died","zero_fu","firstpos","lastneg","lastobs"),
           paste0("adl_", c("time","event","died","zero","firstpos","lastneg","lastobs")))
  D <- merge(D, Eadl, by = "id_key")
  if (name != "CHARLS") {
    Eiadl <- mk_ev(fol, "iadl4", D, yrT1v)
    setnames(Eiadl, c("time","event","died","zero_fu","firstpos","lastneg","lastobs"),
             paste0("iadl_", c("time","event","died","zero","firstpos","lastneg","lastobs")))
    D <- merge(D, Eiadl, by = "id_key")
  } else {
    D[, `:=`(iadl_time = NA_real_, iadl_event = NA_integer_, iadl_died = NA, iadl_zero = NA,
             iadl_firstpos = NA_real_, iadl_lastneg = NA_real_, iadl_lastobs = NA_real_)]
  }
  # [v3 修复] IADL 结局特异风险集: 仅 T0/T1 均无 IADL 困难者进入 IADL 分析
  # (此前复用 ADL 风险集, T1 已患 IADL 困难者被误计为新发事件: HRS 249/ELSA 97 人,
  #  其中 229 人被计为事件, 占 IADL 总事件 13.5%。外部审阅指出后修复)
  # 实现: 不合格者 iadl_time/iadl_event 置 NA, 下游所有 IADL 分析按 NA 自动排除
  if (name != "CHARLS") {
    iadl_elig <- !is.na(D$iadl4_0) & !is.na(D$iadl4_1) & D$iadl4_0 == 0 & D$iadl4_1 == 0
    n_iadl_elig <- sum(iadl_elig)
    D[!iadl_elig, `:=`(iadl_time = NA_real_, iadl_event = NA_integer_)]
  } else {
    n_iadl_elig <- NA_integer_
  }
  D <- D[(adl_time > 0 & !adl_zero)]                            # ADL 面板: 正随访且非零观察
  # [v2 新增] 死亡年份 + 家户聚类标识 (供 Fine-Gray 死亡时点修正与聚类稳健 SE)
  D[, death_year := if (!is.null(dytab)) dytab$dy[match(id_key, dytab$id_key)] else NA_real_]
  D <- merge(D, clu[cohort == name, .(id_key, cluster)], by = "id_key", all.x = TRUE)
  D[is.na(cluster), cluster := id_key]
  D[, `:=`(k = k, cohort = name)]
  list(D = D, cascade = data.table(cohort = name, t0 = n_t0, age50 = n_age, both = n_both,
        ic_complete = n_ic, adl5_free = n_risk, zero_fu_drop = n_risk - nrow(D), final = nrow(D),
        iadl_risk = if (name != "CHARLS") sum(!is.na(D$iadl_time)) else NA_integer_))
}

panels <- list(); casc <- list()
for (k in KS) for (nm in names(CFG)) {
  b <- build(nm, CFG[[nm]], k, death_map)
  panels[[paste(nm, k)]] <- b$D
  casc[[length(casc)+1]] <- b$cascade
  cat(sprintf("[%s k=%.2f] n=%d ADL事件=%d (%.1f%%) 死亡截尾=%d 组分布: %s\n", nm, k, nrow(b$D),
      sum(b$D$adl_event), 100*mean(b$D$adl_event), sum(b$D$adl_died, na.rm = TRUE),
      paste(names(table(b$D$grp)), table(b$D$grp), collapse=" / ")))
}
saveRDS(panels, "out/rebuild/panels_common.rds")
for (k in KS) for (nm in names(CFG))
  fwrite(panels[[paste(nm, k)]], sprintf("out/rebuild/panel_common_%s_k%s.csv", nm, k))
CF <- rbindlist(casc); CF <- CF[order(cohort)]
fwrite(CF, "out/rebuild/strobe_flow_common.csv")
print(CF)
cat("saved panels_common.rds\n")
