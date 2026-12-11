# SUPERSEDED by r15_report_tables.R (CIF 实际由 r15 写 out/rebuild/cif_common.csv) — do not use. 保留仅供历史追溯。
# S4: 年龄标准化 Aalen-Johansen CIF（R2-m6）
# 面板: data/panel_R_*_k0.5.csv; 事件码: event==1→1(ADL), died→2(death), else 0（与 03_finegray.R 一致）
# 标准化: 三层年龄带 (50-64 / 65-74 / 75+)，标准人口 = 三队列分析集合并的年龄构成
# 输出: out/cif_age_standardized.csv
library(data.table)
library(cmprsk)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
if (!dir.exists("out")) dir.create("out")

cohorts <- c("CHARLS", "HRS", "ELSA")
horizons <- c(CHARLS = 5, HRS = 10, ELSA = 8)
grps <- c("stable", "concordant_decline", "subj_only", "obj_only")

P <- rbindlist(lapply(cohorts, function(nm) {
  d <- fread(sprintf("data/panel_R_%s_k0.5.csv", nm))
  d[, cohort := nm]
  d
}))
P[, ageband := cut(age1, c(49, 64, 74, Inf), labels = c("50-64", "65-74", "75+"))]
P[, fstatus := fifelse(event == 1, 1L, fifelse(died == TRUE | died == "TRUE", 2L, 0L))]

# 标准人口权重: 合并分析集年龄带构成
std_w <- P[, .N, by = ageband][, w := N / sum(N)][, .(ageband, w)]

cif_at <- function(d, horizon) {
  if (nrow(d) < 20) return(list(est = NA_real_, var = NA_real_))
  ci <- tryCatch(cuminc(d$time, d$fstatus), error = function(e) NULL)
  if (is.null(ci) || length(ci) < 1) return(list(est = NA_real_, var = NA_real_))
  g <- ci[[1]]  # 第一个元素 = cause 1 (ADL)
  tt <- g$time; ee <- g$est; vv <- g$var
  if (max(tt) < horizon) { # 外推到期末: 用最后一条
    idx <- length(tt)
  } else idx <- max(which(tt <= horizon))
  list(est = ee[idx], var = vv[idx])
}

res <- rbindlist(lapply(cohorts, function(nm) {
  rbindlist(lapply(grps, function(g) {
    d <- P[cohort == nm & grp == g]
    if (nrow(d) < 30) return(NULL)
    hz <- horizons[[nm]]
    # 分层
    st <- rbindlist(lapply(c("50-64", "65-74", "75+"), function(ab) {
      dab <- d[ageband == ab]
      r <- cif_at(dab, hz)
      data.table(ageband = ab, n = nrow(dab), cif = r$est, var = r$var)
    }))
    st <- merge(st, std_w, by = "ageband", all.x = TRUE)
    crude <- cif_at(d, hz)
    ok <- !is.na(st$cif)
    std_est <- sum(st$w[ok] * st$cif[ok]) / sum(st$w[ok])
    std_var <- sum(st$w[ok]^2 * ifelse(is.na(st$var[ok]), 0, st$var[ok])) / (sum(st$w[ok])^2)
    data.table(cohort = nm, group = g, horizon = hz, n = nrow(d),
               crude_CIF = crude$est, std_CIF = std_est,
               std_se = sqrt(std_var), strata_ok = sum(ok))
  }))
}))
fwrite(res, "out/cif_age_standardized.csv")
fwrite(std_w, "out/cif_std_weights.csv")
print(res)
