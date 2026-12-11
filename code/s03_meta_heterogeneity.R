# S3: 异质性完整统计 —— 每格 DL meta 补 I² 95%CI、tau²、Q 检验、预测区间
# 输入: data/cox_R_all.csv (Model 1/2 每队列), data/m3_s0o0_R.csv (Model 3 每队列)
# 输出: out/meta_full_stats.csv
library(data.table)
library(metafor)
if (!dir.exists("out")) dir.create("out")
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")

run_meta <- function(yi, vi) {
  r <- rma(yi, vi, method = "DL")
  cf <- tryCatch(confint(r), error = function(e) NULL)
  pi_ <- tryCatch(predict(r), error = function(e) NULL)
  data.table(
    pooled_HR = exp(as.numeric(r$beta)), lo = exp(r$ci.lb), hi = exp(r$ci.ub),
    p = r$pval, Q = r$QE, Q_p = r$QEp, I2 = r$I2, H2 = r$H2, tau2 = r$tau2,
    I2_lo = if (!is.null(cf)) cf$random["I^2(%)", "ci.lb"] else NA_real_,
    I2_hi = if (!is.null(cf)) cf$random["I^2(%)", "ci.ub"] else NA_real_,
    PI_lo = if (!is.null(pi_)) exp(pi_$pi.lb) else NA_real_,
    PI_hi = if (!is.null(pi_)) exp(pi_$pi.ub) else NA_real_
  )
}

process <- function(F, model_levels, tag) {
  D <- fread(F)
  D[, logHR := log(HR)]
  D[, se := (log(hi) - log(lo)) / (2 * 1.96)]
  grid <- setDT(expand.grid(k = unique(D$k), outcome = unique(D$outcome),
                            model = model_levels, group = unique(D$group),
                            stringsAsFactors = FALSE))
  out <- rbindlist(lapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i]
    d <- D[k == g$k & outcome == g$outcome & model == g$model & group == g$group]
    if (nrow(d) < 2) return(NULL)
    cbind(source = tag, g, run_meta(d$logHR, d$se^2), ncohort = nrow(d))
  }))
  out
}

R12 <- process("data/cox_R_all.csv", model_levels = c(1, 2), tag = "M1M2")
M3F <- "data/m3_s0o0_R.csv"
if (file.exists(M3F)) {
  D3 <- fread(M3F)
  # panel 列形如 "CHARLS 0.5 adla" -> 解析为 cohort/k/outcome
  parts <- tstrsplit(D3$panel, " ")
  D3[, cohort := parts[[1]]][, k := as.numeric(parts[[2]])][, outcome := parts[[3]]]
  D3[, model := 3]
  D3[, logHR := log(HR)]
  D3[, se := (log(hi) - log(lo)) / (2 * 1.96)]
  grid3 <- setDT(expand.grid(k = unique(D3$k), outcome = unique(D3$outcome),
                             model = 3, group = unique(D3$group), stringsAsFactors = FALSE))
  R3 <- rbindlist(lapply(seq_len(nrow(grid3)), function(i) {
    g <- grid3[i]
    d <- D3[k == g$k & outcome == g$outcome & group == g$group]
    if (nrow(d) < 2) return(NULL)
    cbind(source = "M3", g, run_meta(d$logHR, d$se^2), ncohort = nrow(d))
  }))
  ALL <- rbind(R12, R3, fill = TRUE)
} else ALL <- R12
fwrite(ALL, "out/meta_full_stats.csv")
print(ALL[k == 0.5 & outcome %in% c("adla", "iadl")])
