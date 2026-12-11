# =====================================================================
# S8 v2: multlcmm 多波联合轨迹模型 (F2) — 手工初值多起点版
# 发现: link="linear" 时 ng=1 无显式截距参数, ng=2 结构为
#   [intercept class1, intercept class2, tt class1, tt class2, stderr1, stderr2, Linear x4]
#   B=m1 自动初值在全样本发散("Infinite parameters"), 故手工构造 B 并多起点抖动。
# 规格: random=~1 (随机截距), mixture=~tt (类特异斜率), link="linear"
# 限定: 分类利用 T1 之后波次, 属"水平+趋势"表型, 仅作方法学三角验证。
# 输出: out/multlcmm_R.csv
# =====================================================================
suppressMessages({library(data.table); library(lcmm); library(survival)})
setDTthreads(4)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
if (!dir.exists("out")) dir.create("out")

SRC <- list(CHARLS = "data/charls_long_ext.csv", HRS = "data/hrs_long.csv", ELSA = "data/elsa_long.csv")
W0  <- c(CHARLS = 1L, HRS = 8L, ELSA = 2L)

zsc <- function(x) { mu <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s <= 0) rep(NA_real_, length(x)) else (x - mu)/s }

# 手工 B: ng=2 需 10 参数
make_B2 <- function(b1, icpt2, ssep) {
  c(0, icpt2, unname(b1["tt"]), unname(b1["tt"]) - ssep, unname(b1[2:7]))
}
# ng=3 需 13 参数 (intercept x3, tt x3, 其余同)
make_B3 <- function(b1, i2, i3, s2, s3) {
  c(0, i2, i3, unname(b1["tt"]), unname(b1["tt"]) - s2, unname(b1["tt"]) - s3, unname(b1[2:7]))
}

fit_multistart <- function(G, ng, b1, tag) {
  cands <- list()
  set.seed(20261204)
  if (ng == 2) {
    grid <- expand.grid(icpt2 = c(-0.2, -0.5, -1.0), ssep = c(0.005, 0.01, 0.02))
    for (r in seq_len(nrow(grid))) {
      for (jit in 1:3) {
        Bv <- make_B2(b1, grid$icpt2[r], grid$ssep[r])
        if (jit > 1) Bv <- Bv + c(0, rnorm(1, 0, 0.2 * jit), rnorm(2, 0, 0.005 * jit), rep(0, 6))
        f <- try(multlcmm(S + O ~ tt, random = ~ 1, subject = "idc", mixture = ~ tt,
                          data = G, ng = 2, link = "linear", B = unname(Bv), maxiter = 300),
                 silent = TRUE)
        if (inherits(f, "try-error")) next
        if (f$conv %in% c(1, 2)) { cands[[length(cands) + 1]] <- f; break }
      }
    }
  } else {
    grid <- expand.grid(i2 = c(-0.3, -0.8), i3 = c(-0.15, -0.5), s2 = c(0.005, 0.015), s3 = c(0.01, 0.03))
    for (r in seq_len(nrow(grid))) {
      for (jit in 1:3) {
        Bv <- make_B3(b1, grid$i2[r], grid$i3[r], grid$s2[r], grid$s3[r])
        if (jit > 1) Bv <- Bv + c(0, rnorm(2, 0, 0.2 * jit), rnorm(3, 0, 0.005 * jit), rep(0, 6))
        f <- try(multlcmm(S + O ~ tt, random = ~ 1, subject = "idc", mixture = ~ tt,
                          data = G, ng = 3, link = "linear", B = unname(Bv), maxiter = 300),
                 silent = TRUE)
        if (inherits(f, "try-error")) next
        if (f$conv %in% c(1, 2)) { cands[[length(cands) + 1]] <- f; break }
      }
    }
  }
  if (!length(cands)) { cat(sprintf("[%s ng=%d] 全部起点未收敛\n", tag, ng)); return(NULL) }
  best <- cands[[which.min(sapply(cands, function(f) f$BIC))]]
  cat(sprintf("[%s ng=%d] 收敛起点 %d 个, 最优 BIC=%.0f conv=%d\n",
              tag, ng, length(cands), best$BIC, best$conv))
  best
}

out_all <- list()

for (cohn in c("CHARLS", "HRS", "ELSA")) {
  L <- fread(SRC[[cohn]], colClasses = list(character = "id"))
  L[, wave := as.integer(wave)]
  L[, vis := 6 - as.numeric(sight)]; L[, hear_s := 6 - as.numeric(hear)]
  L[, cesd_n := -as.numeric(cesd10)]
  L[, gait_v := if (cohn == "CHARLS") as.numeric(gait) else -as.numeric(gait_sec)]
  L[, z_vis := zsc(vis), by = wave]; L[, z_hear := zsc(hear_s), by = wave]
  L[, z_cesd := zsc(cesd_n), by = wave]; L[, z_grip := zsc(as.numeric(grip)), by = wave]
  L[, z_gait := zsc(gait_v), by = wave]; L[, z_bmi := zsc(as.numeric(mbmi)), by = wave]
  cogcols <- if (cohn == "ELSA") c("tr20", "orient") else c("tr20", "ser7")
  L[, cz1 := zsc(get(cogcols[1])), by = wave]; L[, cz2 := zsc(get(cogcols[2])), by = wave]
  L[, cog := rowMeans(.SD, na.rm = TRUE), .SDcols = c("cz1", "cz2")]
  L[, cn := rowSums(!is.na(.SD)), .SDcols = c("cz1", "cz2")]; L[cn == 0, cog := NA_real_]
  L[, S := fifelse((!is.na(z_vis)) + (!is.na(z_hear)) + (!is.na(z_cesd)) >= 3,
                   (z_vis + z_hear + z_cesd)/3, NA_real_)]
  L[, ok_n := (!is.na(z_grip)) + (!is.na(z_gait)) + (!is.na(cog)) + (!is.na(z_bmi))]
  L[, O := fifelse(ok_n >= 3, rowMeans(.SD, na.rm = TRUE), NA_real_),
    .SDcols = c("z_grip","z_gait","cog","z_bmi")]
  w0 <- W0[[cohn]]
  y0 <- L[wave == w0, .(id, yr0 = year)]
  G <- merge(L[wave >= w0 & (!is.na(S) | !is.na(O))], y0, by = "id")
  G[, tt := as.numeric(year - yr0)]
  G <- G[!is.na(tt)]
  G[, idc := as.numeric(factor(id))]
  setorder(G, idc, tt)
  cat(sprintf("[%s] 联合建模样本: n=%d, 波数=%d, 平均观测=%.1f\n",
      cohn, length(unique(G$id)), length(unique(G$wave)), nrow(G)/length(unique(G$id))))

  m1 <- multlcmm(S + O ~ tt, random = ~ 1, subject = "idc", data = G,
                 ng = 1, link = "linear", maxiter = 300)
  cat(sprintf("[%s ng=1] BIC=%.0f conv=%d\n", cohn, m1$BIC, m1$conv))
  out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "ng1",
    detail = sprintf("BIC=%.0f conv=%d", m1$BIC, m1$conv))

  best <- fit_multistart(G, 2, m1$best, cohn); ng_best <- 2
  if (is.null(best)) {
    out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "ng2", detail = "no convergence")
    next
  }
  out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "ng2",
    detail = sprintf("BIC=%.0f conv=%d", best$BIC, best$conv))

  m3 <- fit_multistart(G, 3, m1$best, cohn)
  if (!is.null(m3)) {
    out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "ng3",
      detail = sprintf("BIC=%.0f conv=%d", m3$BIC, m3$conv))
    if (m3$BIC < best$BIC) { best <- m3; ng_best <- 3 }
  } else {
    out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "ng3", detail = "no convergence")
  }

  # --- 后验分类 ---
  pp <- best$pprob
  cls_col <- which(sapply(pp, function(v) { v <- v[!is.na(v)]
    length(v) && all(v %in% 1:ng_best) && !all(v == 1) && any(duplicated(v)) }))[1]
  if (is.na(cls_col)) cls_col <- 1L
  uids <- G[, .(id = unique(id))]
  stopifnot(nrow(pp) == nrow(uids))
  A <- data.table(id = uids$id, cls = as.integer(pp[[cls_col]]))

  GC <- merge(G, A, by = "id")
  sl <- GC[, .(sS = coef(lm(S ~ tt))[2], sO = coef(lm(O ~ tt))[2]), by = cls]
  sl[, S_decl := sS < -0.01]; sl[, O_decl := sO < -0.01]
  sl[, jc := fifelse(S_decl & O_decl, "concordant_decline",
              fifelse(S_decl, "subj_only",
                fifelse(O_decl, "obj_only", "stable")))]
  cat(sprintf("[%s] 类判定:\n", cohn)); print(sl)
  A <- merge(A, sl[, .(cls, jc)], by = "cls")
  cat(sprintf("[%s] 组分布: %s\n", cohn,
      paste(names(table(A$jc)), round(100*prop.table(table(A$jc)), 1), collapse = " / ")))
  out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "class_slopes",
    detail = paste(sprintf("cls%d: sS=%.3f sO=%.3f %s", sl$cls, sl$sS, sl$sO, sl$jc), collapse = " | "))

  # --- Cox (ADL 事件) ---
  D <- fread(sprintf("data/panel_R_%s_k0.5.csv", cohn), colClasses = list(character = "id"))
  D <- D[time > 0]
  M <- merge(D, A[, .(id, jc)], by = "id", all.x = TRUE)
  M[, grp_g := relevel(factor(ifelse(is.na(jc), "stable", jc),
      levels = c("stable", "concordant_decline", "subj_only", "obj_only")), ref = "stable")]
  M$educ[is.na(M$educ)] <- median(M$educ, na.rm = TRUE)
  mo <- coxph(Surv(time, event) ~ grp_g + age1 + female + educ, data = M)
  so <- summary(mo)
  out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = "group_n",
    detail = paste(names(table(M$grp_g)), table(M$grp_g), collapse = " / "))
  for (g in c("concordant_decline", "subj_only", "obj_only")) {
    nm <- paste0("grp_g", g)
    if (!nm %in% rownames(so$coefficients)) next
    bb <- so$coefficients[nm, "coef"]; se <- so$coefficients[nm, "se(coef)"]
    cat(sprintf("[%s] HR(%s) = %.2f (%.2f-%.2f) p=%.3g\n", cohn, g,
        exp(bb), exp(bb-1.96*se), exp(bb+1.96*se), so$coefficients[nm, "Pr(>|z|)"]))
    out_all[[length(out_all)+1]] <- data.table(cohort = cohn, item = paste("HR:", g),
      detail = sprintf("%.3f (%.3f-%.3f) p=%.3g", exp(bb), exp(bb-1.96*se), exp(bb+1.96*se),
                       so$coefficients[nm, "Pr(>|z|)"]))
  }
}

OUT <- rbindlist(out_all, fill = TRUE)
fwrite(OUT, "out/multlcmm_R.csv")
cat("\n===== multlcmm v2 汇总 =====\n")
print(OUT, nrows = 60)
cat("saved out/multlcmm_R.csv\n")
