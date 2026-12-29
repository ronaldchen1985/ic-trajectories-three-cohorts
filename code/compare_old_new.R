# compare_old_new.R v2 — IADL 风险集修复前后关键结果对照
suppressMessages(library(data.table))
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
OLD <- "out/rebuild_v2_backup_20261229"; NEW <- "out/rebuild"

fmt <- function(hr, lo, hi) ifelse(is.na(hr), "—", sprintf("%.3f (%.3f–%.3f)", hr, lo, hi))

# 读取并按键合并; 自动识别 HR 列名 (pooled_HR / hr / sHR / HR)
cmp <- function(fn, keys, p_col = NULL, keep_rows = NULL) {
  a <- fread(file.path(OLD, fn)); b <- fread(file.path(NEW, fn))
  filt <- function(d) {
    if ("outcome" %in% names(d)) d[, outcome := tolower(outcome)]
    if ("k" %in% names(d)) d <- d[k == 0.5]
    if ("model" %in% names(d)) d <- d[model == 3]
    d
  }
  a <- filt(a); b <- filt(b)
  a <- a[!duplicated(a, by = keys)]; b <- b[!duplicated(b, by = keys)]
  hr <- intersect(c("pooled_HR","hr","sHR","HR"), names(a))[1]
  a <- a[, c(keys, hr, "lo", "hi", p_col), with = FALSE]
  b <- b[, c(keys, hr, "lo", "hi", p_col), with = FALSE]
  m <- merge(a, b, by = keys, suffixes = c("_old", "_new"), all = TRUE)
  m$old <- fmt(m[[paste0(hr, "_old")]], m$lo_old, m$hi_old)
  m$new <- fmt(m[[paste0(hr, "_new")]], m$lo_new, m$hi_new)
  if (!is.null(p_col)) {
    m$p_old <- signif(m[[paste0(p_col, "_old")]], 3)
    m$p_new <- signif(m[[paste0(p_col, "_new")]], 3)
  }
  if (!is.null(keep_rows)) m <- m[eval(parse(text = keep_rows))]
  m
}
show_cols <- function(m, keys, with_p = FALSE)
  m[, .SD, .SDcols = c(keys, "old", "new", if (with_p) c("p_old","p_new"))]

cat("\n### 1) 主结果 meta_common_all (M3, DL 合并) ###\n")
m1 <- cmp("meta_common_all.csv", c("outcome","group"), p_col = "p_hksj")
print(show_cols(m1, c("outcome","group"), TRUE)[order(outcome, group)])

cat("\n### 2) Fine-Gray fg_common ###\n")
m2 <- cmp("fg_common.csv", c("cohort","outcome","group"), p_col = "p", keep_rows = "grepl('iadl', outcome)")
print(show_cols(m2, c("cohort","group"), TRUE))

cat("\n### 3) 多重插补 mi_common_meta (IADL) ###\n")
m3 <- cmp("mi_common_meta.csv", c("outcome","group"), p_col = "p", keep_rows = "grepl('iadl', outcome)")
print(show_cols(m3, c("group"), TRUE))

cat("\n### 4) IPW ipw_meta (IADL) ###\n")
m4 <- cmp("ipw_meta.csv", c("outcome","group"), p_col = "p", keep_rows = "grepl('iadl', outcome)")
print(show_cols(m4, c("group"), TRUE))

cat("\n### 5) ELSA 2012前随访 elsa2012_meta ###\n")
m5 <- cmp("elsa2012_meta.csv", c("outcome","group"), p_col = "p")
print(show_cols(m5, c("outcome","group"), TRUE))

cat("\n### 6) 认知域匹配 cog_matched_meta ###\n")
m6 <- cmp("cog_matched_meta.csv", c("outcome","group"), p_col = "p")
print(show_cols(m6, c("outcome","group"), TRUE))

cat("\n### 7) vs 仅客观对照 contrast_vs_objonly_meta (IADL) ###\n")
m7 <- cmp("contrast_vs_objonly_meta.csv", c("outcome","group"), p_col = "p", keep_rows = "grepl('iadl', outcome)")
print(show_cols(m7, c("group"), TRUE))

cat("\n### 8) E-value evalue_common ###\n")
a <- fread(file.path(OLD,"evalue_common.csv")); b <- fread(file.path(NEW,"evalue_common.csv"))
a[, outcome := tolower(outcome)]; b[, outcome := tolower(outcome)]
e <- merge(a[,.(outcome,group,eval_old = eval_raw, evalsqrt_old = eval_sqrt)],
           b[,.(outcome,group,eval_new = eval_raw, evalsqrt_new = eval_sqrt)],
           by = c("outcome","group"))
print(e[grepl("iadl", outcome)])

cat("\n### 9) T0协变量模型 meta_t0cov (IADL) ###\n")
m9 <- cmp("meta_t0cov.csv", c("outcome","group"), p_col = "p", keep_rows = "grepl('iadl', outcome)")
print(show_cols(m9, c("group"), TRUE))

cat("\n### 10) 敏感性 sens_variants_meta (IADL, concordant) ###\n")
m10 <- cmp("sens_variants_meta.csv", c("variant","outcome","group"), p_col = "p",
           keep_rows = "grepl('iadl', outcome) & group=='concordant_decline'")
print(show_cols(m10, c("variant"), TRUE))

cat("\n### 11) 交互 interaction_mult_meta ###\n")
a <- fread(file.path(OLD,"interaction_mult_meta.csv")); b <- fread(file.path(NEW,"interaction_mult_meta.csv"))
for (d in list(a,b)) if ("outcome" %in% names(d)) d[, outcome := tolower(outcome)]
k <- intersect(names(a), names(b)); k <- setdiff(k, c("pooled_HR","hr","pooled_beta","lo","hi","p"))
hrc <- intersect(c("pooled_HR","hr","pooled_beta"), names(a))[1]
i11 <- merge(a[, c(k, hrc, "lo","hi","p"), with=FALSE], b[, c(k, hrc, "lo","hi","p"), with=FALSE],
             by = k, suffixes = c("_old","_new"), all = TRUE)
i11$old <- fmt(i11[[paste0(hrc,"_old")]], i11$lo_old, i11$hi_old)
i11$new <- fmt(i11[[paste0(hrc,"_new")]], i11$lo_new, i11$hi_new)
i11$p_old <- signif(i11$p_old, 3); i11$p_new <- signif(i11$p_new, 3)
print(i11[, .SD, .SDcols = c(k, "old","new","p_old","p_new")])

cat("\n### 12) STROBE 流程 strobe_flow_common ###\n")
so <- fread(file.path(OLD,"strobe_flow_common.csv")); sn <- fread(file.path(NEW,"strobe_flow_common.csv"))
print(so); print(sn)

cat("\n### 13) 累积发病率 cif_common (IADL 差异检查) ###\n")
co <- fread(file.path(OLD,"cif_common.csv")); cn <- fread(file.path(NEW,"cif_common.csv"))
cat("旧版行数:", nrow(co), " 新版行数:", nrow(cn), "\n")
print(head(co,3)); print(head(cn,3))
