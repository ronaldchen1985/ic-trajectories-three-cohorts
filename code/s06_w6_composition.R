# NOT USED IN MANUSCRIPT (未被论文引用; 读 data/charls_long_ext.csv 旧数据) — do not use. 保留仅供历史追溯。
# S6: CHARLS 分析集 W6 (2021-2023) 访视年构成（R2-m12）
library(data.table)
setwd("D:/CHARLS/主观客观IC联合轨迹研究/主客观IC联合轨迹研究/强化分析")
if (!dir.exists("out")) dir.create("out")

L <- fread("data/charls_long_ext.csv")
P <- fread("data/panel_R_CHARLS_k0.5.csv")
L[, id := as.character(id)]
P[, id := as.character(id)]

A <- P[, .(id)]
W6 <- L[wave == 6 & id %in% A$id]
comp <- W6[, .N, by = year][, pct := round(100 * N / sum(N), 1)][order(year)]
total <- data.table(year = "total_with_W6", N = nrow(W6), pct = round(100 * nrow(W6) / nrow(A), 1))
R <- rbind(comp, total)
setnames(R, c("visit_year", "n", "pct"))
fwrite(R, "out/charls_w6_composition.csv")
cat("分析集 n =", nrow(A), "\n")
print(R)
