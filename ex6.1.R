data <- read.csv("res/ex6.1.csv", header = TRUE, row.names = 1, fileEncoding = "GBK")

# 为了防止绘图时行业名称显示为方块乱码，将行名替换为英文
rownames(data) <- c(
  "Coal Mining",            # 煤炭开采和选业
  "Oil & Gas",              # 石油和天然气开采业
  "Metal Mining (Ferrous)", # 黑色金属矿采选业
  "Metal Mining (Non-Fer)", # 有色金属矿采选业
  "Non-Metal Mining",       # 非金属矿采选业
  "Other Mining"            # 其他采矿业
)

print("--- 英文版数据检查 ---")
print(data)

# ==========================================
# 2. 主成分分析 (PCA)
# ==========================================
pca_result <- prcomp(data, scale = TRUE)

print("--- 主成分方差分析 (重要性) ---")
summary(pca_result)

scores <- pca_result$x
vars <- (pca_result$sdev)^2
weights <- vars / sum(vars)
comprehensive_score <- scores %*% weights

evaluation_results <- data.frame(
  Industry = rownames(data),
  PC1_Score = scores[, 1],
  PC2_Score = scores[, 2],
  Comp_Score = comprehensive_score,
  Rank = rank(-comprehensive_score)
)
evaluation_results <- evaluation_results[order(evaluation_results$Rank), ]

print("--- 综合评价结果 (Comprehensive Evaluation) ---")
print(evaluation_results, row.names = FALSE)

# ==========================================
# 4. 修复后的可视化代码 (全部转换为英文标签)
# ==========================================
# 设置画布：左右分栏
par(mfrow = c(1, 2))

# 1) 碎石图
screeplot(pca_result, type = "lines", main = "Scree Plot")

# 2) 双标图 (调整 cex 参数防止文字重叠)
biplot(pca_result, main = "Biplot (PC1 vs PC2)", cex = c(0.7, 0.8))