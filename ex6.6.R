# ==========================================
# 1. 读取数据 (从 res/ex6.6.csv 中读取)
# ==========================================
# 沿用之前成功的 csv 读取配置
data <- read.csv("res/ex6.6.csv", header = TRUE, row.names = 1, fileEncoding = "GBK")

# 检查读入的行数，16个城市应该有16行
print("--- 原始数据维度检查 ---")
print(dim(data))

# 自动将行名（城市中文名）转换为拼音，防止双标图（Biplot）方块乱码
# 如果系统中没有安装 pinyin 包，这段代码会通过向量直接进行硬编码映射
city_names_en <- c(
  "Beijing", "Tianjin", "Shijiazhuang", "Shanghai", "Nanjing",
  "Hangzhou", "Fuzhou", "Wuhan", "Guangzhou", "Chongqing",
  "Chengdu", "Xi'an", "Shenyang", "Dalian", "Changchun", "Harbin"
)

# 防止csv文件中的城市顺序与教材不一致，建议先打印检查
print("--- 原始行名顺序 ---")
print(rownames(data))

# 将行名替换为英文/拼音
rownames(data) <- city_names_en[1:nrow(data)]

# 主成分分析 (PCA)
pca_result <- prcomp(data, scale = TRUE)

print("--- 主成分方差分析 (重要性) ---")
summary(pca_result)

print("--- 主成分载荷矩阵 (特征向量) ---")
print(pca_result$rotation)

# 综合得分计算与排序
scores <- pca_result$x
vars <- (pca_result$sdev)^2
weights <- vars / sum(vars)

# 矩阵乘法计算综合评价得分
comprehensive_score <- scores %*% weights

# 整合结果表
evaluation_results <- data.frame(
  City = rownames(data),
  PC1_Score = scores[, 1],
  PC2_Score = scores[, 2],
  Comp_Score = comprehensive_score,
  Rank = rank(-comprehensive_score) # 降序排名
)

# 按排名升序排序
evaluation_results <- evaluation_results[order(evaluation_results$Rank), ]

print("--- 16个城市废水排放综合评价结果 ---")
print(evaluation_results, row.names = FALSE)

# ==========================================
# 4. 纯英文无乱码可视化
# ==========================================
par(mfrow = c(1, 2))

# 1) 碎石图
screeplot(pca_result, type = "lines", main = "Scree Plot (ex6.6)")

# 2) 双标图 (cex 控制字体大小，确保16个城市在图里能看清)
biplot(pca_result, main = "Biplot (PC1 vs PC2)")