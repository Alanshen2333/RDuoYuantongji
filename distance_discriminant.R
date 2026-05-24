# 距离判别法（马氏距离）
library(MASS)

# 读取数据
data <- read.csv("res/ex5.4.csv")
# 去除最后一列的空值
data <- data[, -ncol(data)]
# 将类别转换为因子
data$G <- as.factor(data$G)

# ============ 马氏距离判别法 ============
# 计算各组均值
group1 <- subset(data, G == 1)[, -1]  # 类别1数据
group2 <- subset(data, G == 2)[, -1]  # 类别2数据

mean1 <- colMeans(group1)
mean2 <- colMeans(group2)

# 计算合并协方差矩阵
n1 <- nrow(group1)
n2 <- nrow(group2)
S1 <- cov(group1)
S2 <- cov(group2)
Sp <- ((n1 - 1) * S1 + (n2 - 1) * S2) / (n1 + n2 - 2)

data_features <- as.matrix(data[, -1])

dist1 <- mahalanobis(data_features, mean1, Sp)
dist2 <- mahalanobis(data_features, mean2, Sp)

predictions <- ifelse(dist1 < dist2, "1", "2")
predictions <- as.factor(predictions)

# 转换为因子以便比较
predictions <- as.factor(predictions)

# 输出结果
cat("=== 距离判别分类结果 ===\n")
result_df <- data.frame(
  样本序号 = 1:nrow(data),
  真实类别 = data$G,
  预测类别 = predictions,
  到类1距离 = round(dist1, 4),
  到类2距离 = round(dist2, 4),
  判断结果 = ifelse(predictions == data$G, "正确", "错误")
)
print(result_df)
cat("\n")

# ============ 混淆矩阵 ============
cat("=== 混淆矩阵 ===\n")
conf_matrix <- table(真实类别 = data$G, 预测类别 = predictions)
print(conf_matrix)
cat("\n")

misclassified <- result_df[result_df$判断结果 == "错误", ]

print(misclassified)