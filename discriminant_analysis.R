# 载入所需包
library(MASS)

# 读取数据
data <- read.csv("res/ex5.3.csv")
cat("=== 原始数据 ===\n")
print(data)
cat("\n")

data$G <- as.factor(data$G)

cat("=== Fisher判别分析结果 ===\n")
fisher_model <- lda(G ~ x1 + x2 + x3, data = data)
print(fisher_model)
cat("\n")

# Fisher判别得分
fisher_scores <- predict(fisher_model)$x
cat("=== Fisher判别得分 ===\n")
print(fisher_scores)
cat("\n")

fisher_pred <- predict(fisher_model)$class
cat("=== Fisher判别分类结果 ===\n")
cat("真实类别:", as.character(data$G), "\n")
cat("预测类别:", as.character(fisher_pred), "\n")

# Fisher判别回代正确率
fisher_acc <- sum(fisher_pred == data$G) / nrow(data)
cat("Fisher判别回代正确率:", fisher_acc, "\n")

# ============ Bayes判别法 ============
prior_equal <- rep(1/3, 3)

cat("=== Bayes判别分析结果（等先验概率） ===\n")
bayes_model <- lda(G ~ x1 + x2 + x3, data = data, prior = prior_equal)
print(bayes_model)
cat("\n")

bayes_pred <- predict(bayes_model)$class
cat("=== Bayes判别分类结果 ===\n")
cat("真实类别:", as.character(data$G), "\n")
cat("预测类别:", as.character(bayes_pred), "\n")

bayes_acc <- sum(bayes_pred == data$G) / nrow(data)
cat("Bayes判别回代正确率:", bayes_acc, "\n\n")

# ============ 后验概率 ============
cat("=== Bayes后验概率 ===\n")
posterior <- predict(bayes_model)$posterior
print(round(posterior, 4))
cat("\n")

# ============ 混淆矩阵 ============
cat("=== Fisher判别混淆矩阵 ===\n")
print(table(真实 = data$G, 预测 = fisher_pred))
cat("\n")

cat("=== Bayes判别混淆矩阵 ===\n")
print(table(真实 = data$G, 预测 = bayes_pred))
cat("\n")

# ============ 留一法交叉验证 ============
cv_fisher <- lda(G ~ x1 + x2 + x3, data = data, CV = TRUE)
cat("=== 留一法交叉验证结果（Fisher） ===\n")
print(table(真实 = data$G, 预测 = cv_fisher$class))
cat("交叉验证正确率:", sum(cv_fisher$class == data$G) / nrow(data), "\n")
