matrix_data <- read.csv("res/ex10.4.csv", header = TRUE, row.names = 1, fileEncoding = "GBK")

city_names_en <- c(
  "Beijing", "Hefei", "Changsha", "Hangzhou", "Nanchang", "Nanjing",
  "Shanghai", "Wuhan", "Guangzhou", "Chengdu", "Fuzhou", "Kunming"
)

# 强制覆盖原始数据的行名，一劳永逸
rownames(matrix_data) <- city_names_en
colnames(matrix_data) <- city_names_en

d_matrix <- as.dist(matrix_data)

# ==========================================
# 2. 多维尺度分析
# ==========================================
mds_result <- cmdscale(d_matrix, k = 2, eig = TRUE)
points <- mds_result$points

# 显式给计算出的坐标矩阵赋予英文行名
rownames(points) <- city_names_en

# ==========================================
# 3. 绘制完全无乱码的拟合构图
# ==========================================
par(mfrow = c(1, 1))

# 绘图基础框架
plot(points[, 1], points[, 2],
     xlab = "Dimension 1", ylab = "Dimension 2",
     main = "CMDS Map of 12 Chinese Cities (ex10.4)",
     type = "n",
     asp = 1)

points(points[, 1], points[, 2], pch = 21, bg = "lightblue", col = "blue", cex = 1.2)

text(points[, 1], points[, 2],
     labels = city_names_en,
     pos = 3,
     cex = 0.8,
     col = "darkred")

abline(h = 0, v = 0, lty = 3, col = "gray")

fitted_points <- data.frame(
  City = rownames(points),
  Dim1 = points[, 1],
  Dim2 = points[, 2]
)

print("--- 12个城市的拟合构造点坐标 (Fitted Configuration Points) ---")
print(fitted_points, row.names = FALSE)