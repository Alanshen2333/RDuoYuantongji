data <- read.csv("res/ex3.2.csv")


# family = binomial 指定使用二项分布，即逻辑回归
# 建立 Logistic 模型
model <- glm(opinion ~ age + sex, data = data, family = binomial)
summary(model)

# 预测特定对象：一个 30 岁的女性 (age = 30, sex = 0)
new_data <- data.frame(age = 30, sex = 0)

prob <- predict(model, newdata = new_data, type = "response")

cat("预测概率为:", prob, "\n")

#----------ex3.5------------
library(pscl)
data3.5 <- read.csv("res/ex3.5.csv", header = T, fileEncoding = "GBK")

weather <- factor(data3.5$weather)  # 将变量weather因子化

# 建立accident关于weather和traffic的泊松对数线性模型
a1 <- lm(accident ~ weather + traffic,
         family = poisson(link = log), data = data3.5)

summary(a1)

# 建立accident关于weather和traffic的零膨胀泊松对数线性模型
a2 <- zeroinfl(accident ~ weather + traffic | weather + traffic, data = data3.5)


summary(a2)
AIC(a1)
AIC(a2)   # 获得模型a1, a2的AIC值
# 零膨胀模型a2 aic值明显低，更能预测高速公路事故发生与车流量间的关系

# ----------- ex4.5 -----------
#解决绘图问题
library(showtext)

# 2. 自动加载系统字体（通常是微软雅黑或宋体）
showtext_auto()

# 读取数据
data <- read.csv("res/ex4.5.csv", row.names = 1,fileEncoding='gbk') # 假设第一列是地区名

# 数据标准化
data_scaled <- scale(data)

dist_matrix <- dist(data_scaled, method = "euclidean")  # 欧式距离
# 使用 Ward.D2 方法进行系统聚类
fit_hclust <- hclust(dist_matrix, method = "ward.D2")

# 绘制谱系图
plot(fit_hclust, hang = -1, cex = 0.8, main = "30个地区房地产数据系统聚类图")

rect.hclust(fit_hclust, k = 4, border = "red")

groups_h <- cutree(fit_hclust, k = 4)

# 进行 K-means 聚类
fit_kmeans <- kmeans(data_scaled, centers = 4, nstart = 25)

# 查看聚类结果
print(fit_kmeans$cluster)

# 查看各类的中心点（原始数据量级）
aggregate(data, by=list(cluster=fit_kmeans$cluster), mean)