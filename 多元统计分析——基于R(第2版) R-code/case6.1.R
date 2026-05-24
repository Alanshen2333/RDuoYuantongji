#case6.1 案例6.1(2017年我国31个主要城市空气质量数据)
#(1)多元回归和逐步回归
setwd("C:/data") #设定工作路径
c6.1<-read.csv("case6.1.csv",header=T) #将case6.1.csv数据读入到c6.1中
c6.1
options(digits=3)  #取三位有效数字
lmc6.1<-lm(y~1+x1+x2+x3+x4, data=c6.1)
summary(lmc6.1)
###  y=461.413-0.292x1-1.461x2-0.623x3-1.622x4  R方0.92
step(lmc6.1)  #只保留x2和x3
###  y=460.902-1.412x2-0.778x3-1.497x4
summary(step(lmc6.1))#系数、方程均很显著，R方0.918

(2)主成分分析和主成分回归
R=round(cor(c6.1[,2:6]), 3);R  #求样本相关系数矩阵, 保留三位小数
###symnum(cor(c6.1[,2:6],use="complete.obs"))  #可见x2,x3,x4,y高度相关

c6.1pr<-princomp(~x1+x2+x3+x4,data=c6.1,cor=T)  #公式法做主成分回归
summary(c6.1pr,loadings=T)

pre<-predict(c6.1pr)  #计算主成分得分
c6.1$z1<-pre[,1];  c6.1$z2<-pre[,2]
lmpr<-lm(y~z1+z2,dat=c6.1)  #作y关于主成分z1和z2的回归
summary(lmpr)
###  y=261.58-31.89z1+9.49z2    R方0.916

##%% 作变换, 得到原坐标下的关系表达式
beta<-coef(lmpr); A<-loadings(c6.1pr)[,1:2]
x.bar<-c6.1pr$center; x.sd<-c6.1pr$scale
coef<-A %*% beta[2:3]/x.sd
beta0 <- beta[1]- x.bar %*% coef
c(beta0, coef)
###  y=467.330-0.358x1-1.927x2-0.635x3-1.279x4  R方0.916
##predict(lmc6.1)
## c6.1pr1<- princomp(c6.1[,2:5], cor=T)  #矩阵法做主成分回归
## summary(c6.1pr1,loadings=T)
##cbind(predict(lmc6.1),zu,c6.1[,6])
b=c(-0.358,-1.927,-0.635,-1.279)
B=rep(467.33,31);B
C=B+c6.1[,2:5]%*%t(b)
D=c6.1[,2:5];zu=E%*%b+467.33;as.matrix(D)->E