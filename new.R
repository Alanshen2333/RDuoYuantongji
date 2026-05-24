library("tidyverse")
library("car")
library("lattice")


algae <- read.table('res/Analysis.txt',
                    header = F,
                    dec='.',
                    col.names = c('season','size','speed','mxPH','nmO2','Cl',
                                  'NO3','NH4','oPO4','PO4','Chla',
                                  'a1','a2','a3','a4','a5','a6','a7'
                                  ),
                    na.strings=c('XXXXXXX'),
                    fileEncoding = "UTF-8"
)


res_cor <- cor(algae[, 4:18], use = "complete.obs")
symnum(res_cor)
is_na_mxPH <- is.na(algae$mxPH)
model <- lm(mxPH ~ Cl + NO3 + oPO4, data = algae)

# 填充缺失值
algae[is_na_mxPH, "mxPH"] <- predict(model, algae[is_na_mxPH, ])

algae <- algae %>%
  mutate(nmO2_f = cut(nmO2,breaks=3,labels=c("low","med","high")))
table(algae$mnO2_level)

library(ggplot2)

library(lattice)

histogram(~ mxPH | size * nmO2_f,
          data = algae,
          main = "mxPH Distribution by Size and mnO2 Levels",
          xlab = "mxPH",
          layout = c(3, 3), # 设置布局为 3列x3行 (根据你的水平数量调整)
          col = "lightblue")
