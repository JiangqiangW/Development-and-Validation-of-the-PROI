# install.packages("ltm")
# install.packages("mirt")
library("ltm")
library("mirt")
library("readxl")
library(ggplot2)
setwd("C:\\R\\")
TA <-read_excel("data_graded response model.xlsx")

#使用“GRM()”函数估计GRM的项目参数，并要求使用Hessian矩阵进行标准误计算，“Hessian=T”。
#   默认情况下，不计算任何标准误。
mod.grm<-grm(TA,IRT.param = T,Hessian = T)

#查看每个界限的难度和项目的区分度;Extrmt代表界限；Dscemn代表区分度/判别参数
mod.grm

# 提取grm模型的系数矩阵
coef_matrix <- coef(mod.grm)
# 将矩阵转换为数据框
coef_df <- as.data.frame(coef_matrix)
# 导出CSV文件，不包含行名
write.csv(coef_df, file = "123.csv", row.names = TRUE)