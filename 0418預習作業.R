#1. 主成份分析
library(foreign)
file.choose()
data = read.spss("/home/fattabby/Dropbox/multivariateanalysis/homework6/HBAT_200.sav", to.data.frame=TRUE)
data = read.csv("/home/fattabby/Dropbox/multivariateanalysis/homework6/HBAT_200_02.csv", header=T, sep=",") #some porblems
attach(HBAT_200_02)
FA <-prcomp(formula = ~ x6 + x7 + x8 + x9 + x10 + x12 + x13 + x14 + x16 + x18, data = HBAT_200_02, center = TRUE, scale = TRUE)
# 2. 選擇多少個主成份？
plot(FA, type="line", main="Scree Plot for FA") 
#why this way can do scree plot?
abline(h=1, col="blue") # Kaiser eigenvalue-greater-than-one rule

#累積解釋圖(Pareto plot)
FA$sdev
vars <- (FA$sdev)^2  # 從pca中取出標準差(pca$sdev)後再平方，計算variance(特徵值)
vars
sum(vars)
props <- vars / sum(vars) # 計算每個主成分的解釋比例 = 各個主成分的特徵值/總特徵值
props

#累加每個主成份的解釋比例(aggregated effects)
cumulative.props <- cumsum(props)  # 累加前n個元素的值
cumulative.props
#當我們取前4個主成份，可以解釋 82% 的變異
cumulative.props[4]
plot(cumulative.props)
FA$x
top3_pca.data <- FA$x[, 1:4]
#for convenience to reference, so I don't want to cover original data at once
#this thought is invalid
top3_pca.data 
#this is new dataset something valid remain(?)

#3
FA$rotation
top3.pca.eigenvector <- FA$rotation[, 1:4]
top3.pca.eigenvector

#drawing diagram
first.pca <- top3.pca.eigenvector[, 1]   #  第一主成份
second.pca <- top3.pca.eigenvector[, 2]  #  第二主成份
third.pca <- top3.pca.eigenvector[, 3]   #  第三主成份
fourth.pca <- top3.pca.eigenvector[, 4]   #  第4主成份
first.pca
first.pca[order(first.pca, decreasing=FALSE)]   #由小到大排序原變數的係數

#drawing diagram1
dotchart(first.pca[order(first.pca, decreasing=FALSE)] ,   # 排序後的係數
         main="Loading Plot for PC1",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="red")                                        # 顏色
#experimental2
#drawing diagram1
dotchart(first.pca[order(first.pca, decreasing=TRUE)] ,   # 排序後的係數
         main="Loading Plot for PC1",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="red")

#drawing diagram1
dotchart(first.pca[order(first.pca, decreasing=TRUE)] ,   # 排序後的係數
         main="Loading Plot for PC1",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="red")                                        # 顏色

first.pca
first.pca[order(first.pca, decreasing=FALSE)]   #由小到大排序原變數的係數

#drawing diagram2
dotchart(second.pca[order(second.pca, decreasing=FALSE)] ,   # 排序後的係數
         main="Loading Plot for PC2",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="blue")                                        # 顏色

#experimental
dotchart(second.pca ,   # 排序後的係數
         main="Loading Plot for PC2 experimental",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="blue")      

#experimental2
dotchart(second.pca[order(second.pca, decreasing=TRUE)] ,   # 排序後的係數
         main="Loading Plot for PC2 experimental2",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="blue")      

#############

dotchart(third.pca[order(third.pca, decreasing=FALSE)] ,   # 排序後的係數
         main="Loading Plot for PC3",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="blue")                                        # 顏色

dotchart(fourth.pca[order(fourth.pca, decreasing=FALSE)] ,   # 排序後的係數
         main="Loading Plot for PC4",                      # 主標題
         xlab="Variable Loadings",                         # x軸的標題
         col="blue")                                        # 顏色
biplot(FA, choices=1:2)  
biplot(FA, choices=2:3)  
biplot(FA, choices=3:4)  
