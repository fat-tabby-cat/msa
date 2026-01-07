library(foreign)
file.choose()
family = read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/Homework2/Chou_Ch15a2.sav", to.data.frame=TRUE)
#on my desktop sdc
family = read.spss("/home/fattabby/Dropbox/multivariateanalysis/Homework2/Chou_Ch15a2.sav", to.data.frame=TRUE)
#on my notebook or desktop sda
family2<- (family[2:3])
#remove data id to make workspace clear
attach(family2)
##attach() #須有此指令告訴R要匯入該資料集
rm(family)
#optional, just make workspace clear
plot(number, AMount)
#to see how data actual scattered
#製作資料分佈圖表
library(psych)
#before using describe function
describe(family2)
#to get descriptive statistics
quantile(number)
#如果需要知道四分位數的話
shapiro.test(number)
shapiro.test(AMount)
#詳細的原理不是很清楚，但照網路的教學是說要先確認資料是否為常態分配
cor(family2)
cor.test(family2$AMount,family2$number, alternative="two.sided", conf.level = 0.95)
#雙變數相關係數，alternative=greater意思是是否正相關；信賴區間95％；若無指定預設為Pearson相關係數
#results: cor=相關係數, p-value = 5.045e-05（雙尾）
#95 percent confidence interval:0.7628646 0.9861992
#Question: why confidence interval is not symmetric???

cov(number, AMount)
#共變異數
9*cov(number, AMount)
#叉積平方和實務上等於covariance乘以自由度，因此不是那麼必要直接算出來
