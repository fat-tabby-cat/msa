library(foreign)
file.choose()
score = read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/homework3/ex16-1utf.sav", to.data.frame=TRUE)
#on my desktop sdc （因為不同電腦有不同設定，但這問題僅限我內部使用無須操心）
score = read.spss("/home/fattabby/Dropbox/multivariateanalysis/homework3/ex16-1utf.sav", to.data.frame=TRUE)
#on my notebook or desktop sda（因為不同電腦有不同設定，但這問題僅限我內部使用無須操心）
#經驗：邱老師SPSS原檔的編碼不明，造成在以UTF-8為主的Ubuntu容易發生亂碼與運算錯誤。解決的方法是在政大雲上用新版SPSS再存一次。


score2<- (score[2:7])
#remove data id to make workspace clear
attach(score3)
##attach() #須有此指令告訴R要匯入該資料集
remove(score)
remove(score3)
#optional, just make workspace clear

##descriptive stat.
plot(gender, grade)
#以上大致算基本程序，因為之前範例都做過就可以不花太多時間重製；把時間和精力聚焦在新內容
#小技巧：為避免性別的名目變項造成運算不便，宜先在這一階段把他代入numeric
score3$genderm<-as.numeric(factor(score3$gender, levels = c("男","女"), labels = c(1,2)))
score3<-score3[,-6]
###########################################

lm(score3$grade~score3$genderm+absent+homework+midexam+finexam)
#score3$genderm<-as.numeric(factor(score2$gender, levels = c("男","女"), labels = c(1,2)))
#score3<-score3[,-1]
cor(score3)
cor.test(absent, grade, alternative="less", conf.level = 0.95)
#目前還找不到很有效的方法，能弄出類似SPSS的那種報表；不過用cor.test應該還是能應付大多數個別情況
summary(lm(grade~genderm+absent+homework+midexam+finexam))

####目前似乎用不到，要到接下來做階段迴歸
library(MASS)
step <- stepAIC(lm(grade~gender+absent+homework+midexam+finexam), direction="both")
####目前似乎用不到，要到接下來做階段迴歸

#durbinWatsonTest @p16-62
library(car)
durbinWatsonTest(lm(grade~genderm+absent+homework+midexam+finexam))
summary(aov(lm(grade~genderm+absent+homework+midexam+finexam)))

#目前我找不太到和課本一樣相像的ANOVA表，但是F值可以手動計算，P-value則應該在summary(lm)函數可找到

model0<-lm(formula = grade ~1)
model<-lm(formula = grade ~gender+absent+homework+midexam+finexam)
anova(model0, model)
##anova(reg, total):RSS, df,Sum of Sq,F,Pr
#參考OO給的方法

vif(lm(grade~genderm+absent+homework+midexam+finexam))
# get vif value
library(olsrr)
ols_coll_diag(lm(grade~genderm+absent+homework+midexam+finexam))
##get Collinearity diagnostics

ols_vif_tol(lm(grade~genderm+absent+homework+midexam+finexam))
#also can get vif value
ols_eigen_cindex(lm(grade~genderm+absent+homework+midexam+finexam))

#another way to Collinearity diagnostics
#install.packages("perturb")
library(perturb)
colldiag(lm(grade~genderm+absent+homework+midexam+finexam))
genderm <-as.numeric(gender)


#製作散佈圖與殘差圖
#參考OO給的方法
plot(score3)
plot(lm(grade~gender+absent+homework+midexam+finexam))
#但是出現了
#1: In sqrt(crit * p * (1 - hh)/hh) : 產生了 NaNs
#2: In sqrt(crit * p * (1 - hh)/hh) : 產生了 NaNs

