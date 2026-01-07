library(foreign)
file.choose()
score = read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/homework4/ex16-1.sav", to.data.frame=TRUE)
#on my desktop sdc （因為不同電腦有不同設定，但這問題僅限我內部使用無須操心）
score = read.spss("/home/fattabby/Dropbox/multivariateanalysis/homework4/ex16-1.sav", to.data.frame=TRUE)
#on my notebook or desktop sda（因為不同電腦有不同設定，但這問題僅限我內部使用無須操心）
#經驗：邱老師SPSS原檔的編碼不明，造成在以UTF-8為主的Ubuntu容易發生亂碼與運算錯誤。解決的方法是在政大雲上用新版SPSS再存一次。

attach(score)
score$gendermo<-as.numeric(factor(score$gender, levels = c("男","女"), labels = c(1,2)))

#score2<- (score[2:7])
#remove data id to make workspace clear

##attach() #須有此指令告訴R要匯入該資料集
remove(score)
remove(score3)
#optional, just make workspace clear

##descriptive stat.
plot(gender, grade)
#以上大致算基本程序，因為之前範例都做過就可以不花太多時間重製；把時間和精力聚焦在新內容
#小技巧：為避免性別的名目變項造成運算不便，宜先在這一階段把他代入numeric
#score3$genderm<-as.numeric(factor(score3$gender, levels = c("男","女"), labels = c(1,2)))
#score3<-score3[,-6]
###########################################

lm(score$grade~score$gendernum+absent+homework+midexam+finexam)
#score3$genderm<-as.numeric(factor(score2$gender, levels = c("男","女"), labels = c(1,2)))
score2<-score[,-1]
score2<-score2[,-7]
cor(score2)
cor.test(absent, grade, alternative="less", conf.level = 0.95)
#目前還找不到很有效的方法，能弄出類似SPSS的那種報表；不過用cor.test應該還是能應付大多數個別情況
summary(lm(grade~gendernum+absent+homework+midexam+finexam))

####Base on AIC
library(MASS)
step <- stepAIC(lm(grade~gendernum+absent+homework+midexam+finexam), direction="forward")
#「向前分析法」，基本上結果與強迫輸入法相同
step <- stepAIC(lm(grade~gendernum+absent+homework+midexam+finexam), direction="backward")


#******************
#參見陳景祥 P453/ 外部來源：https://msu.edu/~rubin/code/stepwise_demo.nb.html
#將外部來源（Dr. Rubin）寫的R語言存成R檔案後，以source的方式載入 (for example:)
source("/home/fattabby/Dropbox/multivariateanalysis/homework4/2.R")
source("/home/fattabby-aux/Dropbox/multivariateanalysis/homework4/2.R")
#then execute
stepwise(score$grade~score$gendernum+absent+homework+midexam+finexam,grade~1 , 0.05, 0.10)

##as a result
#_________________________________________________________________________
#Estimate Std. Error t value     Pr(>|t|)
#(Intercept)     83.4   2.077392 40.1465 1.837164e-11

#S = 6.569289, R-sq = 0.000000, R-sq(adj) = 0.000000, C-p = 78.610030
#=====
#  +++ Adding finexam 

#Estimate Std. Error    t value    Pr(>|t|)
#(Intercept) -17.584967 24.5264557 -0.7169796 0.493784923
#finexam       1.199346  0.2909116  4.1227173 0.003331705

#S = 3.941826, R-sq = 0.679959, R-sq(adj) = 0.639954, C-p = 21.718760
#=====
#  +++ Adding absent 

#Estimate Std. Error    t value    Pr(>|t|)
#(Intercept) 10.6394399 16.5309908  0.6436057 0.540335827
#finexam      0.8987748  0.1923202  4.6733249 0.002278589
#absent      -2.2432905  0.5812503 -3.8594223 0.006216142

#S = 2.382696, R-sq = 0.897681, R-sq(adj) = 0.868447, C-p = 4.861844
#=====
  
#  Call:
#  lm(formula = f, data = data)

#Coefficients:
#  (Intercept)      finexam       absent  
#10.6394       0.8988      -2.2433
#________________________________________________________________________________________


library(car)
#vif(lm(grade~finexam)) is meaningless
vif(lm(grade~finexam))
#this will lead to error, because of only one independent variable.
vif(lm(grade~finexam+absent))
ols_coll_diag(lm(grade~finexam+absent))

#durbinWatsonTest
library(car)
durbinWatsonTest(lm(grade~finexam+absent))
summary(aov(lm(grade~finexam+absent)))
#??Alternative hypothesis: rho != 0??
##anova(reg, total):RSS, df,Sum of Sq,F,Pr
#參考OO給的方法, get課本一樣相像的ANOVA表
model0<-lm(formula = grade ~1)
model<-lm(formula = grade ~ finexam)
model2<-lm(formula = grade ~finexam+absent)
anova(model0, model)
#F=16.997
anova(model0, model2)
#F=30.707

#partial correlation
library(car)
vif(lm(grade~finexam))
vif(lm(grade~finexam+absent))
#偏相關
#!!目前偏相關我還要想一些辦法，不過大致的作法應該和過去習題所做的類似。只是該怎麼把資料重新加工成R可以接受的矩陣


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
crPlots(lm(grade~gendernum+absent+homework+midexam+finexam))
avPlots(lm(grade~gendernum+absent+homework+midexam+finexam))

#製作散佈圖與殘差圖
#參考OO給的方法
plot(score2)
plot(lm(grade~gender+absent+homework+midexam+finexam))
#但是出現了
#1: In sqrt(crit * p * (1 - hh)/hh) : 產生了 NaNs
#2: In sqrt(crit * p * (1 - hh)/hh) : 產生了 NaNs

install.packages("RcmdrMisc")
