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
#____________________________________________________________________________

#目前R我還找不到很好的函數，可以自動執行階層迴歸（hierarchical regression），一種可行的作法就是土法煉鋼的手動帶進去，就如毓倫學長做的一樣

install.packages("reghelper")
library(reghelper)

summary(lm(grade ~ gendernum, data = score))
beta(lm(grade ~ gendernum, data = score))
summary(lm(grade ~ gendernum + homework + absent, data = score))
beta(lm(grade ~ gendernum + homework + absent, data = score))
summary(lm(grade ~ gendernum + homework + absent + midexam + finexam, data = score))
beta(lm(grade ~ gendernum + homework + absent + midexam + finexam, data = score))
#標準化係數則可能只能利用手動計算求得，即B*Sd(x)/Sd(y)
##用OO學長給的beta公式似乎也可以算出beta值，只是效果似乎不是很可靠。特別在算最後一個全部強制輸入的回歸的時候
#性別給的結果是迥異於SPSS的。可是我用 sd(gendernum)/sd(grade)進行演算，得到的結果都是0.07860787，完全不同於SPSS的-0.13或gendernum.z -1.277e-02。不曉得是我的問題還是電腦演算錯誤

#vif

library(olsrr)
##get Collinearity diagnostics
ols_coll_diag(lm(grade ~ gendernum, data = score2))
ols_coll_diag(lm(grade ~ gendernum + homework + absent, data = score2))
ols_coll_diag(lm(grade ~ gendernum + homework + absent + midexam + finexam, data = score2))
# get vif value
ols_vif_tol(lm(grade ~ gendernum, data = score2))
ols_vif_tol(lm(grade ~ gendernum + homework + absent, data = score2))
ols_vif_tol(lm(grade ~ gendernum + homework + absent + midexam + finexam, data = score2))
#共線性診斷
ols_eigen_cindex(lm(grade ~ gendernum, data = score2))
ols_eigen_cindex(lm(grade ~ gendernum + homework + absent, data = score2))
ols_eigen_cindex(lm(grade ~ gendernum + homework + absent + midexam + finexam, data = score2))

#參考OO給的方法, get課本一樣相像的ANOVA表
model0<-lm(formula = grade ~1)
model<-lm(formula = grade ~ gendernum)
model2<-lm(formula = grade ~ gendernum+absent+homework)
model3<-lm(formula = grade ~gendernum+absent+homework+midexam+finexam)
anova(model0, model)
#F=16.997
anova(model0, model2)
#F=30.707
anova(model0, model3)

##困難：16-68R平方變更量可以用手動計算得出；但是還沒找到很好的方法，做出和課本一樣的F改變和顯著性F改變量。原因似乎是R在算分子分母自由度變更量的方式，和SPSS是不一樣的。
