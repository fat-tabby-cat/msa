library(psych)
library(foreign)
file.choose()
work = read.spss("/home/fattabby/Dropbox/multivariateanalysis/homework5/陳柏安106256007複習作業2/陳柏安106256007複習作業2.sav", to.data.frame=TRUE)
attach(work)
#1
##Descriptive Stat
table(gender)
plot(gender)
gender #check omissions or outliers
educ #check omissions or outliers
##or (somehow violence)
x<-describe(work[c("educ","salary", "salbegin", "jobtime", "genderdum")])
quantile(salary)
plot(educ, salary)
boxplot(salbegin, salary)

#if I am lazy I would...
plot(gender, educ)
plot(gender, salary)
salbegin
jobtime

#2
lm(salary~salbegin) #not necessary
summary(lm(salary~salbegin))
anova(lm(salary~salbegin))
confint(lm(salary~salbegin)) #信賴區間
plot(lm(salary~salbegin))
1.909*sd(salbegin)/sd(salary)

#3
work3 <- work[c("salary","salbegin", "educ")]
cov(work3)
cor(work3)
cor.test(salbegin, educ, alternative="greater")
work3lm=lm(salary~salbegin+educ)
summary(work3lm)
anova(work3lm)
#partial correlation
pcor(work3)
pcor.test(work$salbegin, work$salary, work$educ)

#Semi-partial (part) correlation
spcor(work3, method=("pearson"))
spcor.test(salary, salbegin, educ)

#共線性診斷
vif(work3lm)
#most simple vif
ols_coll_diag(work3lm)
#get Eigenvalue and CI
ols_vif_tol(work3lm)
#get tolerance value

#stepwise regression
#retrieve source code from https://msu.edu/~rubin/code/stepwise_demo.nb.html and save as R file
source("/home/fattabby-aux/Dropbox/multivariateanalysis/homework4/2.R")
stepwise(salary~educ+salbegin, salary~1 , 0.05, 0.10)

#stepwise reg
##1基於AIC的模型選擇方法
library(MASS)
lm_full <- lm(salary~salbegin+educ)
lm_initial <- lm(salary ~ 1)  #用於向前法的空模型
lm_AIC <- step(lm_full)

##向前
lm_AIC_FW <- step(lm_initial, direction="forward", trace=1, scope= ~ salary~salbegin+educ)
summary(lm_AIC_FW)
formula(lm_AIC_FW)

##向後
lm_AIC_BW <- step(lm_full, direction="backward", trace = 1)
summary(lm_AIC_BW)
formula(lm_AIC_BW)

##逐步
lm_AIC_B <- step(lm_full, direction="both", trace = 1, scope= ~ salary~salbegin+educ)
summary(lm_AIC_B)
formula(lm_AIC_B)

#
library(MASS)
res.lm <- lm(salary ~salbegin+educ)
stepAIC(lm(salary ~salbegin+educ), direction = "forward", trace = FALSE)



#3c
meanpred<- predict(lm(salary~salbegin), work, interval="confidence") 
indpredict<- predict(lm(salary~salbegin), work, interval="prediction") 


plot(salbegin, meanpred[,"lwr"], col="red")
points(x=salbegin,y=meanpred[,"upr"],pch=16,col="blue")
points(x=salbegin,y=meanpred[,"fit"],pch=16,col="gray")

plot(salbegin, indpredict[,"lwr"], col="red")
points(x=salbegin,y=indpredict[,"upr"],pch=16,col="blue")
points(x=salbegin,y=indpredict[,"fit"],pch=16,col="gray")

work4 <- work[c("genderdum","educ", "salary", "salbegin", "jobtime")]
#4
h1 <- lm(salary~salbegin)
h2 <- lm(salary~salbegin+jobtime)
h3 <- lm(salary~salbegin+jobtime+educ)
h4 <- lm(salary~salbegin+jobtime+educ+genderdum)

sh1 <- summary(lm(salary~salbegin))
sh2 <- summary(lm(salary~salbegin+jobtime))
sh3 <- summary(lm(salary~salbegin+jobtime+educ))
sh4 <- summary(lm(salary~salbegin+jobtime+educ+genderdum))

sh1
sh2
sh3
sh4

sh1$adj.r.squared
sh2$adj.r.squared
sh3$adj.r.squared
sh4$adj.r.squared

sh1$sigma
sh2$sigma
sh3$sigma
sh4$sigma

sh1$fstatistic
sh2$fstatistic
sh3$fstatistic
sh4$fstatistic
  
sh1$coefficients
sh2$coefficients
sh3$coefficients
sh4$coefficients


confint(h4)

vif(h1)
vif(h2)
vif(h3)
vif(h4)
#most simple vif
ols_coll_diag(work3lm)
#get Eigenvalue and CI
ols_vif_tol(work3lm)
#get tolerance value

ols_coll_diag(h1)
ols_coll_diag(h2)
ols_coll_diag(h3)
ols_coll_diag(h4)
#####################################################
#please see as left blank below
install.packages("devtools")
devtools::install_github("strengejacke/strengejacke")

#z["salary","salary"]