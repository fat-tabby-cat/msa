data2=read.csv("/home/fattabby/Dropbox/multivariateanalysis/Homework7/HW7.csv")
qnaire=data2[6:40]
#1

#First question
##Check data
dim(data)        
str(data)                
names(data)      
summary(data)          
head(data)
is.na(data)              
table(is.na(data)) 

##Univariate descriptive summaries and charts
###Descriptive Summaries
library(boot)
library(pastecs)
#基本統計敘述
stat.desc(data[,6:41], basic=TRUE, desc=TRUE, norm=FALSE, p=0.95)

###Descriptive Charts
library(ggplot2)

###Agency_A
pie1 <- ggplot(data,
               aes(x = factor(1), fill = factor(Agency))) +
  geom_bar(width = 1)

pie1 <- pie1 + coord_polar(theta = "y")+ 
  theme_void()
pie1

###Time
pie2 <- ggplot(data,
               aes(x = factor(1), fill = factor(Time))) +
  geom_bar(width = 1)

pie2 <- pie2 + coord_polar(theta = "y")+ 
  theme_void()
pie2

library(moments)
###education
qplot(Q1,
      data=data,
      geom="histogram")

boxplot(data$Q1,main="Q1",ylab="number")
skewness(Q1, na.rm= TRUE)
kurtosis(Q1, na.rm= TRUE)
c(skewness(Q1), kurtosis(Q1))
#most simplified and violent
skewness(qnaire, na.rm=TRUE)
kurtosis(qnaire, na.rm=TRUE)
a=kurtosis(qnaire, na.rm= TRUE)
a
a-0.5<3
a+0.5<3
b=skewness(qnaire, na.rm= TRUE)
#most simplified and violent


#correlation matrix
a <-cor(qnaire, use="complete.obs")
install.packages("sjPlot")
library(sjPlot)
sjt.corr(qnaire, triangle="lower", show.p = TRUE, na.deletion = c("listwise"), p.numeric = TRUE, corr.method = c("pearson"))

##Bivariate descriptive summaries and charts.
library(sjPlot)
sjt.corr(qnaire)
plot(qnaire) 
#CHECK IF LINEAR OR NOT

#EFA
library(psych)
library(GPArotation)
KMO(qnaire)
cortest.bartlett(qnaire)

PC <- principal(qnaire, nfactors=8 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC, cut=0.4, sort=T) 
PC <- principal(qnaire, nfactors=7 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC, cut=0.4, sort=F)#recommended
PC <- principal(qnaire, nfactors=6 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC, cut=0.4, sort=T) 
plot(PC$loadings[,1], PC$loadings[,2],pch=16, cex=1, col=4)　# 可以看兩個因素的負荷圖


#other similar way
sjp.pca(qnaire4, rotation=c("varimax"), plot.eigen = TRUE, digits=3, nmbr.fctr = 7, title = "Opendata") 
#factors =6, all question included

#extract factors
factors2<-PC4$scores
#name each factors, generating new item
factors_named=factors2
colnames(factors_named)<-c("intention", "attitude", "ability", "law","help", "cost","worry")
factors_named2=factors_named
factors_named2$intention<-data2$intention




#這樣勾題目的時候比較方便
print(PC4, cut=0.4, sort=F)#recommended


which( colnames(qnaire4)=="Q21")
qnaire5=qnaire3[,-20]
#after removed Q21

evalue <- round(PC$values,2)
plot(evalue, pch=15, cex=1)
lines(evalue, col="blue", lwd=2)
abline(h=1, col="red")

#基本上碎石圖怎麼畫，和你到時候要萃取幾個元素其實沒有直接關係
#or
sjt.pca(qnaire, rotation=c("varimax"), show.msa = TRUE, show.var = TRUE, alternate.rows = TRUE) #if you are lazy, auto eigenvalue=1
sjt.pca(qnaire, rotation=c("varimax"), show.msa = TRUE, show.var = TRUE, alternate.rows = TRUE, nmbr.fctr = 8) #as LuoWei Lee done
sjp.pca(qnaire, rotation=c("varimax"), plot.eigen = TRUE, digits=3) #most violent and fabulous
sjp.pca(qnaire, rotation=c("varimax"), plot.eigen = TRUE, digits=3, nmbr.fctr = 8)  #as LuoWei Lee done
sjt.fa(qnaire, rotation=c("varimax"),  alternate.rows = TRUE, show.comm=TRUE, nmbr.fctr = 6)
#there are some questions to ask
sjp.pca(qnaire, rotation=c("varimax"), plot.eigen = TRUE, digits=3, nmbr.fctr = 7, title = "Q2d") 

sjp.pca(qnaire, rotation=c("varimax"), plot.eigen = TRUE, digits=3, nmbr.fctr = 6, title = "Q2d") 
#factors =6, all question included

#Following items have no clear factor loading:
 # Q20
#
#Following items have no clear factor loading:
#  Q13 ->11,12 after deletion

#eventually reserve qn5

#start
PC <- principal(qnaire, nfactors=7 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC, cut=0.4, sort=F)#recommended

PC <- principal(qnaire, nfactors=7 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC, cut=0.4, sort=T)#recommended
#sometimes unsorted is convenient to compare

which( colnames(qnaire)=="Q20")
qnaire2=qnaire[, -20]
#after removed Q20

PC2 <- principal(qnaire2, nfactors=7 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC2, cut=0.4, sort=T)#recommended

which( colnames(qnaire2)=="Q22")
qnaire3=qnaire2[,-21]
#after removed Q22

PC3 <- principal(qnaire3, nfactors=7 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC3, cut=0.4, sort=T)#recommended

which( colnames(qnaire3)=="Q21")
qnaire4=qnaire3[,-20]
#after removed Q21

PC4 <- principal(qnaire4, nfactors=7 , rotate="varimax" ,scores=TRUE, method="regression")
print(PC4, cut=0.4, sort=T)#recommended
#if you don't make everything so tough, then you may do like this


#3
#data was conbined and summanted on spss
data2=read.csv("/home/fattabby-aux/Dropbox/multivariateanalysis/Homework7/HW7meanc4.csv")
attach(data2)
intention1=lm(intention~Agency_A+Time_A+attitude_summ+ability_summ+law_summ+help_summ)
hregression301=lm(intention~Agency_A+Time_A) #control variable
hregression302=lm(intention~Agency_A+Time_A+attitude_summ)
hregression303=lm(intention~Agency_A+Time_A++attitude_summ+ability_summ)
hregression304=lm(intention~Agency_A+Time_A++attitude_summ+ability_summ+law_summ)
hregression305=lm(intention~Agency_A+Time_A++attitude_summ+ability_summ+law_summ+help_summ)

Q301=summary(hregression301)
Q302=summary(hregression302)
Q303=summary(hregression303)
Q304=summary(hregression304)
Q305=summary(hregression305)

#summary(hregression301)$coefficients
Q301$adj.r.squared
Q301$coefficients

Q302$adj.r.squared
Q302$coefficients

Q303$adj.r.squared
Q303$coefficients

Q304$adj.r.squared
Q304$coefficients

Q305$adj.r.squared
Q305$coefficients
library(car)
durbinWatsonTest(intention1)

summary(intention1)
plot(intention1)
plot(intention1$residuals)
shapiro.test(intention1$residuals) #

#r-square is not available as an independent object in its function
library(olsrr)
##get Collinearity diagnostics
ols_coll_diag(hregression305)

# get vif value
ols_vif_tol(hregression305)

#共線性診斷
ols_eigen_cindex(hregression305)

#4
factors=read.csv("/home/fattabby-aux/Dropbox/multivariateanalysis/Homework7/factor_named3.csv")
attach(factors)
intention_factor=lm(factors$intention~Agency_A+Time_A+factors$attitude+factors$ability+factors$law+factors$help)
summary(intention_factor)
plot(intention_factor)
plot(intention_factor$residuals) #but not sure if it is actually as Yulun designates

hregression401_factor=lm(factors$intention~Agency_A+Time_A)
#control variables
hregression402_factor=lm(factors$intention~Agency_A+Time_A+factors$attitude)
hregression403_factor=lm(factors$intention~Agency_A+Time_A+factors$attitude+factors$ability)
hregression404_factor=lm(factors$intention~Agency_A+Time_A+factors$attitude+factors$ability+factors$law)
hregression405_factor=lm(factors$intention~Agency_A+Time_A+factors$attitude+factors$ability+factors$law+factors$help)

summary(hregression401_factor)
summary(hregression402_factor)
summary(hregression403_factor)
summary(hregression404_factor)
summary(hregression405_factor)


Q401=summary(hregression401_factor)
Q402=summary(hregression402_factor)
Q403=summary(hregression403_factor)
Q404=summary(hregression404_factor)
Q405=summary(hregression405_factor)

#summary(hregression301)$coefficients
Q401$adj.r.squared
Q401$coefficients

Q402$adj.r.squared
Q402$coefficients

Q403$adj.r.squared
Q403$coefficients

Q404$adj.r.squared
Q404$coefficients

Q405$adj.r.squared
Q405$coefficients

library(car)
durbinWatsonTest(hregression405_factor)

plot(hregression405_factor)
plot(hregression405_factor$residuals)
#r-square is not available as an independent object in its function

##get Collinearity diagnostics
ols_coll_diag(hregression405_factor)
# get vif value
ols_vif_tol(hregression405_factor)
#共線性診斷
ols_eigen_cindex(hregression405_factor)


#5
control_var501=lm(attitude_summ~Agency_A+Time_A)
summary(control_var501)
attitude_reg=lm(attitude_summ~Agency_A+Time_A+cost_summ+law_summ+ability_summ+worry_summ+help_summ)
summary(attitude_reg)
plot(attitude_reg)
plot(attitude_reg$residuals)
library(car)
durbinWatsonTest(attitude_reg)
##get Collinearity diagnostics
ols_coll_diag(attitude_reg)
# get vif value
ols_vif_tol(attitude_reg)
#共線性診斷
ols_eigen_cindex(attitude_reg)

control_var502=lm(intention~Agency_A+Time_A)
summary(control_var502)
intention_reg=lm(intention~Agency_A+Time_A+attitude_summ)
summary(intention_reg)
plot(intention_reg)
plot(intention_reg$residuals)
library(car)
durbinWatsonTest(intention_reg)

##get Collinearity diagnostics
ols_coll_diag(intention_reg)
# get vif value
ols_vif_tol(intention_reg)
#共線性診斷
ols_eigen_cindex(intention_reg)

