data = read.csv("/home/fattabby-aux/Dropbox/multivariateanalysis/Homework9/Logit/HW403PSQ3L2.csv", header=T, sep=",")
#or on laptop
data = read.csv("/home/fattabby/Dropbox/multivariateanalysis/Homework9/Logit/HW403PSQ3L2.csv", header=T, sep=",")
#desctiptive analysis
dim(data)        
str(data)                
names(data)      
summary(data)          
head(data)
is.na(data)              
table(is.na(data)) 
#data quality is not very good

##Univariate descriptive summaries and charts
###Descriptive Summaries
library(boot)
library(pastecs)
#基本統計敘述
stat.desc(data, basic=TRUE, desc=TRUE, norm=FALSE, p=0.95)
#in a macro perspective

#check for missings
library(Amelia)
missmap(data[84:142])

or
library(sjmisc)
descr(data) #but some error occoured
descr(data[84:142]) #also univariate stat showed

or
library(sjPlot)
view_df(data[84:142], show.na=T, show.frq=T, show.prc = T)
library(moments)
skewness(data[84:142], na.rm=TRUE)
kurtosis(data[84:142], na.rm=TRUE)
a=kurtosis(data, na.rm= TRUE)
a
a-0.5<3
a+0.5<3
b=skewness(data, na.rm= TRUE)
b
#most simplified and violent
#check for linearity
plot(data$t19m, ind3)
plot(data$t26m, ind3)
plot(data$t55m, ind3)
plot(data$t56m, ind3)
plot(data$pjm, ind3)
plot(data$t19m, ind3)
plot(data$t26m, ind3)
plot(data$t48m, ind3)
plot(data$t20m, ind3)

##Bivariate descriptive summaries and charts.
library(sjPlot)
plot(data[84:142]) 
#CHECK IF LINEAR OR NOT

#1

library(ggplot2)
library(car)
library(ggplot2)
#install.packages("pequod")
library(pequod)

#SPSS usage(not recommended)
library(foreign)
file.choose()
#"/home/fattabby/Dropbox/multivariateanalysis/Homework9/HW403PSQ2.sav"
data = read.spss("/home/fattabby/Dropbox/multivariateanalysis/Homework9/HW403PSQ2.sav", to.data.frame=TRUE, use.value.labels = F)
attach(data)
model1<-lm(ind3~t55m+t56m+pjm) #SPSS

summary(model1)

#csv usage(recommended)
data = read.csv("/home/fattabby/Dropbox/multivariateanalysis/Homework9/simplified.sav", header=T, sep=",")
attach(data)
model1<-lm(ind3~t55m+t56m+pjm) #csv #control variable
summary(model1)
model2<-lm(ind3~t55m+t56m+pjm+t19m+t26m+t48m)
summary(model2)


library(olsrr)
##get Collinearity diagnostics
ols_coll_diag(model2)

library(car)
#durbinWatsonTest
car::durbinWatsonTest(model2)

#shapiro
shapiro.test(model2$residual)

library(lindia)
model4<-lm(ind3~t55m+t56m+pjm+t19m+t26m+t48m+t20m+q14iq15)
gg_reshist(model4, bins = NULL)

par(mfrow=c(2,2))
plot(model1)

#cooks distance
cooks1<-cooks.distance(model2)
plot(cooks1)


#2
model3<-lm(ind3~t55m+t56m+pjm+t19m+t26m+t48m+t20m)
summary(model3)
model4<-lm(ind3~t55m+t56m+pjm+t19m+t26m+t48m+t20m+q14iq15)
summary(model4)

library(lindia)
model4<-lm(ind3~t55m+t56m+pjm+t19m+t26m+t48m+t20m+q14iq15)
gg_reshist(model4, bins = NULL)

par(mfrow=c(2,2))
plot(model4)
#Cooks Distance
cooks2<-cooks.distance(model4)
plot(cooks2)


#residual shapiro
shapiro.test(model4$residual)
#error sample size must be between 3 and 5000?


#auxiliary
names(model4)

#visualization

sjPlot::plot_model(model4)
confint(model4)

library(olsrr)
##get Collinearity diagnostics
ols_coll_diag(model2)
ols_coll_diag(model3)
olsrr::ols_coll_diag(model4)

library(car)
#durbinWatsonTest
durbinWatsonTest(model2)
durbinWatsonTest(model3)
car::durbinWatsonTest(model4)

cresidualPlot(model4)
ncvTest(model4)

plot(model4)
plot(model4$residuals)
gg_reshist(model4, bins = NULL)

#failure
data3 = read.csv("/home/fattabby/Dropbox/multivariateanalysis/Homework9/2.csv", header=T, sep=",")
#file.choose()
#[1] "/home/fattabby/Dropbox/multivariateanalysis/Homework9/2.csv"
#> data3 = read.csv("/home/fattabby/Dropbox/multivariateanalysis/Homework9/2.csv", header=T, sep=",")
#> m2<-lmres(ind3~t55m+t56m+pjm+t26m+t48m+t20m*t19m, centered=c("t20m","t19m"), data=data3)
#Error in k - mean(k, na.rm = T) : 二元運算子中有非數值引數
#此外: Warning message:
#  In mean.default(k, na.rm = T) :
#  argument is not numeric or logical: returning NA
#> m2<-lmres(ind3~t20m*t19m, centered=c("t20m","t19m"), data=data3)
#Error in k - mean(k, na.rm = T) : 二元運算子中有非數值引數
#此外: Warning message:
#  In mean.default(k, na.rm = T) :
#  argument is not numeric or logical: returning NA

#3

#recommended 

Ind6.var <- c("t13","t16_1","t16_2","t16_3","t16_4","t16_5","t16_6","t16_7","t16_8","t16_9")
IND6 <- data[names(data) %in% c(Ind6.var)]  #original, extract those involved in c() above #%in%包含，或近似於數學的取聯集
IND6$result <- NA #make a blank new variable
IND6$result[which(IND6$t13==0)] <- "無網路使用者" #those who answered no in Q9 will be classified as "無網路使用者"
for (i in 1:nrow(IND6)){
  if(sum(IND6[i,2:9] %in% c(1,2,5,6))!=0){ #depend on which is your criteria 把那些原本被標記成NA的地方改成這個LABEL
    IND6$result[i] <- "窄頻網路"}
  if(sum(IND6[i,2:9] %in% c(3,4))!=0){ #those classified 把那些原本被標記成NA的地方改成這個LABEL
    IND6$result[i] <- "寬頻網路"}
  if(sum(IND6[i,2:9] %in% c(7,8))!=0){ #please depend on your criteria, this is only for reference
    IND6$result[i] <- "無網路使用者"}
}

all.data <- cbind(data,IND6$result) #combind things above together
#all.data$interuse <- Recode(all.data[,84],"'窄頻網路'=1;'寬頻網路'=2;'無網路使用者'=0") #recode with labels
#not necessary

all.data$interuse <- NA #for recoding back to numeruc mode in SPSS, my interpretation
all.data$interuse[which(all.data$`IND6$result` %in% '窄頻網路')] <- 1
all.data$interuse[which(all.data$`IND6$result` %in% '寬頻網路')] <- 2
all.data$interuse[which(all.data$`IND6$result` %in% '無網路使用者')] <- 0
table(all.data$interuse,all.data$`IND6$result`) #check if the data is correct

haven::write_sav(all.data,path ="fattabby.sav") #save your result as SPSS file

#run logit regression
#Prof Liu Zhenshan, 2018: 203
lmodel1 <- glm(t33m~t19m+t26m+ind3+t48m+t12m+factor(IND6.result)+ratio+factor(t63)+t55m+t56m+factor(pjmr2), family=binomial)
#notice depedent variable is t33m not t33 (or else 98 value will cause error)

summary(lmodel1)
exp(lmodel1$coefficients) #exponential mode in coefficients
exp(confint(lmodel1)) #exponential mode in coefficients 95% confidence interval

#optional but it seems no use when IVs increases
table(t19m, t33m)
table(t26m, t33m)

round(exp(lmodel1$coefficients),3)

epiDisplay::logistic.display(lmodel1)

#pseudo R square
pR2(lmodel1)

#VIF(but not for sure)
car::vif(lmodel1)

#Hosmer and Lemeshow test
hoslem.test(lmodel1$y, fitted(lmodel1), g=10)

#cooks distance but not for sure
cooks2<-cooks.distance(lmodel1)
plot(cooks2)

#failures
mpred=predict(lmodel1, newdata=data, type="response")
rate=100*sum(diag(m.tab)/sum(m.tab))

#partial failure
epiDisplay::logistic.display(lmodel1)

