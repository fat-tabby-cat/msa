data=read.csv("/home/fattabby/Dropbox/multivariateanalysis/Homework8/HBAT.csv")
install.packages("generalhoslem")
install.packages("pscl") 
library(generalhoslem)
library(pscl)
model1<- glm(x4 ~ x7 + x10 + x11 + x12 + x17, family=binomial, data=data)
summary(model1)
model1$coefficients
exp(model1$coefficients)
round(exp(model1$coefficients),3)
round(exp(confint(model1)),3)

#problem
#Warning messages:
#1: glm.fit: fitted probabilities numerically 0 or 1 occurred 
#2: glm.fit: fitted probabilities numerically 0 or 1 occurred 
#3: glm.fit: fitted probabilities numerically 0 or 1 occurred 
#4: glm.fit: fitted probabilities numerically 0 or 1 occurred 

predicted <- round(predict(model1, newata=HW0523, type="response"))
print(predicted)
table1 <- table(predicted,data$x4)
rate <- round(100*sum(diag(table1))/sum(table1),1)
cat("預測正確百分比=", rate, "%\n")
# hosmer - lemeshow test

logitgof(data$x4, fitted(model1))
#Warning message:
#In logitgof(data$x4, fitted(model1)) :
# At least one cell in the expected frequencies table is < 1. Chi-square approximation may be incorrect.


# pseudo R2
round(pR2(model1),3)

