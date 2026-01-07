library(foreign)
file.choose()
family = read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/Homework2/Chou_Ch15a2.sav", to.data.frame=TRUE)
attach(family)
##attach() #須有此指令告訴R要匯入該資料集
plot(number, AMount)
#to see how data actual scattered
library(psych)
#before using describe function
describe(family[2:3])
#to get descriptive statistics
quantile(number)
#si fen wei shu
shapiro.test(number)
shapiro.test(AMount)
cor(family[2:3])
cor.test(family2$AMount,family2$number, alternative="greater", conf.level = 0.95)
cov(number, AMount)
9*cov(number, AMount)

#Assignment 3
plot(grade)
install.packages("ppcor")
cor.test(grade2$midterm, grade2$final)
cor(grade2)
pcor(grade2, method="pearson")
?pcor.test
pcor.test(grade2$midterm, grade2$final, grade2$anxiety)
#偏相關

plotcorr(cor(grade2))
plotcorr(cor(grade2),col=1)
#detail see wu 536
lm(grade2$final~grade2$midterm+grade2$anxiety)
summary(lm(grade2$final~grade2$midterm+grade2$anxiety))

###Assignment 4
lm(formula = AMount ~ number, data = family)
summary(lm(AMount~number, data=family))
aov(AMount~number, data=family)
summary(aov(AMount~number, data=family))
cor.test(family2$AMount,family2$number, alternative="greater", conf.level = 0.95)
#detail usage please see wu 355
#this process below is for Beta distributions
cor1=summary(lm(AMount~number, data=family))
cor1$coefficients
cor1$coefficients[2.2]
cor1$coefficients[2.2]*sd(number)/sd(AMount)