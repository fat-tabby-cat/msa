###Assignment 4
library(psych)
#before using describe function
describe(family2)
#to get descriptive statistics
quantile(number)
#如果需要知道四分位數的話
lm(formula = AMount ~ number, data = family2)

cor(family2)
cor.test(family2$AMount,family2$number, alternative="two.sided", conf.level = 0.95)
lm(AMount~number, data=family2)
summary(lm(AMount~number, data=family2))
#Multiple R-squared:  0.8849,	Adjusted R-squared:  0.8705 
#F-statistic: 61.48 on 1 and 8 DF,  p-value: 5.045e-05

aov(AMount~number, data=family2)
summary(aov(AMount~number, data=family2))
#to generate ANOVA s 15-47


cor.test(family2$AMount,family2$number, alternative="greater", conf.level = 0.95)
#detail usage please see wu 355
#this process below is for Beta distributions
cor1=summary(lm(AMount~number, data=family))
cor1$coefficients
cor1$coefficients[2.2]
cor1$coefficients[2.2]*sd(number)/sd(AMount)
#利用課本上的原理，可以手動推算出Beta係數之值