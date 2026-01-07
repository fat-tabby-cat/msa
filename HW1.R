library(foreign)
file.choose()
dataset = read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/未命名標題10hw.sav", to.data.frame=TRUE)
attach(dataset)
##attach() #須有此指令告訴R要匯入該資料集

#Assignment 2-1. nominal
table(Agency_A)
#this is univariate-frequency
addmargins(table(Agency_A, Time_A))
#as a result of crosstab
#Agency_A           1年以內 1年~2年以內 2年~3年以內 3年以上 Sum
#中央機關              12          15          35      64 126
#地方機關(六都)         8          37          45      68 158
#地方機關(非六都)      32          45          35      40 152
#Sum                   52          97         115     172 436
prop.table(table(Agency_A))
addmargins(prop.table(table(Agency_A), margin = NULL))
round(addmargins(prop.table(table(Agency_A), margin = NULL)),4)
barplot(table(Agency_A))

#Assignment2-2 ordinal
table(Time_A)
addmargins(table(Time_A))
# See Wu 2015, ch6
prop.table(table(Time_A), margin = NULL)
ta=table(Time_A)
round((addmargins(prop.table(ta))), 4)
barplot(ta, main = "受訪者來自機關分配",xlab= "從業年資", ylab="人數" )

#Assignment 2.3 interval-ratio
#Real Number（實數）
addmargins(table(Q1))
addmargins(table(Q35))
#Percentage（百分比）
round(addmargins(prop.table(table(Q1))), 4)
round(addmargins(prop.table(table(Q35))), 4)
Q1m<-as.numeric(Q1)
Q35m<-as.numeric(Q35)
boxplot(Q1m,Q35m,  main = c("Q1整體而言,執行開放資料對貴機關的影響是正面的。(L)", "Q35貴機關積極地將開放資料納入日常業務的運作。(R)"), ylab=c("非常不符合","不符合","普通","符合","非常符合") )

#Assignment 3 t test
install.packages("car")
library(car)
leveneTest(Q1m~Time_reac, dataset, center=mean)
t.test(Q1m~Time_reac, var.equal=TRUE)
t.test(Q1m~Time_rea, var.equal=TRUE, alternative="less")
#t.test(Q1m~Time_rea, var.equal=FALSE) #not used in this assignment

#Assignment 4 crosstab and chi-square
table(Agency_A, Time_A)
addmargins(table(Agency_A, Time_A))
round(addmargins(prop.table(table(Agency_A, Time_A))), 4)
chisq.test(Agency_A, Time_A)

#Assignment 5 anova
aov(intention~Agency_A)
summary(aov(intention~Agency_A))

#Assignment 6 regression
plot(PU, intention)
lm(intention~PU, data=dataset)
summary(lm(intention~PU, data=dataset))

##############################################################3
#以下是運算輔助用，請視為空白


#as a result
#                 Time_A
#Agency_A              1年以內 1年~2年以內 2年~3年以內    3年以上
#中央機關         0.02752294  0.03440367  0.08027523 0.14678899
#地方機關(六都)   0.01834862  0.08486239  0.10321101 0.15596330
#地方機關(非六都) 0.07339450  0.10321101  0.08027523 0.09174312
round(prop.table(table(Agency_A, Time_A)),4)
#as a result
#                  Time_A
#Agency_A           1年以內 1年~2年以內 2年~3年以內 3年以上
#中央機關          0.0275      0.0344      0.0803  0.1468
#地方機關(六都)    0.0183      0.0849      0.1032  0.1560
#地方機關(非六都)  0.0734      0.1032      0.0803  0.0917

agencytab=table(Agency_A)
#desginate
prop.table(agencytab)
addmargins(prop.table(agencytab))

barplot(table(Agency_A))
barplot(table(Time_A))

barplot(taa, main="受訪者來自機關分配", xlab="來自機關", ylab="人數", col="blue", border="black", density=20)
#Wu 209
