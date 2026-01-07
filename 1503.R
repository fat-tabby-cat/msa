#Assignment 3
library(foreign)
file.choose()
grade = read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/Homework2/ex15-3.sav", to.data.frame=TRUE)
#on my desktop sdc
grade = read.spss("/home/fattabby/Dropbox/multivariateanalysis/Homework2/ex15-3.sav", to.data.frame=TRUE)
#on my notebook or desktop sda
attach(grade)
grade2<- grade[2:4]
rm(grade)
remove(grade)
attach(grade2)
plot(grade)
install.packages("ppcor")
#if you never install ppcor
library(ppcor)
cor.test(grade2$midterm, grade2$final)
#as 邱皓政15-43圈選處上半部左
cor.test(grade2$midterm, grade2$anxiety)
# 邱皓政15-43圈選處上半部左下
cor.test(grade2$final, grade2$anxiety)
# 邱皓政15-43圈選處上半部右下
cor(grade2)
#要求系統秀出全部的correlation狀況時使用

#please read this package in advance
?pcor.test
pcor.test(grade2$midterm, grade2$final, grade2$anxiety)
#then get 邱皓政15-43, SPSS報表的下半部，加入控制anxiety變數之後的處理

#偏相關 partial correlation
library(ellipse)
plotcorr(cor(grade2))
#detail see wu 536, see how data scattered
plotcorr(cor(grade2),col=1) 
#change color

lm(grade2$final~grade2$midterm+grade2$anxiety)
#get then get 邱皓政15-44, SPSS報表的B之估計值
summary(lm(grade2$final~grade2$midterm+grade2$anxiety))
#get then get 邱皓政15-44, SPSS報表詳表

pcor(grade2)
#$estimate
#midterm     final    anxiety
#midterm  1.0000000 0.7112650 -0.6980564
#final    0.7112650 1.0000000  0.1913874      ###
#anxiety -0.6980564 0.1913874  1.0000000

#see $estimate final    0.7112650 1.0000000  0.1913874

#Semi-partial (part) correlation
spcor(grade2, method=("pearson"))
#midterm  1.0000000 0.4126773 -0.3975932
#final    0.5656767 1.0000000  0.1090088  ###
#anxiety -0.5551718 0.1110433  1.0000000

spcor.test(grade2$final, grade2$midterm, grade2$anxiety)
#then see $estimate  final    0.5656767 1.0000000  0.1090088

#####for regression assignment
lm(grade2$final~grade2$midterm+grade2$anxiety)
summary(lm(grade2$final~grade2$midterm+grade2$anxiety))
confint((lm(grade2$final~grade2$midterm)), level=0.95)
confint((lm(grade2$final~grade2$midterm+grade2$anxiety)), level=0.95)

##                     2.5 %     97.5 %
##(Intercept)    -4.92429640 86.1057470
##grade2$midterm  0.06013862  0.9701874
##grade2$anxiety -1.39282623  2.1701828