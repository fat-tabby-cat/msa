###
### 透過附檔 ch16c.sav（SPSS 格式），挑選適合的兩個變項，
### 先分別求得敘述統計量、繪製散佈圖（scatter plot）、
### 並計算其相關係數（correlation coefficient），
### 分別回覆 SPSS 與 R 的成果
###


### R full reference manual
### https://cran.r-project.org/manuals.html
### help.start()

library(help="base")
library(help="stats")
library(help="graphics")
library(help="foreign")


### Reset working folder and read SPSS data

setwd("C:/R")
dir()
library(foreign)

DF.ch16c = read.spss("ch16c.sav", to.data.frame=T)
DF.ch16c
DF.ch16c[]
mode(DF.ch16c)
names(DF.ch16c)
dim(DF.ch16c)

dim.ch16c = dim(DF.ch16c)
dim.ch16c
dim.ch16c[1]; dim.ch16c[2]

attributes(DF.ch16c)
attr.ch16c = attributes(DF.ch16c)
attr.ch16c$names
attr.ch16c$variable.labels
max(attr.ch16c$row.names)

DF.ch16c$sex
DF.ch16c["sex"]
DF.ch16c[2]
DF.ch16c[1:3]
DF.ch16c[1,3]


### Pick two continuous variables and 
### https://dl.dropboxusercontent.com/u/101584453/web/st/htm/descriptive.html#單組樣本的敘述統計

DF.ch16c$basemath
DF.ch16c$science

summary(DF.ch16c)
summary(DF.ch16c$basemath); summary(DF.ch16c$science)
var(DF.ch16c$basemath); sd(DF.ch16c$basemath)
quantile(DF.ch16c$basemath, 0.25); quantile(DF.ch16c$basemath, 0.75) 
IQR(DF.ch16c$basemath)


### Draw the scatter plot & calculate correlation
### R functions cov(), cor(), cor.test()

plot(DF.ch16c$basemath ~ DF.ch16c$science)
cov(DF.ch16c$basemath, DF.ch16c$science)
cor(DF.ch16c$basemath, DF.ch16c$science)
cor.test(DF.ch16c$basemath, DF.ch16c$science)

cor1 = cor.test(DF.ch16c$basemath, DF.ch16c$science)
cor1
mode(cor1) 
names(cor1)
cor1$estimate
cor1$conf.int
cor1$conf.int[1]
cor1$conf.int[2]
cor1$p.value

cor2 = cor.test(DF.ch16c$basemath, DF.ch16c$science,
                alternative="greater", conf.level = 0.95)
cor2







