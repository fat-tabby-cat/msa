###郭毓倫學長的作法

library(foreign)
file.choose()
worker=read.spss("/home/fattabby-aux/Dropbox/multivariateanalysis/homework4/Employeedata2.sav", to.data.frame=TRUE)
worker=worker[,-1]
salary$genderm<-as.numeric(factor(salary$gender, levels = c("男","女"), labels = c(1,2)))
#建議在SPSS就做好編碼；另外其他有名目尺度的數字也建議比照辦理，以免發生類似之前共線性診斷時的問題

install.packages("reghelper")
library(reghelper)
lm_salary = lm(salary ~ genderdum + educ + salbegin + jobtime + prevexp + minority , data = worker)
beta(lm_salary)
lm_salbegin=lm(salbegin~genderdum+educ+prevexp+minority, data=worker)
beta(lm_salbegin)
lm_prevexp=lm(prevexp~genderdum+educ, data=worker)
beta(lm_prevexp)
prev_exp

# https://www.itread01.com/ciyfhk.html
# another potential way
install.packages("lavaan")



###http://www.obhrm.net/index.php/%E7%94%A8R%E8%BF%9B%E8%A1%8C%E8%B7%AF%E5%BE%84%E5%88%86%E6%9E%90
library(lavaan) 
attach(worker)
pathmodel <-'salary ~ genderdum + educ + salbegin + jobtime + prevexp + minority
+ salbegin~genderdum + educ + prevexp + minority
+ prevexp ~ genderdum + educ'
pathfit <- sem(pathmodel, worker) 
