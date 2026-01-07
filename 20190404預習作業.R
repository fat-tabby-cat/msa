###
### ???????????? 20180326 
### ?????? 16.2 ??? 16.3?????? R ???????????????????????????
### ?????????????????????????????????
###

setwd("C:/R")
dir()
library(foreign)
DF.ex16.1 <- read.spss("ex16-1.sav",to.data.frame=T)

##1??????AIC?????????????????????
library(MASS)
lm_full <- lm(GRADE ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM, data=DF.ex16.1)
lm_initial <- lm(GRADE ~ 1, data=DF.ex16.1)  #???????????????????????????
lm_AIC <- step(lm_full)

##??????
lm_AIC_FW <- step(lm_initial, direction="forward", trace=1, scope= ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM)
summary(lm_AIC_FW)
formula(lm_AIC_FW)

##??????
lm_AIC_BW <- step(lm_full, direction="backward", trace = 1)
summary(lm_AIC_BW)
formula(lm_AIC_BW)

##??????
lm_AIC_B <- step(lm_full, direction="both", trace = 1, scope= ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM)
summary(lm_AIC_B)
formula(lm_AIC_B)


##2??????F-test?????????????????????(???SPSS)
lm_full <- lm(GRADE ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM, data=DF.ex16.1)
lm_initial <- lm(GRADE ~ 1, data=DF.ex16.1)  #???????????????????????????
###????????????
add1(lm_initial,scope=lm_full, test="F" )
add1(update(lm_initial,~.+FINEXAM),scope=lm_full, test = "F" )  #FINEXAM???F???????????????????????????
add1(update(lm_initial,~.+FINEXAM+ABSENT),scope=lm_full, test = "F" )  #????????????ABSENT
summary(update(lm_initial,~.+FINEXAM+ABSENT))
formula(update(lm_initial,~.+FINEXAM+ABSENT))  #??????????????????


###????????????
drop1(lm_full, test = "F")
drop1(update(lm_full, ~. -GENDER),test ="F")  #GENDER???F???????????????????????????
drop1(update(lm_full,~.-GENDER-FINEXAM),test = "F")  #FINEXAM???F??????????????????
summary(update(lm_full,~.-GENDER-FINEXAM))
formula(lm_full)
formula(update(lm_full,~.-GENDER-FINEXAM))  #??????????????????


###??????add1&drop1???????????????/??????function???Author: Paul A. Rubin (rubin@msu.edu)
data(DF.ex16.1)
attach(DF.ex16.1)
stepwise_auto(GRADE ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM, GRADE ~ 1, 0.05, 0.10)
stepwise_auto(GRADE ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM, GRADE ~ GENDER + ABSENT + HOMEWORK + MIDEXAM + FINEXAM, 0.05, 0.10)

#####??????stepwise_auto?????????????????????code??????function#####
stepwise_auto <- function(full.model, initial.model, alpha.to.enter, alpha.to.leave) {
  # full.model is the model containing all possible terms
  # initial.model is the first model to consider
  # alpha.to.enter is the significance level above which a variable may enter the model
  # alpha.to.leave is the significance level below which a variable may be deleted from the model
  # (Useful things for someone to add: specification of a data frame; a list of variables that must be included)
  full <- lm(full.model);  # fit the full model
  msef <- (summary(full)$sigma)^2;  # MSE of full model
  n <- length(full$residuals);  # sample size
  allvars <- attr(full$terms, "predvars");  # this gets a list of all predictor variables
  current <- lm(initial.model);  # this is the current model
  while (TRUE) {  # process each model until we break out of the loop
    temp <- summary(current);  # summary output for the current model
    rnames <- rownames(temp$coefficients);  # list of terms in the current model
    print(temp$coefficients);  # write the model description
    p <- dim(temp$coefficients)[1];  # current model's size
    mse <- (temp$sigma)^2;  # MSE for current model
    cp <- (n-p)*mse/msef - (n-2*p);  # Mallow's cp
    fit <- sprintf("\nS = %f, R-sq = %f, R-sq(adj) = %f, C-p = %f",
                   temp$sigma, temp$r.squared, temp$adj.r.squared, cp);
    write(fit, file="");  # show the fit
    write("=====", file="");  # print a separator
    if (p > 1) {  # don't try to drop a term if only one is left
      d <- drop1(current, test="F");  # looks for significance of terms based on F tests
      pmax <- max(d[-1,6]);  # maximum p-value of any term (have to skip the intercept to avoid an NA value)
      if (pmax > alpha.to.leave) {
        # we have a candidate for deletion
        var <- rownames(d)[d[,6] == pmax];  # name of variable to delete
        if (length(var) > 1) {
          # if an intercept is present, it will be the first name in the list
          # there also could be ties for worst p-value
          # taking the second entry if there is more than one is a safe solution to both issues
          var <- var[2];
        }
        write(paste("--- Dropping", var, "\n"), file="");  # print out the variable to be dropped
        f <- formula(current);  # current formula
        f <- as.formula(paste(f[2], "~", paste(f[3], var, sep=" - ")));  # modify the formula to drop the chosen variable (by subtracting it)
        current <- lm(f);  # fit the modified model
        next;  # return to the top of the loop
      }
    }
    # if we get here, we failed to drop a term; try adding one
    # note: add1 throws an error if nothing can be added (current == full), which we trap with tryCatch
    a <- tryCatch(add1(current, scope=full, test="F"), error=function(e) NULL);  # looks for significance of possible additions based on F tests
    if (is.null(a)) {
      break;  # there are no unused variables (or something went splat), so we bail out
    }
    pmin <- min(a[-1,6]);  # minimum p-value of any term (skipping the intercept again)
    if (pmin < alpha.to.enter) {
      # we have a candidate for addition to the model
      var <- rownames(a)[a[,6] == pmin];  # name of variable to add
      if (length(var) > 1) {
        # same issue with ties, intercept as above
        var <- var[2];
      }
      write(paste("+++ Adding", var, "\n"), file="");  # print the variable being added
      f <- formula(current);  # current formula
      f <- as.formula(paste(f[2], "~", paste(f[3], var, sep=" + ")));  # modify the formula to add the chosen variable
      current <- lm(f);  # fit the modified model
      next;  # return to the top of the loop
    }
    # if we get here, we failed to make any changes to the model; time to punt
    break;
  } 
}
#####end of function stepwise_auto#####

