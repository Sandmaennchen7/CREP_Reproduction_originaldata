###inference statistics==================
## 1 awe and neutral conditions had a different balance between disclosing their strengths and weaknesse

##regression with omnibus ==
fit_lnbal <- lm(LnBalance ~ Cond, data=originaldata)
summary(fit_lnbal) ## log-transformed including outliers

fit_bal <- lm(Balance ~ Cond, data=originaldata)
summary(fit_bal) ##  not log-transformed including outliers

    
fit_lnbal <- lm(LnBalance ~ Cond, data=data_wo_outlier)
    summary(fit_lnbal)  ## log-trnsformed without outliers 
    fit_bal <- lm(Balance ~ Cond, data=data_wo_outlier)
    summary(fit_bal) ## not log-transformed without outliers

##t-value for summary(fit_lnbal)
    qt(0.01953, df=84)
    
###t-testing ==
    cond0<- data_wo_outlier%>%
      filter(Cond==0)
    cond1<- data_wo_outlier%>%
      filter (Cond==1)
    
    
    t.test(cond1$LnBalance, cond0$LnBalance, alternative = "two.sided")
    ###log.transformed Balance - t.test without outliers
    
    cond0_wo<- originaldata%>%
      filter(Cond==0)
    cond1_wo <- originaldata%>%
      filter (Cond==1)
    t.test(cond1_wo$LnBalance, cond0_wo$LnBalance, alternative = "two.sided")
    ##t.test for log.transformed variables including outliers
    
    
    # Richtiger Code für unabhängige Stichproben:
    t.test(cond1$Balance, cond0$Balance, alternative = "two.sided")
    ##t.test for non-logtransformed without outliers
    
    
    

    
