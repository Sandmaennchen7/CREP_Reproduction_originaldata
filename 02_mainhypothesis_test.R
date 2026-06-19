## 1 More specific analyses revealed that participants in the awe condition discussed significantly fewer strengths (M 1.20, SD .53) before choosing to write about their weaknesses 
## 1 than participants in the neutral condition (M 1.48, SD .44), t(84)=2.64, p=.01, 
## 2 though there was no effect of condition on the number of weaknesses participants listed (awe: M .82, SD .58; neutral: M =.79, SD =.49), t(84)= .27, p=.79)
##done with Strengths 97 and Weak76
####1====

t.test(cond1$LnNumber_Strengths_.97, cond0$LnNumber_Strengths_.97, alternative = "less")
###log.transformed strengths- t.test without outliers


t.test(cond0$LnNumber_Strengths_.97, cond1$LnNumber_Strengths_.97, alternative = "two.sided")
##t.test for logtransformed without outliers -> tested two sided
###

t.test(cond1_wo$LnNumber_Strengths_.97, cond0_wo$LnNumber_Strengths_.97, alternative = "less")
##t.test for log.transformed variables including outliers

t.test(cond1_wo$LnNumber_Strengths_.97, cond0_wo$LnNumber_Strengths_.97, alternative = "two.sided")
##t.test for logtransformed including outliers -> tested two sided



t.test(cond1$Number_Strengths_.97, cond0$Number_Strengths_.97, alternative = "less")
##t.test for non-logtransformed without outliers


t.test(cond1_wo$Number_Strengths_.97, cond0_wo$Number_Strengths_.97, alternative = "less")
##t.test for non-log.transformed variables including outliers


###2======= weaknesses 

t.test(cond1$LnNumber_Weak_.76, cond0$LnNumber_Weak_.76, alternative = "two.sided")
###log.transformed weaknesses - t.test without outliers



t.test(cond1_wo$LnNumber_Weak_.76, cond0_wo$LnNumber_Weak_.76, alternative = "two.sided")
##t.test for log.transformed variables including outliers
###used in original study



t.test(cond1$Number_Weak_.76, cond0$Number_Weak_.76, alternative = "two.sided")
##t.test for non-logtransformed without outliers


t.test(cond1_wo$Number_Weak_.76, cond0_wo$Number_Weak_.76, alternative = "two.sided")
##t.test for non-log.transformed variables including outliers

##test with other alternative
t.test(cond1$LnNumber_Weak_.76, cond0$LnNumber_Weak_.76, alternative = "greater")
###log.transformed weaknesses - t.test without outliers

t.test(cond1$Number_Weak_.76, cond0$Number_Weak_.76, alternative = "greater")
##t.test for non-logtransformed without outliers