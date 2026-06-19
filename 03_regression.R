##multiple regression with awe and happiness as predictors of humility, controlling for condition (0 neutral, 1 awe). Neither awe, .04, t(84) 0.14, p .89, nor happiness, .19, t(84) 1.50, p .14, were significant predictors.
###weder condition noch beide anderen variablen sagen signifikant zahl der genannten stärken vorher!
fit <- lm(LnNumber_Strengths_.97~(Awe+Happy)*Cond, data=originaldata)## was genau haben sie hier als humility definiert?
summary(fit)
##including outliers

fitr <- lm(LnNumber_Strengths_.97~(Awe+Happy)*Cond, data=data_wo_outlier)## was genau haben sie hier als humility definiert?
summary(fitr)
#excluding outliers


modell <- lm(Number_Strengths_.97 ~ Awe + Happy + Cond, data = data_wo_outlier)
##excluding outliers, not allowing interaction
summary(modell)

modello <- lm(LnNumber_Strengths_.97 ~ Awe + Happy + Cond, data = originaldata)
##including outliers, not allowing interaction
summary(modello)

##possibility of testing whether or not LnNumbers or Numbers

fitb <- lm(LnBalance~(Awe+Happy)*Cond, data=data_wo_outlier)## was genau haben sie hier als humility definiert?
summary(fitb)
#excluding outliers and looking at balance as variable for humility

##other random tests for fun

model <-lm(Awe~Cond, data=data_wo_outlier)
summary(model) ### condition does predict awe

condmodel <- lm(LnNumber_Strengths_.97 ~Cond, data=data_wo_outlier)
summary(condmodel)##condition predicts numbers of strengths and weaknesses

modelo <-lm(Awe~Cond, data=originaldata)
summary(modelo) ### condition does predict awe also in originaldata

condmodelo <- lm(LnNumber_Strengths_.97 ~Cond, data=originaldata)
summary(condmodelo)##condition does not predict numbers of strengths and weaknesses in data including outliers

fitwild <- lm(LnNumber_Strengths_.97~Awe*Cond, data=data_wo_outlier)## was genau haben sie hier als humility definiert?
summary(fitwild)
#excluding

