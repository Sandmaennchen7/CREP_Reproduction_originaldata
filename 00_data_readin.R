##packages=========
library(haven)
library(tidyverse)
library(summarytools)
library (dplyr)
library(ggplot2)
library(rio)

##Read in data ======================
originaldata <- read_sav("raw_data/RRBehavioralHumility_Deidentified.sav")

###Preprocessing======
data_wo_outlier <-originaldata %>%
  filter(SelectOut==0)
export(data_wo_outlier, file="processed_data/data_wo_outlier.csv")
#create dataset without outliers

table(originaldata$SelectOut)
View(originaldata)
view(dfSummary(originaldata))

View(data_wo_outlier)
view(dfSummary(data_wo_outlier))

