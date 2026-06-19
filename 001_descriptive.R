#descriptive statistics=================

### all data where there were no weaknesses listed were excluded
##there are two different numbers of strengths and weaknesses (observed/anaöysed by two differnt people and one category where these two observations are averaged -> one used for analysis)

##variables needed for reproduction of main analysis
#first mentioned calculations
##made into a composite ( .96). In this study the awe video elicited greater awe (M 5.82, SD 1.18), t(84) 12.18, p .001, and happiness (M 4.66, SD 1.70), t(86) 5.30, p .001, than the neutral video (awe ratings: M 2.29, SD 1.49; happy ratings: M 2.77, SD 1.64).
awe <- originaldata$Awe
length(awe)
fear <-originaldata$Fear
length(fear)
happiness <- originaldata$Happy
length(happiness)
wonder <- originaldata$Wonder
length(wonder)
amazement <- originaldata$Amazement
length(amazement)

#balance-relevant -> strengths/weaknesses log-transformed
balance <- originaldata$Balance
length(balance)
# Filtert alle Werte heraus, die NICHT NA sind
balanceNA <- balance[!is.na(balance)]
length(balanceNA)

##number of strengths -> main hypothesis
strengths97 <- originaldata$Number_Strengths_.97 ## used for balance
length(strengths97)
mean(strengths97)
#number of weaknesses
weaks76 <- originaldata$Number_Weak_.76 ##used for balance
length(weaks76)
mean(weaks76)
# Filtert alle Werte heraus, die NICHT NA sind
weaks76NA <- originaldata %>% 
  filter(weaks76 != 0)
dim(weaks76NA) ##91

#descriptive statistics ========
##for the first hypothesis
#awe vs. happiness
originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarise(mean_awe = mean(Awe, na.rm = TRUE),
            sd_awe = sd(Awe, na.rm = TRUE),
            mean_happiness = mean(Happy, na.rm = TRUE),
            sd_happiness = sd(Happy, na.rm = TRUE))

##no comp   

originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarise(mean_awe = mean(AweComp, na.rm = TRUE),
            sd_awe = sd(AweComp, na.rm = TRUE),
            mean_happiness = mean(Happy, na.rm = TRUE),
            sd_happiness = sd(Happy, na.rm = TRUE))
##comp

## balance strengths and weaknesses
originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarise(meanbalance = mean(Balance, na.rm = TRUE),
            sd_balance = sd(Balance, na.rm = TRUE))

##strengths and weaknesses
originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarise(mean_strengths = mean(Number_Strengths_.97, na.rm = TRUE),
            sd_strengths = sd(Number_Strengths_.97, na.rm = TRUE),
            mean_weakness = mean(Number_Weak_.76, na.rm = TRUE),
            sd_weakness = sd(Number_Weak_.76, na.rm = TRUE),
            mean_strengthsRF = mean(Number_Strengths_RF, na.rm = TRUE),
            sd_strengthsRF = sd(Number_Strengths_RF, na.rm = TRUE),
            mean_weaknessRF = mean(Number_Weak_RF, na.rm = TRUE),
            sd_weaknessRF = sd(Number_Weak_RF, na.rm = TRUE))
originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarise(
    mean_strengthsJS = mean(Number_Strengths_JS, na.rm = TRUE),
    sd_strengthsJS = sd(Number_Strengths_JS, na.rm = TRUE),
    mean_weaknessJS = mean(Number_Weak_JS, na.rm = TRUE),
    sd_weaknessJS = sd(Number_Weak_JS, na.rm = TRUE))


originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarise(mean_strengths = mean(Number_Strengths_.97, na.rm = FALSE),
            sd_strengths = sd(Number_Strengths_.97, na.rm = FALSE),
            mean_weakness = mean(Number_Weak_.76, na.rm = FALSE),
            sd_weakness = sd(Number_Weak_.76, na.rm = FALSE),
            mean_strengthsRF = mean(Number_Strengths_RF, na.rm = FALSE),
            sd_strengthsRF = sd(Number_Strengths_RF, na.rm = FALSE),
            mean_weaknessRF = mean(Number_Weak_RF, na.rm = FALSE),
            sd_weaknessRF = sd(Number_Weak_RF, na.rm = FALSE),
            mean_strengthsJS = mean(Number_Strengths_JS, na.rm = FALSE),
            sd_strengthsJS = sd(Number_Strengths_JS, na.rm = FALSE),
            mean_weaknessJS = mean(Number_Weak_JS, na.rm = FALSE),
            sd_weaknessJS = sd(Number_Weak_JS, na.rm = FALSE)) ###hier noch einfluss der nuller rausbekommen?


##plot          
means <- originaldata %>%
  filter(SelectOut==0)%>%
  group_by(Cond) %>%
  summarize(mean_awe = mean(Awe, na.rm = TRUE),
            mean_strengths = mean(Number_Strengths_.97, na.rm = TRUE))

ggplot(originaldata, aes(x = Cond, y = Awe)) +
  geom_point(size = 3) 
theme_minimal()

###einfache Übersicht

ggplot(originaldata, aes(x = Awe, y = Number_Strengths_.97)) +
  geom_point() +
  facet_wrap(~Cond) +  # Teilt den Plot automatisch in Cond = 0 und Cond = 1
  labs(title = "Vergleich nach Bedingung (Cond)")

###sortieren nach Condition

###einzeichnen means

# 2. Plotten
ggplot(originaldata, aes(x = Awe, y = Number_Strengths_.97)) +
  geom_point(alpha = 0.5, color = "darkgray") +  # Punkte leicht ausgegraut, damit die Linien poppen
  
  # Vertikale Linie für den Mean von Awe (x-Achse)
  geom_vline(data = means, aes(xintercept = mean_awe), 
             color = "firebrick", linetype = "dashed", size = 0.8) +
  
  # Horizontale Linie für den Mean von Number_Strengths (y-Achse)
  geom_hline(data = means, aes(yintercept = mean_strengths), 
             color = "royalblue", linetype = "dashed", size = 0.8) +
  
  facet_wrap(~Cond) +
  labs(
    title = "Vergleich nach Bedingung (Cond)",
    subtitle = "Gestrichelte Linien zeigen die jeweiligen Mittelwerte (Rot = Awe, Blau = Strengths)",
    x = "Awe",
    y = "Number of Strengths (.97)"
  ) +
  theme_minimal()