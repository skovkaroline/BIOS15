bees <- read.csv("Data/Eulaema.csv")
names(bees)


library(MASS)
library(dplyr)
library(ggplot2)
#### Summary statistics ####

summary(bees)

bees$SA <- as.factor(bees$SA)

summ_stats <- summarize(bees, 
                        meanT = mean(MAT), 
                        sdT = sd(MAT), 
                        minT = min(MAT), 
                        maxT = max(MAT), 
                        seT = sd(MAT) / sqrt(length(MAT)), 
                        meanP = mean(MAP), 
                        sdP = sd(MAP), 
                        minP = min(MAP), 
                        maxP = max(MAP), 
                        seP = sd(MAP) / sqrt(length(MAP)), 
                        meanSeasonT = mean(Tseason), 
                        sdSeasonT = sd(Tseason), 
                        minSeasonT = min(Tseason), 
                        maxSeasonT = max(Tseason), 
                        seSeasonT = sd(Tseason) / sqrt(length(Tseason)), 
                        meanSeasonP = mean(Pseason), 
                        sdSeasonP = sd(Pseason), 
                        minSeasonP = min(Pseason), 
                        maxSeasonP = max(Pseason), 
                        seSeasonP = sd(Pseason) / sqrt(length(Pseason)), 
                        meanForest = mean(forest.), 
                        sdForest = sd(forest.), 
                        minForest = min(forest.), 
                        maxForest = max(forest.), 
                        seForest = sd(forest.) / sqrt(length(forest.)), 
                        meanLu = mean(lu_het), 
                        sdLu = sd(lu_het), 
                        minLu = min(lu_het), 
                        maxLu = max(lu_het), 
                        seLu = sd(lu_het) / sqrt(length(lu_het)), 
                        meanAlt = mean(altitude), 
                        sdAlt = sd(altitude), 
                        minAlt = min(altitude), 
                        maxAlt = max(altitude), 
                        seAlt = sd(altitude) / sqrt(length(altitude)))

summ_table <- data.frame(Variable = c("MAT", "MAP", "Tseason", "Pseason", "Forest", "LU                          Het", "Altitude"), 
                         Mean = c(summ_stats$meanT, summ_stats$meanP,       summ_stats$meanSeasonT, summ_stats$meanSeasonP, summ_stats$meanForest, summ_stats$meanLu, summ_stats$meanAlt),
                         S.D. = c(summ_stats$sdT, summ_stats$sdP, summ_stats$sdSeasonT, summ_stats$sdSeasonP, summ_stats$sdForest, summ_stats$sdLu, summ_stats$sdAlt), 
                         Min. = c(summ_stats$minT, summ_stats$minP, summ_stats$minSeasonT, summ_stats$minSeasonP, summ_stats$minForest, summ_stats$minLu, summ_stats$minAlt),
                         Max. = c(summ_stats$maxT, summ_stats$maxP, summ_stats$maxSeasonT, summ_stats$maxSeasonP, summ_stats$maxForest, summ_stats$maxLu, summ_stats$maxAlt),      S.E. = c(summ_stats$seT, summ_stats$seP, summ_stats$seSeasonT, summ_stats$seSeasonP, summ_stats$seForest, summ_stats$seLu, summ_stats$seAlt))

library(knitr)
kable(summ_table)

#### Model ranking ####
## checking correlation between predictors 
cor(bees$MAT, bees$Tseason) # -0.51
cor(bees$MAT, bees$altitude) # -0.84
cor(bees$MAP, bees$Pseason) # -0.18
cor(bees$altitude, bees$Pseason) # 0.39


m <- glm(Eulaema_nigrita ~ MAP + Pseason + forest., family = poisson, data = bees)
summary(m)
# residual deviance = 17042 on 174 df --> seriously overdispersed 

m1 <- glm.nb(Eulaema_nigrita ~ MAP + Pseason + forest., data = bees)
summary(m1)
# residual deviance = 209.29 on 174 df

m2 <- glm.nb(Eulaema_nigrita ~ MAT + MAP + Tseason + Pseason, data = bees)

m3 <- glm.nb(Eulaema_nigrita ~ forest. + lu_het, data = bees)

m4 <- glm.nb(Eulaema_nigrita ~ MAT + MAP + forest. + lu_het, data = bees)

m5 <- glm.nb(Eulaema_nigrita ~ MAT + MAP + forest.,  data = bees) 

# null model 
m0 <- glm.nb(Eulaema_nigrita ~ 1, data = bees)

mlist = list(m1, m2, m3, m4, m5, m0)
AICTab <- AIC(m1, m2, m3, m4, m5, m0)
AICTab$logLik <- unlist(lapply(mlist, logLik))
AICTab <- AICTab[order(AICTab$AIC, decreasing=F), ]
AICTab$delta <- round(AICTab$AIC - min(AICTab$AIC), 2)
lh <- exp(-0.5*AICTab$delta)
AICTab$w <- round(lh / sum(lh), 2)
AICTab

# highest rank model = m1 = MAP + Pseason + forest.

#### Plot data ####
# plotMAP <- ggplot(bees, aes(MAP, Eulaema_nigrita)) + 
#   geom_point(col = "grey", alpha = 0.5) +
#   theme_classic() + 
#   labs(x = "Mean annual precipitation (mm)",
#        y = "Eulaema nigrita abundance") 
# 
# plotPseason <- ggplot(bees, aes(Pseason, Eulaema_nigrita)) + 
#   geom_point(col = "grey", alpha = 0.5) +
#   theme_classic() + 
#   labs(x = "Precipitation seasonality",
#        y = "Eulaema nigrita abundance") 
# 
# plotForest <- ggplot(bees, aes(forest., Eulaema_nigrita)) + 
#   geom_point(col = "grey", alpha = 0.5) +
#   theme_classic() + 
#   labs(x = "Forest cover",
#        y = "Eulaema nigrita abundance") 
# 
# library(gridExtra)
# grid.arrange(plotMAP, plotPseason, plotForest)

par(mfrow = c(1,3))

plot(bees$MAP, bees$Eulaema_nigrita, 
     xlab = "Mean Annual Precipitation (mm)",
     ylab = "Eulaema nigrita abundance", 
     col = "grey")
plot(bees$Pseason, bees$Eulaema_nigrita, 
     xlab = "Precipitation seasonality",
     ylab = "Eulaema nigrita abundance", 
     col = "grey")
plot(bees$forest., bees$Eulaema_nigrita,
     xlab = "Forest cover",
     ylab = "Eulaema nigrita abundance",
     col = "grey")

#### Model summary ####
summary(m1)

coefs <- coef(m1)

# MAP: -0.00127 --> a one unit increase in mean annual precipitation decreases abundance by 0.13%.
# Pseason: 0.0199 --> 




