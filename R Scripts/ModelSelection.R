names(bees)

m <- glm(Eulaema_nigrita ~ MAT + MAP + Tseason + Pseason + altitude + forest. + lu_het, data = bees)
summary(m)
logLik(m)
# AIC: 2244.8, logLik: -1113.415 (df = 9)

## climatic variables 
m1 <- glm(Eulaema_nigrita ~ MAT + MAP + Tseason + Pseason + altitude, data = bees)
summary(m1)
logLik(m1)
# AIC: 2246.3, logLik: -1116.161 (df = 7)

## land-use variables
m2 <- glm(Eulaema_nigrita ~ forest. + lu_het, data = bees)
summary(m2)
logLik(m2)
# AIC: 2248.6, logLik: -1120.313 (df = 4)

m3 <- glm(Eulaema_nigrita ~ MAT + MAP + forest. + lu_het, data = bees)
summary(m3)
logLik(m3)
# AIC: 2245.3, logLik: -1116.651 (df = 6)

m4 <- glm(Eulaema_nigrita ~ MAT + MAP + forest., data = bees)
summary(m4)
logLik(m4)
# AIC: 2243.3, logLik = -1116.663 (df = 5)

m5 <- glm(Eulaema_nigrita ~ MAP + Pseason + forest., data = bees)
summary(m5)
logLik(m5)
# AIC: 2239.3, logLik = -1114.653 (df=5)


library(MuMIn)
models <- model.sel(m, m1, m2, m3, m4, m5)
as.data.frame(models)[, c("df", "logLik", "AICc", "weight")]



