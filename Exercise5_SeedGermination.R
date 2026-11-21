rm(list = ls())
#### Seed Germination ####
dat <- read.csv("C:/Users/skovk/OneDrive/Desktop/BIOS15 Files/dormancy.csv")
head(dat)
names(dat)

germ <- dat$germ2 * dat$nseed # successes
notgerm <- dat$nseed - germ # failures

## plot raw data ##
par(mfrow=c(1,1))

plot(dat$timetosowing, dat$germ2,
     xlab = "Time to sowing",
     ylab = "Success rate")

## fit the model ##
mod <- glm(germ2 ~ timetosowing, "binomial", weights = nseed, data = dat)

# read summary 
summary(mod)

# extract coefficients
coefs <- summary(mod)$coef
# eta = -4.3 + 0.037x

## duration of after-ripening required for P = 0.5 ## 
# 0 = B0 + B1*x --> x = -B0/B1
t_50 <- -coefs[1,1] / coefs[2,1]
# 117.2 days of after-ripening for 0.5 chance of germinating

## pseudo-Rsquared ##
library(MuMIn)
r.squaredGLMM(mod)
# R2c = 0.65 / 0.60

## predict ## 
# time to sowing values
t_pred <- seq(min(dat$timetosowing), max(dat$timetosowing), length.out = 200)
# predicted y values
y_hat <- coefs[1,1] + coefs[2,1]*t_pred

invlogit <- function(x) 1 / (1 + exp(-x))

# transform to probability scale
p_hat <- invlogit(y_hat)


## Tjur's D ##
mean(p_hat[dat$germ2 == 1]) - mean(p_hat[dat$germ2 == 0])

plot(dat$timetosowing, dat$germ2, las = 1,
               xlab = "Time to sowing (days)", 
               ylab = "Proportion germinated")
lines(t_pred, p_hat, lwd = 2)
abline(h = 0.5, lty = 2)
abline(v = t_50, lty = 2)

### subset CC population data ###
subdatCC <- dat[dat$pop=="CC",]

germCC <- subdatCC$germ2 * subdatCC$nseed # successes
notgermCC <- subdatCC$nseed - germ # failures

## plot raw data ##
plot(subdatCC$timetosowing, subdatCC$germ2,
     xlab = "Time to sowing",
     ylab = "Success rate")

## fit the model ##
modCC <- glm(germ2 ~ timetosowing, "binomial", weights = nseed, data = subdatCC)

# other way to model (identical to first model)
glm(cbind(germCC, notgermCC) ~ timetosowing, "binomial", data=subdatCC)

# read summary 
summary(modCC)

# extract coefficients
coefs <- summary(modCC)$coef
# eta = -3.58 + 0.033x

## duration of after-ripening required for P = 0.5 ## 
# 0 = B0 + B1*x --> x = -B0/B1
t_50 <- -coefs[1,1] / coefs[2,1]
# 107.3 days of after-ripening for 0.5 chance of germinating

## pseudo-Rsquared ##
library(MuMIn)
r.squaredGLMM(modCC)
# R2c = 0.6 / 0.55

## predict ## 
# time to sowing values
t_pred <- seq(min(subdatCC$timetosowing), max(subdatCC$timetosowing), by = 10)
# predicted y values
y_hat <- coefs[1,1] + coefs[2,1]*t_pred

invlogit <- function(x) 1 / (1 + exp(-x))

# transform to probability scale
p_hat <- invlogit(y_hat)


## Tjur's D ##
mean(p_hat[subdatCC$germ2 == 1]) - mean(p_hat[subdatCC$germ2 == 0])

par(mfrow = c(2,2))

plotCC <- plot(subdatCC$timetosowing, subdatCC$germ2, las = 1,
     xlab = "Time to sowing (days)", 
     ylab = "Proportion germinated",
     main = "CC")
lines(t_pred, p_hat, lwd = 2)
abline(h = 0.5, lty = 2)
abline(v = t_50, lty = 2)
  

### Subset LM population ###
rm(list=ls())

subdatLM <- dat[dat$pop=="LM",]

germLM <- subdatLM$germ2 * subdatLM$nseed # successes
notgermLM <- subdatLM$nseed - germLM # failures

## plot raw data ##
plot(subdatLM$timetosowing, subdatLM$germ2,
     xlab = "Time to sowing",
     ylab = "Success rate")

## fit the model ##
modLM <- glm(germ2 ~ timetosowing, "binomial", weights = nseed, data = subdatLM)

# other way to model (identical to first model)
glm(cbind(germLM, notgermLM) ~ timetosowing, "binomial", data=subdatLM)

# read summary 
summary(modLM)

# extract coefficients
coefs <- summary(modLM)$coef
# eta = -7.52 + 0.043x

## duration of after-ripening required for P = 0.5 ## 
# 0 = B0 + B1*x --> x = -B0/B1
t_50 <- -coefs[1,1] / coefs[2,1]
# 173.7 days of after-ripening for 0.5 chance of germinating

## pseudo-Rsquared ##
library(MuMIn)
r.squaredGLMM(modLM)
# R2c = 0.73 / 0.46

## predict ## 
# time to sowing values
t_pred <- seq(min(subdatLM$timetosowing), max(subdatLM$timetosowing), length.out = 200)

# predicted y values
y_hat <- coefs[1,1] + coefs[2,1]*t_pred

invlogit <- function(x) 1 / (1 + exp(-x))

# transform to probability scale
p_hat <- invlogit(y_hat)

## Tjur's D ##
mean(p_hat[subdatLM$germ2 == 1]) - mean(p_hat[subdatLM$germ2 == 0])

plot(subdatLM$timetosowing, subdatLM$germ2, las = 1,
     xlab = "Time to sowing (days)", 
     ylab = "Proportion germinated",
     main = "LM")
lines(t_pred, p_hat, lwd = 2)
abline(h = 0.5, lty = 2)
abline(v = t_50, lty = 2)

### PM population ###
subdatPM <- dat[dat$pop=="PM",]

germPM <- subdatPM$germ2 * subdatPM$nseed # successes
notgermPM <- subdatPM$nseed - germPM # failures

## plot raw data ##
plot(subdatPM$timetosowing, subdatPM$germ2,
     xlab = "Time to sowing",
     ylab = "Success rate")

## fit the model ##
modPM <- glm(germ2 ~ timetosowing, "binomial", weights = nseed, data = subdatPM)

# read summary 
summary(modPM)

# extract coefficients
coefs <- summary(modPM)$coef
# eta = -8.72 + 0.01x

## duration of after-ripening required for P = 0.5 ## 
# 0 = B0 + B1*x --> x = -B0/B1
t_50 <- -coefs[1,1] / coefs[2,1]
# 87.34 days of after-ripening for 0.5 chance of germinating

## pseudo-Rsquared ##
library(MuMIn)
r.squaredGLMM(modPM)
# R2c = 0.93 / 0.92

## predict ## 
# time to sowing values
t_pred <- seq(min(subdatPM$timetosowing), max(subdatPM$timetosowing), length.out = 200)
# predicted y values
y_hat <- coefs[1,1] + coefs[2,1]*t_pred

invlogit <- function(x) 1 / (1 + exp(-x))

# transform to probability scale
p_hat <- invlogit(y_hat)


## Tjur's D ##
mean(p_hat[subdatCC$germ2 == 1]) - mean(p_hat[subdatCC$germ2 == 0])


plot(subdatPM$timetosowing, subdatPM$germ2, las = 1,
     xlab = "Time to sowing (days)", 
     ylab = "Proportion germinated",
     main = "PM")
lines(t_pred, p_hat, lwd = 2)
abline(h = 0.5, lty = 2)
abline(v = t_50, lty = 2)

### T population ###
subdatT <- dat[dat$pop=="T",]

germT <- subdatT$germ2 * subdatT$nseed # successes
notgermT <- subdatT$nseed - germT # failures

## plot raw data ##
plot(subdatT$timetosowing, subdatT$germ2,
     xlab = "Time to sowing",
     ylab = "Success rate")

## fit the model ##
modT <- glm(germ2 ~ timetosowing, "binomial", weights = nseed, data = subdatT)

# read summary 
summary(modT)

# extract coefficients
coefs <- summary(modT)$coef
# eta = -4.72 + 0.049x

## duration of after-ripening required for P = 0.5 ## 
# 0 = B0 + B1*x --> x = -B0/B1
t_50 <- -coefs[1,1] / coefs[2,1]
# 96.25 days of after-ripening for 0.5 chance of germinating

## pseudo-Rsquared ##
library(MuMIn)
r.squaredGLMM(modT)
# R2c = 0.77 / 0.73

## predict ## 
# time to sowing values
t_pred <- seq(min(subdatT$timetosowing), max(subdatT$timetosowing), length.out = 200)
# predicted y values
y_hat <- coefs[1,1] + coefs[2,1]*t_pred

invlogit <- function(x) 1 / (1 + exp(-x))

# transform to probability scale
p_hat <- invlogit(y_hat)


## Tjur's D ##
mean(p_hat[subdatCC$germ2 == 1]) - mean(p_hat[subdatCC$germ2 == 0])


plot(subdatT$timetosowing, subdatT$germ2, las = 1,
     xlab = "Time to sowing (days)", 
     ylab = "Proportion germinated",
     main = "T")
lines(t_pred, p_hat, lwd = 2)
abline(h = 0.5, lty = 2)
abline(v = t_50, lty = 2)


#### Results #### 

# Longer after-ripening time (time to sowing) increases the probability of seed germination. 

# Population LM, at a germination probability of 0.5, 
# has a time to sowing of around 176 days, which is higher than its max value. 
# Thus, this population had the lowest proportion of germinated seeds within the time frame.

# Population PM had the shortest time to sowing at a germination probability of 0.5,
# of around 87 days. 

# Population T had the highest B1 value (0.049).
# Population PM had the lowest B1 value (0.01). 
