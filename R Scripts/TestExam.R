dat <- read.table("Data/penstemon-2.txt")

## Rename the columns from V1-12 to variable names
colnames(dat) <- c("Pop", "Block", "flwsize", "FlwDate", "height", "InflorLen", "flowers", "aborted", "fruits", "fitness", "openflws", "tscent")

## Remove first row containing variable names
dat <- dat[-1, ]

#### Summary statistics ####
## Set parameters as numerical values
dat$fitness <- as.numeric(dat$fitness)
dat$InflorLen <- as.numeric(dat$InflorLen)
dat$flwsize <- as.numeric(dat$flwsize)
dat$flowers <- as.numeric(dat$flowers)
dat$height <- as.numeric(dat$height)
dat$tscent <- as.numeric(dat$tscent)

## Create a table of summary statistics
summ_table <- data.frame(Parameter = c("Fitness", "Flower Size (mm)", "Inflorescence length (cm)", "Number of flowers", "Plant height (cm)", "Floral scent emission (ng/L/h)"),
                         Mean = c(mean(dat$fitness), mean(dat$flwsize), mean(dat$InflorLen), mean(dat$flowers), mean(dat$height), mean(dat$tscent)),
                         SD = c(sd(dat$fitness), sd(dat$flwsize), sd(dat$InflorLen), sd(dat$flowers), sd(dat$height), sd(dat$tscent)),
                         SE = c(sd(dat$fitness) / sqrt(length(dat$fitness)), sd(dat$flwsize) / sqrt(length(dat$flwsize)), sd(dat$InflorLen) / sqrt(length(dat$InflorLen)), sd(dat$flowers) / sqrt(length(dat$flowers)), sd(dat$height) / sqrt(length(dat$height)), sd(dat$tscent) / sqrt(length(dat$tscent))),
                         Min = c(min(dat$fitness), min(dat$flwsize), min(dat$InflorLen), min(dat$flowers), min(dat$height), min(dat$tscent)),
                         Max = c(max(dat$fitness), max(dat$flwsize), max(dat$InflorLen), max(dat$flowers), max(dat$height), max(dat$tscent)))

# Hypothesis: the fitness of a plant is affected by the visibility of its flowers to pollinators. 

## Plot fitness against each variable 
par(mfrow = c(1, 5))

plot(dat$flwsize, dat$fitness)
plot(dat$InflorLen, dat$fitness)
plot(dat$flowers, dat$fitness)
plot(dat$height, dat$fitness)
plot(dat$tscent, dat$fitness)

par(mfrow = c(1,1))

#### Model Selection ####
## Fit a few different models 
m1 <- lm(fitness ~ flwsize + InflorLen + flowers + height + tscent, data = dat)
hist(resid(m1))

m2 <- lm(fitness ~ flwsize + InflorLen + flowers + height, data = dat)
hist(resid(m2))

m3 <- lm(fitness ~ flwsize + height + InflorLen, data = dat)
hist(resid(m3))

m4 <- lm(fitness ~ flowers + tscent, data = dat)
hist(resid(m4))

m5 <- lm(fitness ~ flwsize + tscent, data = dat)
hist(resid(m5))

m6 <- lm(fitness ~ InflorLen + flowers + height, data = dat)
hist(resid(m6))

m7 <- lm(fitness ~ InflorLen + flowers, data = dat)
hist(resid(m7))

# This model was added after first AIC ranking (m4 was the highest) to see if there was support for interaction model
m8 <- lm(fitness ~ flowers * tscent, data = dat)

## AIC ranking for three models 
library(MuMIn)
models <- model.sel(m1, m2, m3, m4, m5, m6, m7, m8)
as.data.frame(models)[, c("df", "logLik", "AICc", "weight")]
# m8 is the highest ranked model  

## Compare original and log-transformed data for m8
m8a <- lm(fitness ~ flowers * tscent, data = dat)
m8b <- lm(log(fitness) ~ log(flowers) * log(tscent + 0.5), data = dat)
m8c <- lm(log(fitness) ~ log(flowers) + log(tscent + 0.5), data = dat)

models2 <- model.sel(m8a, m8b, m8c)
as.data.frame(models2)[, c("df", "logLik", "AICc", "weight")]
# the log-transformed data is higher ranked for the standard model (no interaction effect)

## Checking the model summary
summary(m8c)
# The R-squared value is 0.686 -- 68.6% of the variance is explained by this model

## Plot data
ggplot(data = dat, aes(log(flowers), log(fitness))) + 
  geom_point(colour = "grey50", alpha = 0.7) + 
  theme_classic() + 
  labs(x = "Log (Number of flowers)",
       y = "Log (Fitness)") + 
  geom_smooth(method = "lm") 

ggplot(data = dat, aes(log(tscent), log(fitness))) + 
  geom_point(colour = "grey50", alpha = 0.7) + 
  theme_classic() + 
  labs(x = "Log (Total floral scent (ng/L/h))",
       y = "Log (Fitness)") + 
  geom_smooth(method = "lm") 

