rm(list = ls())
#### Multiple regression and variable selection ####
plants <- read.csv("alpineplants.csv")
head(plants)
summary(plants)
names(plants)

plot(plants)

## Build model
m1 <- lm(Thalictrum.alpinum ~ mean_T_winter + max_T_winter + min_T_winter + mean_T_summer +
           max_T_summer + min_T_summer + light + snow + soil_moist + altitude, data = plants)

## Check residuals 
hist(residuals(m1))

## Sqrt-transform model
m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + max_T_winter + min_T_winter + mean_T_summer +
           max_T_summer + min_T_summer + light + snow + soil_moist + altitude, data = plants)

## Check residuals
hist(residuals(m1))

## Check model
summary(m1)
# remove soil moisture

m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + max_T_winter + min_T_winter + mean_T_summer +
           max_T_summer + min_T_summer + light + snow + altitude, data = plants)

summary(m1)
# remove altitude

m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + max_T_winter + min_T_winter + mean_T_summer +
           max_T_summer + min_T_summer + light + snow, data = plants)

summary(m1)
# remove light


m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + max_T_winter + min_T_winter + mean_T_summer +
           max_T_summer + min_T_summer + snow, data = plants)

summary(m1)
# remove snow


m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + max_T_winter + min_T_winter + mean_T_summer +
           max_T_summer + min_T_summer, data = plants)

summary(m1)
# remove min T winter

m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + max_T_winter + mean_T_summer +
           max_T_summer + min_T_summer, data = plants)

summary(m1)
# remove max T winter

m1 <- lm(sqrt(Thalictrum.alpinum) ~ mean_T_winter + mean_T_summer +
           max_T_summer + min_T_summer, data = plants)

summary(m1)

# final model: mean T winter + mean T summer + max T summer + min T summer

#### ANCOVA ####
rm(list=ls())
blossoms <- read.csv("blossoms.csv")

# Omit NAs
blossoms <- blossoms |>
  na.omit()

names(blossoms)
head(blossoms)

## Compute upper bract width per population
tapply(blossoms$UBW, blossoms$pop, mean, na.rm=T)

## Summary statistics 
summary(blossoms)

tail(blossoms)

# group by population
pops <- group_by(blossoms, pop)
tail(pops)

# summary table
summary(pops)

summ_table <- summarize(pops, ASDm = mean(ASD),
          GADm = mean(GAD),
          GASsd = sd(GAD),
          GSDm = mean(GSD),
          GSDsd = sd(GSD),
          LBLm = mean(LBL),
          LBLsd = sd(LBL),
          LBWm = mean(LBW),
          LBWsd = sd(LBW),
          UBLm = mean(UBL),
          UBLsd = sd(UBL),
          UBWm = mean(UBW),
          UBWsd = sd(UBW),
          GWm = mean(GW),
          GWsd = sd(GW),
          GAm = mean(GA),
          GAsd = sd(GA))

summ_table

plot(pops$UBW, pops$LBW) # positively correlated
plot(pops$ASD, pops$GSD) # no correlation 
plot(pops$GA, pops$GAD) # weak positive correlation
plot(pops$GA, pops$GSD) # weak positive correlation 
plot(pops$UBW, pops$ASD)

m <- lm(ASD ~ UBW * UBL + LBL * LBW, data = pops)
summary(m)
anova(m)


m2 <- lm(ASD ~ GAD + GSD + GW * GA, data = pops)
summary(m2)
