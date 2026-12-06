# set wd
setwd("~/Desktop/MM333/week4")

# install.packages(c("tidyverse", "car", "lmtest", "mediation", "interactions"))

#Load them, always put tidyverse package as last:
library(car)
library(lmtest)
library(mediation)
library(interactions)
library(tidyverse)

# import data

staff <- read_csv("~/Desktop/MM333/week4/MM333_week4_mediation.csv", show_col_types = FALSE) %>%
  mutate(department = factor(department))

regions <- read_csv("~/Desktop/MM333/week4/MM333_week4_moderation.csv", show_col_types = FALSE)

# Structure and descriptive statistics
glimpse(staff)
summary(staff)
glimpse(regions)
summary(regions)

# Number of observations
nrow(staff)
nrow(regions)

# Missing values and duplicate IDs
colSums(is.na(staff))
colSums(is.na(regions))
sum(duplicated(staff$staff_id))
sum(duplicated(regions$region_id))

# Correlations between the three main variables
staff %>%
  select(training_hours, confidence, performance) %>%
  cor() %>%
  round(2)

#calc sd
sd(regions$ad_spend_k)
sd(regions$loyalty)


# Activity 2 - Mediation Analysis ------------------------------------------------------------------------------------
# Total effect: training and performance
ggplot(staff, aes(x = training_hours, y = performance)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Training hours", y = "Performance") +
  theme_minimal()

# Path a: training and confidence
ggplot(staff, aes(x = training_hours, y = confidence)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Training hours", y = "Confidence") +
  theme_minimal()

# Path b: Confidence and performance
ggplot(staff, aes(x = confidence, y = performance)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Confidence", y = "Performance") +
  theme_minimal()


# Estimating the paths - Mediation is estimated with three regression models

# Total effect c: training -> performance
model_total <- lm(performance ~ training_hours, data = staff)

# Path a: training -> confidence
path_a <- lm(confidence ~ training_hours, data = staff)

# Paths b and c’: training and confidence -> performance
path_b <- lm(performance ~ training_hours + confidence, data = staff)

summary(model_total)
summary(path_a)
summary(path_b)

# confidence intervals
confint(model_total)
confint(path_a)
confint(path_b)


# Calculating the indirect effect by hand
a <- coef(path_a)["training_hours"]
b <- coef(path_b)["confidence"]
c_prime <- coef(path_b)["training_hours"]
c_total <- coef(model_total)["training_hours"]
# indirect effect
a * b
# direct plus indirect
c_prime + a * b
# proportion mediated
a * b / c_total


# Bootstrapped mediation - Run the following code. It may take a few seconds.
set.seed(123)
result <- mediate(path_a, path_b,
                  treat = "training_hours", mediator = "confidence",
                  boot = TRUE, sims = 5000)
summary(result)

plot(result)

# Activity 3 - Assumptions and Reporting for Mediation ----------------------------------------------------------------------------

# Diagnostic plots
par(mfrow = c(2, 2))
plot(path_b)
par(mfrow = c(1, 1))

# Statistical tests for path_b
durbinWatsonTest(path_b)
shapiro.test(residuals(path_b))
bptest(path_b)
vif(path_b)

# Influential observations
cooks <- cooks.distance(path_b)
sum(cooks > 4 / nrow(staff))

# me checking what the outliers are 
cooks_outliers <- (cooks > 4 / nrow(staff))
cooks_outliers
cooks

plot(path_b, which = 4)

# Activity 4 - Moderation Analysis ------------------------------------------------------------------------------------

# Visualising the interaction 
regions <- regions %>%
  mutate(loyalty_group = cut(loyalty,
                             breaks = quantile(loyalty, c(0, 1/3, 2/3, 1)),
                             include.lowest = TRUE,
                             labels = c("Low", "Medium", "High")))

ggplot(regions, aes(x = ad_spend_k, y = sales_k, colour = loyalty_group)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Advertising spend (£1,000s)", y = "Sales (£1,000s)",
       colour = "Loyalty") +
  theme_minimal()

# Fitting the interaction model
model_raw <- lm(sales_k ~ ad_spend_k * loyalty, data = regions)
summary(model_raw)
confint(model_raw)

# Mean Centring 

regions <- regions %>%
  mutate(ad_c  = ad_spend_k - mean(ad_spend_k),
         loy_c = loyalty - mean(loyalty))

model_c <- lm(sales_k ~ ad_c * loy_c, data = regions)
summary(model_c)


# Activity 5 - Assumptions, Simple Slopes and Plots for Moderation ------------------------------------------------------------------------------------

# Checking the assumptions

par(mfrow = c(2, 2))
plot(model_c)
par(mfrow = c(1, 1))

#.  scatterplot to check Linearity
plot(model_c, which = 1)

#.  plot to check Homoscedasticity
plot(model_c, which = 3)

#.  plot to check influential observations
plot(model_c, which = 4)

durbinWatsonTest(model_c)
shapiro.test(residuals(model_c))
bptest(model_c)

#.  scatterplot of X against W, Adequate coverage
ggplot(regions, aes(x = ad_spend_k, y = loyalty)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(x = "Ad Spend", y = "Loyalty") +
  theme_minimal()


cooks_c <- cooks.distance(model_c)
sum(cooks_c > 4 / nrow(regions))

# Coverage of X and W: are there regions at every combination?
ggplot(regions, aes(x = ad_spend_k, y = loyalty)) +
  geom_point() +
  theme_minimal()

# Simple slopes and probing the interaction

# Simple slopes at loyalty = 2, 5 and 8
sim_slopes(model_raw, pred = ad_spend_k, modx = loyalty,
           modx.values = c(2, 5, 8))

# Quick plot with the interactions package
interact_plot(model_raw, pred = ad_spend_k, modx = loyalty,
              modx.values = c(2, 5, 8), interval = TRUE, plot.points = TRUE,
              x.label = "Advertising spend (£1,000s)",
              y.label = "Predicted sales (£1,000s)",
              legend.main = "Loyalty")


