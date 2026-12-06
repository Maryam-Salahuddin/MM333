# clear environment, manually with broom in Environment
rm(list = ls())

# turn off scientific notation
options(scipen = 999)

#
setwd("~/Desktop/MM333/week 3")

# pipe
#cmd shif m, to change to %>% in Tools, global options, code, use pipe.., apply
# |> to %>% 

# install packages
install.packages(c("tidyverse", "broom", "effectsize", "rstatix", "car", " lmtest", "BayesFactor"))

#library
library(tidyverse)
library(broom)
library(effectsize)
library(rstatix)
library(car)
library(lmtest)
library(BayesFactor)

#import data
stores <- read_csv("~/Desktop/MM333/week 3/MM333_week3_regression.csv", show_col_types = FALSE) %>%
  mutate(region = factor(region, levels = c("South", "North", "East", "West")))

# Explore the datase: 
# Examine the structure of the dataset
glimpse(stores)

# Obtain descriptive statistics
summary(stores)

# Count the number of observations
nrow(stores)

# Count the number of stores in each region, categorise
table(stores$region)

# Check for missing values
colSums(is.na(stores))

# Check for duplicate store IDs
sum(duplicated(stores$store_id))

# Activity 2 - Simple Linear Regression ------------------------------
# scatterplot
ggplot(stores, aes(x = advertising_spend_k,
                   y = sales_revenue_k)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Advertising Expenditure and Sales Revenue",
    x = "Advertising expenditure (£1,000s)",
    y = "Sales revenue (£1,000s)"
  ) +
  theme_minimal()

# Fit the simple linear regression model
simple <- lm(
  sales_revenue_k ~ advertising_spend_k,
  data = stores
)

# Examine the regression results
summary(simple)


#Statistical Significance and Model Fit

#Display the regression results
summary(simple)

# Obtain 95% confidence intervals
confint(simple, level = 0.95)


# Making predictions
# Create a new observation
new_store <- data.frame(
  advertising_spend_k = 15
)

# Predict sales revenue
predict(simple, newdata = new_store)

# Obtain a 95% confidence interval expected mean sales revenue (method 1 Confidence Interval)
predict(
  simple,
  newdata = new_store,
  interval = "confidence",
  level = 0.95
)

# Obtain a 95% prediction interval of individual new store - wider (method 2 Prediction Interval)
predict(
  simple,
  newdata = new_store,
  interval = "prediction",
  level = 0.95
)


# Activity 3 - Assumptions of Linear Regression

# 1) Check Linearity
# Examine the residuals versus fitted values plot
plot(simple, which = 1)

# 2) Check Independence of Errors
# Load the required package
library(car)
# Perform the Durbin-Watson test
durbinWatsonTest(simple)

# 3) Check Normality of Residuals
# Examine the Q-Q plot
plot(simple, which = 2)

# Option with 95%CI
qqPlot(simple$residuals)

# Perform the Shapiro-Wilk test
shapiro.test(simple$residuals)

# 4) Check Homoscedasticity (homogeniety of variance)
# Examine the Scale-Location plot
plot(simple, which = 3)

# Breusch-Pagan test: 
# Load the required package
  library(lmtest)

# Perform the Breusch-Pagan test
bptest(simple)

# 5) Checking for Influential Observations
# Examine Cook's distance
plot(simple, which = 4)

# Calculate Cook's distance for each observation
cooks_d <- cooks.distance(simple)
cooks_d # to view

# Calculate the screening threshold
threshold <- 4 / nobs(simple)
# Display the threshold
threshold

# Identify observations exceeding the threshold
which(cooks_d > threshold)



# Activity 4 - Multiple Linear Regression -----------------------
# Fit the multiple regression model
multiple <- lm(
  sales_revenue_k ~ advertising_spend_k + region,
  data = stores
)

# Examine the regression results
summary(multiple)

# Obtain 95% confidence intervals
confint(multiple)

# Compare Simple and Multiple Regression
# Compare R-squared and adjusted R-squared
summary(simple)$r.squared
summary(multiple)$r.squared

summary(simple)$adj.r.squared
summary(multiple)$adj.r.squared

# Compare AIC
AIC(simple, multiple)

# Checking the Assumptions of Multiple Regression
# 1) Check Linearity
# Examine the residuals versus fitted values plot
plot(multiple, which = 1)

# 2) Check Independence of Errors
# Load the required package
library(car)
# Perform the Durbin-Watson test
durbinWatsonTest(multiple)

# 3) Check Normality of Residuals
# Examine the Q-Q plot
plot(multiple, which = 2)

# Option with 95%CI
qqPlot(multiple$residuals)

# Perform the Shapiro-Wilk test
shapiro.test(multiple$residuals)

# 4) Check Homoscedasticity (homogeneity of variance)
# Examine the Scale-Location plot
plot(multiple, which = 3)

# Breusch-Pagan test: 
# Load the required package
library(lmtest)

# Perform the Breusch-Pagan test
bptest(multiple)

# 5) Checking for Influential Observations
# Examine Cook's distance
plot(multiple, which = 4)

# Calculate Cook's distance for each observation
cooks_d_multiple <- cooks.distance(multiple)
cooks_d_multiple # to view

# Calculate the screening threshold
threshold_multiple <- 4 / nobs(multiple)
# Display the threshold
threshold_multiple

# Identify observations exceeding the threshold
which(cooks_d_multiple > threshold_multiple)

# Checking Multicollinearity
# Calculate VIF
library(car)

vif(multiple)


# Activity 5 -------------------------------------------------
# Fit the full multiple regression model
full <- lm(
  sales_revenue_k ~ advertising_spend_k +
    region +
    store_size_sq_m +
    training_hours +
    wait_time_minutes,
  data = stores
)

# Examine the regression results
summary(full)

# Obtain the AIC
AIC(full)

# Stepwise regression
# Perform bidirectional stepwise regression
selected <- step(
  full,
  direction = "both",
  trace = 1
)

# Display the final model
formula(selected)

# Examine the regression results
summary(selected)

# Comparing the Regression Models
# Compare AIC values
AIC(simple, multiple, full, selected)

# Create a summary table
model_comparison <- tibble(
  Model = c("Simple", "Multiple", "Full", "Stepwise"),
  R_squared = c(
    summary(simple)$r.squared,
    summary(multiple)$r.squared,
    summary(full)$r.squared,
    summary(selected)$r.squared
  ),
  Adjusted_R_squared = c(
    summary(simple)$adj.r.squared,
    summary(multiple)$adj.r.squared,
    summary(full)$adj.r.squared,
    summary(selected)$adj.r.squared
  ),
  AIC = c(
    AIC(simple),
    AIC(multiple),
    AIC(full),
    AIC(selected)
  )
)

# Display the comparison
model_comparison


# Before comparing them, verify that they were fitted using the same observations.
# Check the number of observations
nobs(simple)
nobs(multiple)
nobs(full)
nobs(selected)

# Comparing Models Using Bayes Factors
# Calculate BIC for both models
BIC(full)
BIC(selected)

# Calculate the approximate Bayes Factor
BF <- exp((BIC(full) - BIC(selected)) / 2)
# Display the result
BF


# Checking the Assumptions of the Stepwise Model
# 1) Check Linearity
# Examine the residuals versus fitted values plot
plot(selected, which = 1)

# 2) Check Independence of Errors
# Load the required package
library(car)
# Perform the Durbin-Watson test
durbinWatsonTest(selected)

# 3) Check Normality of Residuals
# Examine the Q-Q plot
plot(selected, which = 2)

# Option with 95%CI
qqPlot(selected$residuals)

# Perform the Shapiro-Wilk test
shapiro.test(selected$residuals)

# 4) Check Homoscedasticity (homogeneity of variance)
# Examine the Scale-Location plot
plot(selected, which = 3)

# Breusch-Pagan test: 
# Load the required package
library(lmtest)

# Perform the Breusch-Pagan test
bptest(selected)

# 5) Checking for Influential Observations
# Examine Cook's distance
plot(selected, which = 4)

# Calculate Cook's distance for each observation
cooks_d_selected <- cooks.distance(selected)
cooks_d_selected # to view

# Calculate the screening threshold
threshold_selected <- 4 / nobs(selected)
# Display the threshold
threshold_selected

# Identify observations exceeding the threshold
which(cooks_d_selected > threshold_selected)

# Checking Multicollinearity
# Calculate VIF
library(car)

vif(selected)

# Check Multicollinearity for Stepwise Model
nobs(simple)
nobs(multiple)
nobs(full)
nobs(selected)
# Examine correlations between numeric predictors
stores %>% 
  select(
    advertising_spend_k,
    store_size_sq_m,
    training_hours,
    wait_time_minutes
  ) %>% 
  cor()

# Check multicollinearity in the full model
vif(full)

# Check multicollinearity in the selected model
vif(selected)

