setwd("~/Desktop/MM333/week5")

#clear envirronment
rm(list = ls())

# turn off scientific notation
options(scipen = 999)

install.packages(c("broom", "car", "pROC", "performance", "marginaleffects", "caret", "tidyverse"))

# Load libraries
library(broom)
library(car)
library(pROC)
library(performance)
library(marginaleffects)
library(caret)
library(tidyverse)


# Web address of the dataset on GitHub
url <- "https://raw.githubusercontent.com/IBM/telco-customer-churn-on-icp4d/master/data/Telco-Customer-Churn.csv"

# Read the data and set up the categorical variables
telco <- read_csv(url, show_col_types = FALSE) %>%
  mutate(
    Churn = factor(Churn, levels = c("No", "Yes")),
    Contract = factor(Contract, levels = c("Month-to-month", "One year", "Two year")),
    SeniorCitizen = factor(SeniorCitizen, levels = c(0, 1), labels = c("No", "Yes")),
    PaperlessBilling = factor(PaperlessBilling, levels = c("No", "Yes"))
  )

# Activity 1 ---------------------------------------------
# Examine the structure of the dataset
glimpse(telco)
# Obtain descriptive statistics
summary(telco)
# Count the number of observations
nrow(telco)
# Count and percentage of customers who churned
table(telco$Churn)
prop.table(table(telco$Churn))
# Check for missing values
colSums(is.na(telco))
# Check for duplicate customer IDs
sum(duplicated(telco$customerID))
# Churn rate by contract type
telco %>%
  group_by(Contract) %>%
  summarise(customers = n(), churn_rate = mean(Churn == "Yes"))

# Handling Missing Values
# Inspect the customers with missing TotalCharges
telco %>%
  filter(is.na(TotalCharges)) %>%
  select(customerID, tenure, MonthlyCharges, TotalCharges)
# Remove them
telco <- telco %>% drop_na(TotalCharges)
nrow(telco)

# Activity 2 - Simple Logistic Regression --------------------------------------------------------

# Boxplot of tenure by churn status
ggplot(telco, aes(x = Churn, y = tenure)) +
  geom_boxplot() +
  labs(title = "Tenure by Churn Status", x = "Churned", y = "Tenure (months)") +
  theme_minimal()

# Fitted logistic curve
telco %>%
  mutate(churn_num = as.numeric(Churn == "Yes")) %>%
  ggplot(aes(x = tenure, y = churn_num)) +
  geom_jitter(height = 0.05, alpha = 0.1) +
  geom_smooth(method = "glm", method.args = list(family = "binomial")) +
  labs(title = "Probability of Churn by Tenure", x = "Tenure (months)", y = "Probability of churn") +
  theme_minimal()

# Fitting a Simple Logistic Regression Model
simple <- glm(Churn ~ tenure, data = telco, family = "binomial")
# Examine the results
summary(simple)


# From Coefficients to Odds Ratios

# Odds ratios with 95% confidence intervals
exp(cbind(OR = coef(simple), confint.default(simple)))


# Making Predictions
# Create new customers
new_customers <- data.frame(tenure = c(1, 12, 36, 72))
# Predict the probability of churn
predict(simple, newdata = new_customers, type = "response")

# Activity 3 — Multiple Logistic Regression -----------------------------------------------------

# Fit the multiple logistic regression model
multiple <- glm(Churn ~ tenure + MonthlyCharges + Contract + SeniorCitizen + PaperlessBilling,
                data = telco, family = "binomial")
# Examine the results
summary(multiple)

# OR, Odds ratios with 95% confidence intervals
round(exp(cbind(OR = coef(multiple), confint.default(multiple))), 3)

# Overall Model Fit
# Fit a model with no predictors (the null model)
null_model <- glm(Churn ~ 1, data = telco, family = "binomial")
# Likelihood ratio (chi-square) test
anova(null_model, multiple, test = "Chisq")
# Pseudo R-squared
r2_mcfadden(multiple)
r2_nagelkerke(multiple)


# Comparing Simple and Multiple Logistic Regression
# Compare the two models
anova(simple, multiple, test = "Chisq")
AIC(simple, multiple)

# Average marginal effects
avg_slopes(multiple)


#Effects on the Probability Scale
# Average marginal effects
avg_slopes(multiple)


# Checking the Assumptions of Logistic Regression

# Checking for Multicollinearity
# VIF for the multiple model
vif(multiple)
# Extended model including TotalCharges
extended <- glm(Churn ~ tenure + MonthlyCharges + TotalCharges + Contract + SeniorCitizen + PaperlessBilling,
                data = telco, family = "binomial")
vif(extended)
# Correlation between tenure and TotalCharges
cor(telco$tenure, telco$TotalCharges)



