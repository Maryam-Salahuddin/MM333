# clear environment
rm(list = ls())

# turn off scientific notation
options(scipen = 999)

#set wd
setwd("~/Desktop/MM333/week8")

# install.packages(c("ez", "lme4", "lmerTest", "performance", "tidyverse"))

#load libraries - Load lmerTest after lme4
library(ez)
library(lme4)
library(lmerTest)
library(performance)
library(tidyverse)

# Read the "Males" wage panel dataset (Ecdat package) directly from the Rdatasets GitHub repository
raw <- read_csv("https://raw.githubusercontent.com/vincentarelbundock/Rdatasets/master/csv/Ecdat/Males.csv")

# Check the data
raw

# Activity 1 

# Explore the dataset

# Structure and descriptive statistics
glimpse(raw)
summary(raw)

# How many workers, and how many rows per worker?
n_distinct(raw$nr)
raw %>% count(nr) %>% count(n, name = "workers")

# How many rows per year?
table(raw$year)

# Missing values and duplicate rows
colSums(is.na(raw))
sum(duplicated(raw))

# How many rows have a negative log wage?
sum(raw$wage < 0)

# to get the summary of wage including min, max, mean 
summary(raw$wage)


# Choosing the time (within) points and converting the worker identifier and the year into factors

# Keep three years for the repeated measures ANOVA
pay <- raw %>%
  filter(year %in% c(1980, 1983, 1987)) %>%
  # Set up the ID and the time factor
  mutate(nr   = factor(nr),
         year = factor(year))

# Number of rows, and rows per year
nrow(pay)
table(pay$year)

# Activity 2 - Wide and Long Data --------------------------------------------------------------

# Long to wide: one row per worker, one column per year
pay_wide <- pay %>%
  select(nr, year, wage) %>%
  pivot_wider(names_from = year, values_from = wage, names_prefix = "wage_")

pay_wide
dim(pay_wide)

# Wide to long: back to one row per worker per year, ezANOVA needs long data 
pay_long <- pay_wide %>%
  pivot_longer(cols = c(wage_1980, wage_1983, wage_1987),
               names_to = "year",
               values_to = "wage",
               names_prefix = "wage_") %>%
  mutate(year = factor(year, levels = c("1980", "1983", "1987")))

pay_long
dim(pay_long)

# Activity 3 - Repeated Measures ANOVA --------------------------------------------------------------

# Visualising the change

# Number of workers, mean and standard deviation of log wage by year
pay %>%
  group_by(year) %>%
  summarise(n = n(), mean = mean(wage), sd = sd(wage),
            hourly_wage = exp(mean(wage)))

# Mean log wage by year, with error bars of one standard error
ggplot(pay, aes(x = year, y = wage, group = 1)) +
  stat_summary(fun = mean, geom = "line") +
  stat_summary(fun = mean, geom = "point", size = 3) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.1) +
  labs(x = "Year", y = "Mean log hourly wage") +
  theme_minimal()

# Fit the Model

# Fit the repeated measures ANOVA, check Mauchly's Test for Sphericity, and Greenhouse-Geisser correction
model_rm <- ezANOVA(data = pay, dv = wage, wid = nr, within = year,
                    detailed = TRUE)
model_rm

# Activity 4 - Sphericity and Follow-Up Tests --------------------------------------------------------------

# Which years differ? Paired t-tests with a Bonferroni adjustment
pay <- pay %>% arrange(year, nr)
pairwise.t.test(pay$wage, pay$year, paired = TRUE,
                p.adjust.method = "bonferroni")

# All eight years
pay_all <- raw %>%
  mutate(nr = factor(nr), year = factor(year))

pay_all %>%
  group_by(year) %>%
  summarise(mean = mean(wage))

model_rm_all <- ezANOVA(data = pay_all, dv = wage, wid = nr, within = year)
model_rm_all


# Activity 5 - Nested Data: Pay Across Industries --------------------------------------------------------------

# One year only: one row per worker
y87 <- raw %>%
  filter(year == 1987) %>%
  mutate(industry = factor(industry))

# Number of workers and mean log wage by industry
y87 %>%
  group_by(industry) %>%
  summarise(n = n(), mean = mean(wage)) %>%
  arrange(desc(mean))

# Boxplot of log wage by industry, ordered by the median
ggplot(y87, aes(x = reorder(industry, wage, FUN = median), y = wage)) +
  geom_boxplot() +
  coord_flip() +
  labs(x = "Industry", y = "Log hourly wage (1987)") +
  theme_minimal()


# The null model and the ICC

# Null model: no predictors, a random intercept for industry
model_null <- lmer(wage ~ 1 + (1 | industry), data = y87)
summary(model_null)

# Intraclass correlation
icc(model_null)

# Activity 6 — Multilevel Model MLM with a Predictor --------------------------------------------------------------

