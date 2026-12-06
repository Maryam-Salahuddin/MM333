# clear environment
rm(list = ls())

# turn off scientific notation
options(scipen = 999)

#set wd
setwd("~/Desktop/MM333/week9")

# install.packages(c("RKaggle", "psych", "GPArotation", "effectsize", "tidyverse"))

# Load the library
library(RKaggle)
library(psych)
library(GPArotation)
library(effectsize)
library(tidyverse)

# Download and read the "airline-passenger-satisfaction" dataset from Kaggle
raw <- RKaggle::get_dataset("teejmahal20/airline-passenger-satisfaction")

# The dataset comes as two files (train.csv and test.csv), so R returns a list
# of two data frames. We stack them into a single data frame.
raw <- bind_rows(raw)

# Check the data
raw

# Activity 1

# Explore and prepare the dataset
# Structure of the data
glimpse(raw)

# Rename the 14 rating items
survey_all <- raw %>%
  rename(wifi             = `Inflight wifi service`,
         time_convenient  = `Departure/Arrival time convenient`,
         online_booking   = `Ease of Online booking`,
         gate_location    = `Gate location`,
         food_drink       = `Food and drink`,
         online_boarding  = `Online boarding`,
         seat_comfort     = `Seat comfort`,
         entertainment    = `Inflight entertainment`,
         onboard_service  = `On-board service`,
         leg_room         = `Leg room service`,
         baggage          = `Baggage handling`,
         checkin          = `Checkin service`,
         inflight_service = `Inflight service`,
         cleanliness      = Cleanliness)

# A vector with the names of the 14 items, used throughout the workshop
item_names <- c("wifi", "time_convenient", "online_booking", "gate_location",
                "food_drink", "online_boarding", "seat_comfort", "entertainment",
                "onboard_service", "leg_room", "baggage", "checkin",
                "inflight_service", "cleanliness")

# How many passengers, and how many "not applicable" (0) answers per item?
nrow(survey_all)
survey_all %>% summarise(across(all_of(item_names), ~ sum(.x == 0)))

# Keep only passengers who gave a genuine rating (1 to 5) on every item
survey <- survey_all %>%
  filter(if_all(all_of(item_names), ~ .x > 0)) %>%
  mutate(class        = factor(Class, levels = c("Eco", "Eco Plus", "Business")),
         satisfaction = factor(satisfaction,
                               levels = c("neutral or dissatisfied", "satisfied")))

# The 14 items only: this is the data we will reduce
items <- survey %>% select(all_of(item_names))
nrow(items)
summary(items)



# Activity 2 — Is the data suitable for PCA? ----------------------------------------------------------
# Correlation matrix, rounded to 2 decimal places
round(cor(items), 2)

# Visual version of the correlation matrix
corPlot(cor(items), numbers = TRUE, upper = FALSE, cex = 0.6)

# Kaiser-Meyer-Olkin measure: overall and for each item
KMO(items)

# Bartlett's test of sphericity
cortest.bartlett(items)

# Activity 3 — Running PCA and choosing the number of components ----------------------------------------------------------

# PCA on the standardised items
pca <- prcomp(items, scale. = TRUE)
summary(pca)

# Eigenvalues: the squared standard deviations of the components
eigenvalues <- pca$sdev^2
round(eigenvalues, 2)

# How many components have an eigenvalue above 1? -- for Kaiser's rule
sum(eigenvalues > 1)

# Percentage and cumulative percentage of variance
round(100 * eigenvalues / length(eigenvalues), 1)
round(100 * cumsum(eigenvalues) / length(eigenvalues), 1)

# Scree Plot and Parallel Analysis

# Scree plot, with a dashed line at eigenvalue = 1
screeplot(pca, type = "lines", npcs = 14, main = "Scree plot")
abline(h = 1, lty = 2)

# Parallel analysis for components (this may take a few seconds)
fa.parallel(items, fa = "pc")

# Activity 4 — Loadings, rotation and naming the components ----------------------------------------------------------

# Unrotated and rotated loadings

# Number of components to keep (change this if you chose a different number)
n_comp <- 4

# Unrotated solution
pca_unrot <- principal(items, nfactors = n_comp, rotate = "none")
print(pca_unrot$loadings, cutoff = 0.4)

# Varimax-rotated solution, with the items sorted by component
pca_rot <- principal(items, nfactors = n_comp, rotate = "varimax")
print(pca_rot$loadings, cutoff = 0.4, sort = TRUE)

# see all loadings to calculate Communality 
print(pca_rot$loadings, cutoff = 0) 

# Communalities: how much of each item the components explain
round(sort(pca_rot$communality), 2)

# Diagram of the rotated solution
fa.diagram(pca_rot)

# Question 7, use n_comp 3 and 5: ---------------------------------

# Number of components to keep: 3
n_comp <- 3

# Unrotated solution
pca_unrot <- principal(items, nfactors = n_comp, rotate = "none")
print(pca_unrot$loadings, cutoff = 0.4)

# Varimax-rotated solution, with the items sorted by component
pca_rot <- principal(items, nfactors = n_comp, rotate = "varimax")
print(pca_rot$loadings, cutoff = 0.4, sort = TRUE)

# Number of components to keep: 5
n_comp <- 5

# Unrotated solution
pca_unrot <- principal(items, nfactors = n_comp, rotate = "none")
print(pca_unrot$loadings, cutoff = 0.4)

# Varimax-rotated solution, with the items sorted by component
pca_rot <- principal(items, nfactors = n_comp, rotate = "varimax")
print(pca_rot$loadings, cutoff = 0.4, sort = TRUE)

#------------------------------------------------
# 3- and 5-component solutions
pca_rot3 <- principal(items, nfactors = 3, rotate = "varimax")
print(pca_rot3$loadings, cutoff = 0.4, sort = TRUE)

pca_rot5 <- principal(items, nfactors = 5, rotate = "varimax")
print(pca_rot5$loadings, cutoff = 0.4, sort = TRUE)

#------------------------------------------------

# decided to go with 3 components:

# Number of components to keep (change this if you chose a different number)
n_comp <- 3

# Unrotated solution
pca_unrot <- principal(items, nfactors = n_comp, rotate = "none")
print(pca_unrot$loadings, cutoff = 0.4)

# Varimax-rotated solution, with the items sorted by component
pca_rot <- principal(items, nfactors = n_comp, rotate = "varimax")
print(pca_rot$loadings, cutoff = 0.4, sort = TRUE)

# Communalities: how much of each item the components explain
round(sort(pca_rot$communality), 2)

# Diagram of the rotated solution
fa.diagram(pca_rot)


# Activity 5 — Using Component Scores ------------------------------------------------------------------------

# Add the component scores to the survey data
scores <- as_tibble(pca_rot$scores)
survey_scores <- bind_cols(survey, scores)

# The items are correlated, but are the scores?
round(cor(scores), 2)

# Mean component scores for satisfied and dissatisfied passengers
survey_scores %>%
  group_by(satisfaction) %>%
  summarise(n = n(), across(starts_with("RC"), mean))

# Mean component scores by travel class
survey_scores %>%
  group_by(class) %>%
  summarise(n = n(), across(starts_with("RC"), mean))

# Boxplots of each component score by satisfaction
survey_scores %>%
  pivot_longer(starts_with("RC"), names_to = "component", values_to = "score") %>%
  ggplot(aes(x = component, y = score, fill = satisfaction)) +
  geom_boxplot(outlier.shape = NA) +
  labs(x = "Component", y = "Component score", fill = "Satisfaction") +
  theme_minimal()


# Do the classes differ significantly?

# Question 9 -- Replace RC1 with the component you want to test

# One-way ANOVA: does the RC1 score differ between travel classes?
model_class <- aov(RC1 ~ class, data = survey_scores)
summary(model_class)
eta_squared(model_class)

# Which classes differ?
TukeyHSD(model_class)

# One-way ANOVA: does the RC2 score differ between travel classes?
model_class <- aov(RC2 ~ class, data = survey_scores)
summary(model_class)
eta_squared(model_class)

# Which classes differ?
TukeyHSD(model_class)

# One-way ANOVA: does the RC3 score differ between travel classes?
model_class_RC3 <- aov(RC3 ~ class, data = survey_scores)
summary(model_class_RC3)
eta_squared(model_class_RC3)

# Which classes differ?
TukeyHSD(model_class_RC3)

# Activity 6 — From PCA to Factor Analysis ------------------------------------------------------------------------

# Parallel analysis for factors (this may take a little longer)
fa.parallel(items, fa = "fa")

# Factor Analysis with an oblique (oblimin) rotation
fa_obl <- fa(items, nfactors = n_comp, rotate = "oblimin")
print(fa_obl, cut = 0.4, sort = TRUE)

# Diagram of the factor solution
fa.diagram(fa_obl)

# Compare communalities from PCA and Factor Analysis
round(cbind(PCA = pca_rot$communality, FA = fa_obl$communality), 2)

# How similar are the factors and the components? (values near 1 = very similar)
factor.congruence(fa_obl, pca_rot)



