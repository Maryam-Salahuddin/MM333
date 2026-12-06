#
setwd("~/Desktop/MM333/week2")

#download packages
install.packages(c("tidyverse", "broom", "effectsize", "rstatix","car","ggplot2","qqplotr"))

install.packages(c("tidyverse", "broom", "effectsize", "rstatix", "car", "FSA"))

#import libraries
library(tidyverse)
library(broom)
library(effectsize)
library(rstatix)
library(readr)
library(car)
library(ggplot2)
library(qqplotr)

library(tidyverse)
library(broom)
library(effectsize)
library(rstatix)
library(car)
library(FSA)


#1- Import campaigns data:
campaigns <- read_csv("~/Desktop/MM333/week2/MM333_week2_campaigns.csv", show_col_types = FALSE) |>
  mutate(channel = factor(channel, levels = c("Email", "Social", "In-store")))
# channel was previously a string, we changed it to a factor 

#Import employee productivity data:
productivity <- read_csv("~/Desktop/MM333/week2/MM333_week2_productivity_paired.csv", show_col_types = FALSE)

#Inspect and validate the data:
glimpse(campaigns)
summary(campaigns)

# how many value per channel
count(campaigns, channel)

# checking for n=n() number of rows, missing values, checking for duplicates
campaigns |>
  summarise(
    n = n(),
    missing_values = sum(is.na(pick(everything()))),
    duplicated_ids = n() - n_distinct(observation_id)
  )

# repeating with the productivity dataset
glimpse(productivity)
summary(productivity)


# Filter the two groups (it is selecting either email or social)
  two_channels <- campaigns |>
  filter(channel %in% c("Email", "Social")) |>
  droplevels()
  
# descriptive statistics and visualisations for Two_channels email & social  
  two_channels |>
    group_by(channel) |>
    summarise(
      n = n(),
      mean_sales = mean(sales_revenue_gbp),
      sd_sales = sd(sales_revenue_gbp),
      median_sales = median(sales_revenue_gbp),
      .groups = "drop"
    )
  
# using boxplot for visualisations of Two_channels email & social dataset
  ggplot(two_channels, aes(x = channel, y = sales_revenue_gbp, fill = channel)) +
    geom_boxplot(alpha = 0.6, show.legend = FALSE) +
    geom_jitter(width = 0.1, alpha = 0.35, show.legend = FALSE) +
    labs(x = "Marketing channel", y = "Sales revenue (£)") +
    theme_minimal()
  
# Assumptions
  ggplot(two_channels, aes(sample = sales_revenue_gbp)) +
    stat_qq() +
    stat_qq_line() +
    facet_wrap(~ channel) +
    theme_minimal()
  
  by(two_channels$sales_revenue_gbp, two_channels$channel, shapiro.test)

# Parametric analysis for two_channels
  # t-test
  
  independent_t <- t.test(
    sales_revenue_gbp ~ channel,
    data = two_channels,
    var.equal = TRUE,
    alternative = "two.sided"
  )
  
  independent_t
  broom::tidy(independent_t)
  
# Calculate Effect Size
  effectsize::cohens_d(
    sales_revenue_gbp ~ channel,
    data = two_channels,
    pooled_sd = FALSE
  )
  
# Non-parametric sensitivity analysis, Mann-Whitney U:
  wilcox.test(
    sales_revenue_gbp ~ channel,
    data = two_channels,
    exact = FALSE,
    alternative = "two.sided"
  )
  
# Activity 4  - Inspect the paired data
  productivity |>
    mutate(change = productivity_after - productivity_before) |>
    summarise(
      n = n(),
      mean_before = mean(productivity_before),
      mean_after = mean(productivity_after),
      mean_change = mean(change),
      sd_change = sd(change),
      median_change = median(change)
    )

# plot to visualise   
  productivity |>
    pivot_longer(
      cols = c(productivity_before, productivity_after),
      names_to = "time",
      values_to = "productivity"
    ) |>
    ggplot(aes(x = time, y = productivity, group = employee_id)) +
    geom_line(alpha = 0.25) +
    geom_point(alpha = 0.5) +
    theme_minimal()
 
# paired t-test
  paired_t <- t.test(
    productivity$productivity_before,
    productivity$productivity_after,
    paired = TRUE,
    alternative = "two.sided"
  )
  
  paired_t
  broom::tidy(paired_t)
  
# Check normality of the difference scores 
  differences <- productivity |>
    mutate(change = productivity_after - productivity_before)
  
  ggplot(differences, aes(sample = change)) +
    stat_qq() +
    stat_qq_line() +
    theme_minimal()
  
  shapiro.test(differences$change)
  
# Wilcoxon signed-rank sensitivity analysis:
  wilcox.test(
    productivity$productivity_before,
    productivity$productivity_after,
    paired = TRUE,
    exact = FALSE,
   # conf.int = TRUE,
    alternative = "two.sided"
  )
  
# Activity 5.2 Descriptive plots
  campaigns |>
    group_by(channel) |>
    summarise(
      n = n(),
      mean_conversion = mean(conversion_rate),
      sd_conversion = sd(conversion_rate),
      median_conversion = median(conversion_rate),
      .groups = "drop"
    )
  
  ggplot(campaigns, aes(x = channel, y = conversion_rate, fill = channel)) +
    geom_boxplot(alpha = 0.65, show.legend = FALSE) +
    geom_jitter(width = 0.1, alpha = 0.35, show.legend = FALSE) +
    labs(x = "Marketing channel", y = "Conversion rate (%)") +
    theme_minimal()
  
  # 5.3 Assumptions
  ggplot(campaigns, aes(sample = conversion_rate)) +
    stat_qq() +
    stat_qq_line() +
    facet_wrap(~ channel) +
    theme_minimal()
  
  campaigns |>
    group_by(channel) |>
    summarise(
      variance = var(conversion_rate),
      .groups = "drop"
    )

# 5.4 Run the ANOVA
  anova_model <- aov(conversion_rate ~ channel, data = campaigns)
  summary(anova_model)
  
# Effect size
  effectsize::eta_squared(anova_model)
  
# TukeyHSD
  tukey_results <- TukeyHSD(anova_model)
  tukey_results
  plot(tukey_results)
  
# Activity 6 - descriptive statistics
  campaigns |>
    group_by(channel) |>
    summarise(
      n = n(),
      median_satisfaction = median(customer_satisfaction),
      IQR_satisfaction = IQR(customer_satisfaction),
      .groups = "drop"
    )
  
  ggplot(campaigns, aes(x = channel, y = customer_satisfaction, fill = channel)) +
    geom_boxplot(alpha = 0.65, show.legend = FALSE) +
    geom_jitter(width = 0.1, alpha = 0.25, show.legend = FALSE) +
    scale_y_continuous(breaks = 1:5) +
    labs(x = "Marketing channel", y = "Customer satisfaction rating") +
    theme_minimal()
  
# Kruskal-Wallis test
  kruskal_result <- kruskal.test(
    customer_satisfaction ~ channel,
    data = campaigns
  )
  kruskal_result
  
# Pairwise follow up
  pairwise_wilcox <- campaigns |>
    pairwise_wilcox_test(
      customer_satisfaction ~ channel,
      p.adjust.method = "holm",
      exact = FALSE
    )
  pairwise_wilcox
  
# Activity 7 - visualise
  
  ggplot(campaigns, aes(x = advertising_spend_gbp,
                        y = sales_revenue_gbp)) +
    geom_point(alpha = 0.65) +
    geom_smooth(method = "lm", se = TRUE) +
    labs(x = "Advertising spend (£)", y = "Sales revenue (£)") +
    theme_minimal()
  
  
# Pearson correlation
  pearson_result <- cor.test(
    campaigns$advertising_spend_gbp,
    campaigns$sales_revenue_gbp,
    method = "pearson"
  )
  
  pearson_result
  broom::tidy(pearson_result)
  
# Spearman's rho
  spearman_result <- cor.test(
    campaigns$advertising_spend_gbp,
    campaigns$sales_revenue_gbp,
    method = "spearman",
    exact = FALSE
  )
  
  spearman_result
  broom::tidy(spearman_result)
  
  
  
# View datasets 
  View(productivity)
  View(campaigns)
  
#  leveneTest(sales_revenue_g)
  
