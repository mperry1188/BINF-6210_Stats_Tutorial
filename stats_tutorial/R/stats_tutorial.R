#  Packages used -----
library(tidyverse)
conflicted::conflicts_prefer(dplyr::filter())
library(viridis)
# + scale_color/fill_viridis_c/d()
theme_set(theme_light())
library(ape)
library(Biostrings)

# Reading in data -----

df_trich_spir = read_csv("../data/2026-10-26_t_spiralis.csv")

## Preliminary Functions -----

#creating a df with qry_width as only variable
df_qry_width = df_trich_spir |> 
  select(qry_width)

mean(df_qry_width$qry_width)
median(df_qry_width$qry_width)

#what does a larger mean than median indicate about the data?

hist(df_qry_width$qry_width)

sd(df_qry_width$qry_width)
var(df_qry_width$qry_width)

#what is another way to obtain either the sd or var when you already have one of them?

sd(df_qry_width$qry_width)^2
sqrt(var(df_qry_width$qry_width))

#a look at the overall structure of the data

hist(df_qry_width$qry_width)
hist(log(df_qry_width$qry_width))

boxplot(df_trich_spir$qry_width ~ df_trich_spir$matching_class)

df_trich_spir |> 
  filter(matching_class == "LTR/Gypsy") |>
  select(qry_width) |> 
  summary()

#mean much greater than median, indicating extreme values

## Distribution -----

#our data isn't necessarily normal, so let's generate normal data:
set.seed(123)
norm_data = rnorm(n = 1000, mean = 0, sd = 1)

#a look at the density:

hist(norm_data, probability = TRUE)
curve(dnorm(x, mean = 0, sd = 1), add = TRUE, col = "red", lwd = 3)

#can generate data of other distributions too:

pois_data = rpois(n = 1000, lambda = 1)
bin_data = rbinom(n = 1000, prob = 0.5, size = 3)
unif_data = runif(n = 1000, min = 0, max = 1)

plot(unif_data)
hist(unif_data)

## Inference -----

#Hypothesis testing:

#making a df with only qry_width and two specific matching classes

df_ltr = df_trich_spir |> 
  select(matching_class, qry_width) |> 
  filter(matching_class %in% c("LTR/Gypsy", "LTR/Pao"))

#null hypothesis H_0: mean_gypsy = mean_pao
#alternative hypothesis H_A: mean_gypsy != mean_pao

t.test(df_ltr$qry_width~df_ltr$matching_class)
t_test_result = t.test(df_ltr$qry_width~df_ltr$matching_class)
t_test_result$p.value

2 * pt(-abs(t_test_result$statistic),
       df = t_test_result$parameter)

#using t distribution since we are estimating the sd, hence pt instead of pnorm

#correlation:

plot(df_trich_spir$qry_width, df_trich_spir$perc_div)
cor(df_trich_spir$qry_width, df_trich_spir$perc_div)

## Modelling -----

#linear models:

qry_lm = lm(df_trich_spir$qry_width~df_trich_spir$perc_div)
summary(qry_lm)

plot(df_trich_spir$qry_width, df_trich_spir$perc_div)
abline(qry_lm, col = "red", lwd = 2)

#linear model used as the equation of the red line of best fit

#linear model with a categorical variable:

qry_lm_2 = lm(df_trich_spir$qry_width~df_trich_spir$matching_class)
summary(qry_lm_2)

#multiple linear regression (multiple explanatory variables)

qry_lm_3 = lm(qry_width~perc_div+perc_insert+perc_del, data = df_trich_spir)
summary(qry_lm_3)

#residual plots to test normality and linearity

par(mfrow = c(2, 2))

plot(qry_lm)

#par(mfrow = c(#, #)) displays multiple plots at once

#standard Gaussian regression

glm(qry_width ~ perc_div, family = gaussian(link = "identity"), data = df_trich_spir)

#can specify which distribution with the family variable (ex binomial for logistic regression)

#Anova:

qry_anova = aov(qry_lm_3)
summary(qry_anova)

#null hypothesis that all population means are the same, alt hypothesis that at least one different


