library(tidyverse)
library(mice)

# Add missingness to data
iris_missing <- iris %>%
  select(Petal.Length, Petal.Width, Species) %>%
  mutate(Species = as.character(Species)) %>%
  mutate(across(everything(), ~ ifelse(runif(length(.)) < 0.5, NA, .))) %>%
  mutate(Species = as.factor(Species))

# Multiply imputing data
iris_mice <- mice(iris_missing)

# This grabs just one of the MI datasets
iris_ce <- complete(iris_mice)

# Compare results

summary(lm(Petal.Length ~ Petal.Width + Species, data=iris_missing))
summary(lm(Petal.Length ~ Petal.Width + Species, data=iris_ce))
summary(lm(Petal.Length ~ Petal.Width + Species, data=iris))

# Results for MICE with the extra steps
iris_mice_fit <- with(iris_mice, lm(Petal.Length ~ Petal.Width + Species))
summary(pool(iris_mice_fit))
