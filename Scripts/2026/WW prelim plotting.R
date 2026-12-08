# WW preliminary plotting
# Dec 2026

# First run 'cp_observation-cleaning.R'

# 1. Load packages ####
library(tidyverse)
library(ggplot2)
library(brms)


# 2. Plot max values by elevation ####
max_value_df |>
  #filter(!is.infinite(max_p)) |>
  #filter(max_p <= 100) |>
  ggplot(aes(x=el, y = max_p, color=loc)) +
  geom_point(alpha=0.6) +
  geom_smooth(method='gam')

# One point way over 100%
# Lots of points have -Infinity

