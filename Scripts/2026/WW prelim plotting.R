# WW preliminary plotting
# Dec 2026

# First run 'cp_observation-cleaning.R'

# 1. Load packages ####
library(tidyverse)
library(ggplot2)


# 2. Plot max values by elevation ####
ggplot(data= max_value_df, aes(x=el, y = max_p)) +
  geom_point()

# One point way over 100%
# Lots of points have -Infinity


