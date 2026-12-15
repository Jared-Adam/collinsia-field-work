# packages ####
library(here)
library(tidyverse)
library(ggridges)
library(DescTools)

# call in data via fxn ####

source(here("Scripts/2026/fxns", "cp_cleaning_fxn.R"))
dfs <- cp_clean_function()

e_df <- dfs$e_df
full_data_df <- dfs$full_data_df
final_cp <- dfs$final_cp


source(here("Scripts/2026/fxns", "hierarchy_fxn.r"))
h_dfs <- cp_hierarchy_function()

tag_summary_df <- h_dfs$tag_summary_df
qid_summary_df <- h_dfs$qid_summary_df
tag_total_avg_gini_df <- h_dfs$tag_total_avg_gini_df
tag_dmg_long_gini <- h_dfs$tag_dmg_long_gini
qid_dmg_long_gini <- h_dfs$qid_dmg_long_gini
qid_total_avg_gini_df <- h_dfs$qid_total_avg_gini_df
qid_fitness_fecundity <- h_dfs$qid_fitness_fecundity
tag_fitness_fecundity <- h_dfs$tag_fitness_fecundity








  