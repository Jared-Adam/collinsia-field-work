# packages ####
library(here)
library(tidyverse)
library(ggridges)
library(DescTools)

# call in data via fxn ####

source(here("Scripts/2026/fxns", "cp_cleaning_fxn.R"))
dfs <- cp_clean_function()

max_value_df <- dfs$max_value_df
e_df <- dfs$e_df
full_data_df <- dfs$full_data_df
final_cp <- dfs$final_cp
tag_summary_df <- dfs$tag_summary_df
qid_summary_df <- dfs$qid_summary_df
tag_total_avg_gini_df <- dfs$tag_total_avg_gini_df
tag_dmg_long_gini <- dfs$tag_dmg_long_gini
qid_dmg_long_gini <- dfs$qid_dmg_long_gini
qid_total_avg_gini_df <- dfs$qid_total_avg_gini_df
# add new dfs








  