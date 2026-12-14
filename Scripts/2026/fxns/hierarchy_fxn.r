cp_hierarchy_function <- function(){

# full checks ####
  
  
full_data_df 


# qid level joining of mean, max, total, sd, and gini ####

qid_max <- full_data_df %>% 
  group_by(qid) %>% 
  mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
  summarise(max_1 = max(D1_p, na.rm= TRUE),
    max_2 = max(D2_p, na.rm= TRUE), 
    max_3 = max(D3_p, na.rm= TRUE), 
    max_6 = max(D6_p, na.rm= TRUE),
    max_7 = max(D7_p, na.rm= TRUE),
    max_total = max(total, na.rm  = TRUE),
    el = first(el))%>% 
  relocate(qid, el)

qid_mean <- full_data_df %>% 
  group_by(qid) %>% 
  summarise(mean_1 = mean(D1_p, na.rm= TRUE),
    mean_2 = mean(D2_p, na.rm= TRUE), 
    mean_3 = mean(D3_p, na.rm= TRUE), 
    mean_6 = mean(D6_p, na.rm= TRUE),
    mean_7 = mean(D7_p, na.rm= TRUE), 
    el = first(el))%>% 
  relocate(qid, el)
  
qid_sd <- full_data_df %>% 
  group_by(qid) %>% 
  summarise(sd_1 = sd(D1_p, na.rm= TRUE),
    sd_2 = sd(D2_p, na.rm= TRUE), 
    sd_3 = sd(D3_p, na.rm= TRUE), 
    sd_6 = sd(D6_p, na.rm= TRUE),
    sd_7 = sd(D7_p, na.rm= TRUE), 
    el = first(el))%>% 
  relocate(qid, el)
  
qid_gini<- full_data_df %>% 
  group_by(qid) %>% 
  summarise(gini_1 = Gini(D1_p, na.rm= TRUE),
    gini_2 = Gini(D2_p, na.rm= TRUE), 
    gini_3 = Gini(D3_p, na.rm= TRUE), 
    gini_6 = Gini(D6_p, na.rm= TRUE),
    gini_7 = Gini(D7_p, na.rm= TRUE), 
    el = first(el))%>% 
  relocate(qid, el)
  
qid_summary_df <- bind_cols(qid_max, qid_mean, qid_gini, qid_sd, .name_repair = "minimal") 
qid_summary_df <- qid_summary_df[!duplicated(names(qid_summary_df))]

  
  qid_avg_of_total <- full_data_df %>% 
  group_by(qid) %>% 
  summarise(avg_p_all_dmg = mean(c(D1_p, D2_p, D3_p, D6_p, D7_p), na.rm = TRUE),
    el = first(el),
    loc = first(loc))
  
qid_gini_of_avg <- full_data_df %>% 
  group_by(qid) %>% 
  mutate(avg_p = (D1_p + D2_p + D3_p + D6_p + D7_p)/5) %>% 
  summarise(Gini_AVG = Gini(avg_p, na.rm = TRUE),
    el = first(el),
    loc = first(loc)) 
  
qid_max_of_total <- full_data_df %>% 
  mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
  group_by(qid) %>% 
  summarise(max_of_TOTAL = max(total, na.rm = TRUE),
    el = first(el),
    loc = first(loc))
  
qid_gini_of_total <- full_data_df %>% 
  mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
  group_by(qid) %>% 
  summarise(Gini_TOTAL = Gini(total, na.rm = TRUE),
    el = first(el),
    loc = first(loc))
  

qid_total_avg_gini_df <- bind_cols(qid_avg_of_total, qid_gini_of_avg, qid_max_of_total, qid_gini_of_total, .name_repair = "minimal") 
qid_total_avg_gini_df <- qid_total_avg_gini_df[!duplicated(names(qid_total_avg_gini_df))]
qid_total_avg_gini_df <- qid_total_avg_gini_df %>% 
  relocate(qid, el, loc)
  
  
# Hierarchy dfs: TAG  ####

# plant-level dfs
  

  full_data_df %>% 
    group_by(tag_app) %>% 
    n_groups()
  
  
  
tag_max <- full_data_df %>% 
  group_by(tag_app) %>% 
  mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
  summarise(max_1 = max(D1_p, na.rm= TRUE),
    max_2 = max(D2_p, na.rm= TRUE), 
    max_3 = max(D3_p, na.rm= TRUE), 
    max_6 = max(D6_p, na.rm= TRUE),
    max_7 = max(D7_p, na.rm= TRUE),
    max_total = max(total, na.rm = TRUE), 
    el = first(el))%>% 
  relocate(tag_app, el)

tag_mean <- full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(mean_1 = mean(D1_p, na.rm= TRUE),
    mean_2 = mean(D2_p, na.rm= TRUE), 
    mean_3 = mean(D3_p, na.rm= TRUE), 
    mean_6 = mean(D6_p, na.rm= TRUE),
    mean_7 = mean(D7_p, na.rm= TRUE), 
    el = first(el))%>% 
  relocate(tag_app, el)
  
tag_sd <- full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(sd_1 = sd(D1_p, na.rm= TRUE),
    sd_2 = sd(D2_p, na.rm= TRUE), 
    sd_3 = sd(D3_p, na.rm= TRUE), 
    sd_6 = sd(D6_p, na.rm= TRUE),
    sd_7 = sd(D7_p, na.rm= TRUE), 
    el = first(el))%>% 
  relocate(tag_app, el)
  
# tag_gini<- full_data_df %>% 
#   group_by(tag_app) %>% 
#   summarise(gini_1 = Gini(D1_p, na.rm= TRUE),
#     gini_2 = Gini(D2_p, na.rm= TRUE), 
#     gini_3 = Gini(D3_p, na.rm= TRUE), 
#     gini_6 = Gini(D6_p, na.rm= TRUE),
#     gini_7 = Gini(D7_p, na.rm= TRUE), 
#     el = first(el))%>% 
#   relocate(tag_app, el)
  
tag_summary_df <- bind_cols(tag_max, tag_mean, tag_sd, .name_repair = "minimal") 
tag_summary_df <- tag_summary_df[!duplicated(names(tag_summary_df))]

  
tag_avg_of_total <- full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(avg_p_all_dmg = mean(c(D1_p, D2_p, D3_p, D6_p, D7_p), na.rm = TRUE),
    el = first(el),
    loc = first(loc)) %>%
  select(tag_app, el, loc, avg_p_all_dmg)
  
tag_gini_of_avg <- full_data_df %>% 
  group_by(tag_app) %>% 
  mutate(avg_p = (D1_p + D2_p + D3_p + D6_p + D7_p)/5) %>% 
  summarise(Gini_AVG = Gini(avg_p, na.rm = TRUE),
    el = first(el),
    loc = first(loc)) 
  
tag_max_of_total <- full_data_df %>% 
  mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
  group_by(tag_app) %>% 
  summarise(max_of_TOTAL = max(total, na.rm = TRUE),
    el = first(el),
    loc = first(loc))
  
# tag_gini_of_total <- full_data_df %>% 
#   mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
#   group_by(tag_app) %>% 
#   summarise(Gini_TOTAL = Gini(total, na.rm = TRUE),
#     el = first(el),
#     loc = first(loc))
  

tag_total_avg_gini_df <- bind_cols(tag_avg_of_total, tag_max_of_total, .name_repair = "minimal") 
tag_total_avg_gini_df <- tag_total_avg_gini_df[!duplicated(names(tag_total_avg_gini_df))]
tag_total_avg_gini_df <- tag_total_avg_gini_df %>% 
  relocate(tag_app, el, loc)
  
# pivot long ####

tag_dmg_long_gini <- full_data_df %>% 
  pivot_longer(c("D1_p", "D2_p", "D3_p", "D6_p", "D7_p"),
    names_to = "dmg_type",
    values_to = "per") %>% 
  relocate(Date, loc, band, qid, tag_app, el, dmg_type, per) %>% 
  group_by(tag_app, dmg_type) %>% 
  summarise(gini = Gini(per, na.rm = TRUE), 
    el = first(el),
    qid = first(qid))
  
  
qid_dmg_long_gini <- full_data_df %>% 
  pivot_longer(c("D1_p", "D2_p", "D3_p", "D6_p", "D7_p"),
    names_to = "dmg_type",
    values_to = "per") %>% 
  relocate(Date, loc, band, qid, rep, el, dmg_type, per) %>% 
  select(1:8) %>% 
  group_by(qid, dmg_type) %>% 
  summarise(gini = Gini(per, na.rm = TRUE), 
    el = first(el))
  
# QID fruit and flowers ####

qid_fitness_fecundity <-  full_data_df %>% 
  relocate(FrC, FlC, .after = el_band) %>% 
  group_by(qid) %>%
  mutate(total_Fr = sum(FrC, na.rm = TRUE),
    total_Fl = sum(FlC, na.rm = TRUE)) %>% 
  summarise(max_Fr = max(FrC, na.rm = TRUE), 
    max_Fl = max(FlC, na.rm = TRUE),
    max_Fr_total = max(total_Fr, na.rm = TRUE),
    max_Fl_total = max(total_Fl, na.rm = TRUE),
    max_PH = max(PH, na.rm = TRUE),
    max_PD = max(PD, na.rm = TRUE),
    mean_PH = mean(PH, na.rm = TRUE), 
    mean_PD = mean(PD, na.rm = TRUE), 
    el = first(el)) %>% 
  relocate(qid, el)


# TAG fruit and flowers ####
tag_fitness_fecundity <- full_data_df %>% 
  relocate(FrC, FlC, .after = el_band) %>% 
  group_by(tag_app) %>%
  mutate(total_Fr = sum(FrC, na.rm = TRUE),
    total_Fl = sum(FlC, na.rm = TRUE)) %>% 
  summarise(max_Fr = max(FrC, na.rm = TRUE), 
    max_Fl = max(FlC, na.rm = TRUE),
    max_Fr_total = max(total_Fr, na.rm = TRUE),
    max_Fl_total = max(total_Fl, na.rm = TRUE),
    max_PH = max(PH, na.rm = TRUE),
    max_PD = max(PD, na.rm = TRUE),
    mean_PH = mean(PH, na.rm = TRUE), 
    mean_PD = mean(PD, na.rm = TRUE), 
    el = first(el)) %>% 
  relocate(tag_app, el)
  



return(list(
  tag_summary_df = tag_summary_df,
  qid_summary_df = qid_summary_df,
  tag_dmg_long_gini = tag_dmg_long_gini,
  qid_dmg_long_gini = qid_dmg_long_gini,
  tag_total_avg_gini_df = tag_total_avg_gini_df,
  qid_total_avg_gini_df = qid_total_avg_gini_df,
  qid_fitness_fecundity = qid_fitness_fecundity,
  tag_fitness_fecundity = tag_fitness_fecundity))

}