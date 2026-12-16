cp_hierarchy_function <- function(){

# full checks ####
  
  
full_data_df 


# qid level joining of mean, max, total, sd, and gini ####

qid_max <- full_data_df %>% 
  group_by(qid) %>% 
  mutate(total = D1_p + D2_p + D3_p + D6_p + D7_p) %>% 
  summarise(max_d1 = max(D1_p, na.rm= TRUE),
    max_d2 = max(D2_p, na.rm= TRUE), 
    max_d3 = max(D3_p, na.rm= TRUE), 
    max_d6 = max(D6_p, na.rm= TRUE),
    max_d7 = max(D7_p, na.rm= TRUE),
    max_d.total = max(total, na.rm  = TRUE),
    el = first(el),
    loc = first(loc))%>% 
  relocate(loc, qid, el)

qid_mean <- full_data_df %>% 
  group_by(qid) %>% 
  summarise(mean_d1 = mean(D1_p, na.rm= TRUE),
    mean_d2 = mean(D2_p, na.rm= TRUE), 
    mean_d3 = mean(D3_p, na.rm= TRUE), 
    mean_d6 = mean(D6_p, na.rm= TRUE),
    mean_d7 = mean(D7_p, na.rm= TRUE), 
    el = first(el),
    loc = first(loc))%>% 
  relocate(loc, qid, el)
  
qid_sd <- full_data_df %>% 
  group_by(qid) %>% 
  summarise(sd_d1 = sd(D1_p, na.rm= TRUE),
    sd_d2 = sd(D2_p, na.rm= TRUE), 
    sd_d3 = sd(D3_p, na.rm= TRUE), 
    sd_d6 = sd(D6_p, na.rm= TRUE),
    sd_d7 = sd(D7_p, na.rm= TRUE), 
    el = first(el),
    loc = first(loc))%>% 
  relocate(loc, qid, el)
  
qid_gini<- full_data_df %>% 
  group_by(qid) %>% 
  summarise(gini_d1 = Gini(D1_p, na.rm= TRUE),
    gini_d2 = Gini(D2_p, na.rm= TRUE), 
    gini_d3 = Gini(D3_p, na.rm= TRUE), 
    gini_d6 = Gini(D6_p, na.rm= TRUE),
    gini_d7 = Gini(D7_p, na.rm= TRUE), 
    el = first(el),
    loc = first(loc))%>% 
  relocate(loc, qid, el)
  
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
  
  
qid_total_avg_gini_df <- bind_cols(qid_avg_of_total, qid_gini_of_avg, qid_max_of_total,qid_gini_of_total ,.name_repair = "minimal") 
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
  summarise(max_d1 = max(D1_p, na.rm= TRUE),
    max_d2 = max(D2_p, na.rm= TRUE), 
    max_d3 = max(D3_p, na.rm= TRUE), 
    max_d6 = max(D6_p, na.rm= TRUE),
    max_d7 = max(D7_p, na.rm= TRUE),
    max_d.total = max(total, na.rm = TRUE), 
    el = first(el),
    loc = first(loc), 
    band = first(band), 
    qid = first(qid))%>% 
  relocate(loc, tag_app, el)

#   tag_max %>% 
#     filter(if_any(c(max_d1, max_d2, max_d3, max_d6, max_d7), is.infinite)) %>% 
#     print(n = Inf)

# full_data_df %>% 
#   filter(tag_app == '416.416')

# full_data_df %>% 
#   filter(qid == '416') %>% 
#   print(n = Inf)

# full_data_df %>% 
#   filter(qid == '416') %>%
#   mutate(tag_app = case_when(tag_app == "416.472" & is.na(D1_p) ~ "416.416",
#     tag_app == "416.416" & Date == "2026-06-09" & D1_p == 472 ~ "416.472", 
#   .default = tag_app)) %>% 
#   mutate(D1_p = case_when(tag_app == "416.472" & Date == "2026-06-09" ~ 21,
#     .default = D1_p)) %>% 
#   mutate(Dn1 = case_when(tag_app == "416.472" & Date == "2006-06-09" ~ 123, 
#     .default = Dn1)) %>% 
#   print(n = Inf)

# full_data_df %>%
#   group_by(tag_app) %>%
#   summarise(
#     max_val = if (all(is.na(D1_p))) NA_real_ else max(D1_p, na.rm = TRUE)
#   ) %>% 
#   filter(is.infinite(max_val))
  



tag_mean <- full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(mean_d1 = mean(D1_p, na.rm= TRUE),
    mean_d2 = mean(D2_p, na.rm= TRUE), 
    mean_d3 = mean(D3_p, na.rm= TRUE), 
    mean_d6 = mean(D6_p, na.rm= TRUE),
    mean_d7 = mean(D7_p, na.rm= TRUE), 
    el = first(el),
    loc = first(loc), 
    band = first(band), 
    qid = first(qid))%>% 
  relocate(loc, tag_app, el)
  
tag_sd <- full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(sd_d1 = sd(D1_p, na.rm= TRUE),
    sd_d2 = sd(D2_p, na.rm= TRUE), 
    sd_d3 = sd(D3_p, na.rm= TRUE), 
    sd_d6 = sd(D6_p, na.rm= TRUE),
    sd_d7 = sd(D7_p, na.rm= TRUE), 
    el = first(el),
    loc = first(loc), 
    band = first(band), 
    qid = first(qid))%>% 
  relocate(loc, tag_app, el)
  
# tag_gini<- full_data_df %>% 
#   group_by(tag_app) %>% 
#   summarise(gini_1 = Gini(D1_p, na.rm= TRUE),
#     gini_2 = Gini(D2_p, na.rm= TRUE), 
#     gini_3 = Gini(D3_p, na.rm= TRUE), 
#     gini_6 = Gini(D6_p, na.rm= TRUE),
#     gini_7 = Gini(D7_p, na.rm= TRUE), 
#     el = first(el))%>% 
#   relocate(tag_app, el)
  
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
    mean_Fr = mean(FrC, na.rm = TRUE),
    mean_Fl = mean(FlC, na.rm = TRUE),
    mean_PH = mean(PH, na.rm = TRUE), 
    mean_PD = mean(PD, na.rm = TRUE), 
    el = first(el),
    loc = first(loc)) %>% 
  relocate(loc, qid, el)
  
qid_summary_df <- bind_cols(qid_fitness_fecundity, qid_max, qid_mean, qid_gini, qid_sd, .name_repair = "minimal") 
qid_summary_df <- qid_summary_df[!duplicated(names(qid_summary_df))]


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
    mean_Fr = mean(FrC, na.rm = TRUE), 
    mean_Fl = mean(FlC, na.rm = TRUE),
    max_PH = max(PH, na.rm = TRUE),
    max_PD = max(PD, na.rm = TRUE),
    mean_PH = mean(PH, na.rm = TRUE), 
    mean_PD = mean(PD, na.rm = TRUE), 
    el = first(el),
    loc = first(loc), 
    band = first(band), 
    qid = first(qid)) %>% 
  relocate(loc, tag_app, el, band, qid)
  
tag_summary_df <- bind_cols(tag_fitness_fecundity, tag_max, tag_mean, tag_sd, .name_repair = "minimal") 
tag_summary_df <- tag_summary_df[!duplicated(names(tag_summary_df))]

max(tag_fitness_fecundity$max_Fr)
full_data_df %>% 
  slice_max(FrC, n = 5)



  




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