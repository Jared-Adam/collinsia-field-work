full_data_df

# plot 
ggplot(tag_summary_df, aes(el, max_d.total))+
  geom_point()+
  geom_smooth(method = 'gam')

model_df <- tag_summary_df %>% 
  mutate(beta_dmg = max_d.total / 100) %>% 
  relocate(band, qid) %>% 
  filter(!is.infinite(beta_dmg))

ggplot(model_df, aes(el, beta_dmg))+
  geom_point()+
  geom_smooth(method = 'gam')
model_df %>% 
  group_by(qid) %>% 
  distinct()


# models 
#bf for multiple formulas 

# set_cmdstan_path(path = )
install_cmdstan()
# change this to location 
m1 <- brm(bf(
  beta_dmg ~ s(el) + (1|band) + (1|qid),
  phi ~ s(el) + (1|band) + (1|qid),
  zi ~ s(el) + (1|band) + (1|qid)
), 
data = model_df, family = zero_inflated_beta, 
cores = 6, chains = 6, iter = 2000, warmup = 1000,
backend = "cmdstanr", control = list(adapt_delta = 0.9))

plot(conditional_effects(m1), points = TRUE)
# predicted mean of each plant including zeros, which is why it is lower
plot(conditional_effects(m1, dpar = "mu"), points = TRUE) # of non zero values 
plot(conditional_effects(m1, dpar = "phi"))
plot(conditional_effects(m1, dpar = "zi"))
# greater prob that insects will miss plants at higher elevations 

# posterior predict?
# need to make a new df with data we want predict for 
new_df <- data.frame(
  el = c(1600, 2200, 2800),
  band = NA, 
  qid = NA
)

new_df <- new_df %>% 
  mutate(posterior_predict())