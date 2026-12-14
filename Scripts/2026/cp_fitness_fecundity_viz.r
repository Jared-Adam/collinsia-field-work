qid_fitness_fecundity 
tag_fitness_fecundity 
full_data_df
tag_summary_df
qid_summary_df

# qid viz 

ggplot(qid_fitness_fecundity, aes(el , max_Fr_total))+
  geom_point(size = 4, aes(color = loc))+
  geom_smooth(method = 'gam')

ggplot(qid_fitness_fecundity, aes(max_PH , max_Fr_total))+
  geom_point(size = 4, aes(color = loc))+
  geom_smooth(method = 'gam')

ggplot(qid_fitness_fecundity, aes(el , max_Fr_total))+
  geom_point(size = 4, aes(color = loc))+
  geom_smooth(method = 'gam')

ggplot(qid_summary_df, aes(max_d.total, max_Fr_total))+
  geom_point(aes(color = el))+
  geom_smooth(method = 'gam')



ggplot(tag_fitness_fecundity, aes(el , max_Fr_total))+
  geom_point(size = 4, aes(color = loc))+
  geom_smooth(method = 'gam')
