# This script does some common sense checks on the data
# Dec 2026

# First run 'cp_observation-cleaning.R'
# Note: So far this script just inspects full_data_df. Should do this for the
# other dataframes too.

# 1. Load packages ####
library(tidyverse)
library(ggplot2)


# 2. Take a quick look at main dataframe ####
full_data_df

# There are some NAs in D1_p. This would be normal except that there are 0's in
# those rows for the other damage types. Should these NA's be 0's?

nrow(full_data_df) # 4529 rows; looks good because there should roughly be 
# between 4050 (90*15*3) and 5400 (90*15*4) observations


# 3. Check that main grouping variables make sense ####

sort(unique(full_data_df$Date)) # Looks good

unique(full_data_df$loc) # Looks good

unique(full_data_df$band) # Looks good

length(unique(full_data_df$qid)) # 90 quadrats; looks good

length(unique(full_data_df$tag_app)) # 1342 plants


# 4. Check number of observations per plant ####

full_data_df |> group_by(tag_app) |> count() |>
  ggplot(aes(x=tag_app, y=n)) + geom_point()
# Most plant IDs have 1-4 observations, which is good. But strangely a large
# number have more than 4, and some even have more than 10 obs per plant


# 5. Check number of observations and plants per quadrat ####
# Observations per quadrat
full_data_df |> group_by(qid) |> count() |> 
  ggplot(aes(x=qid, y=n)) + geom_point()
# Most quadrats have 45 observations, which is what we expect (15*3)
# Many quadrats have 60 observations; they probably had 4 visits (15*4)
# Some quadrats have 30 observations; they probably had just 10 plants (10*3)
# Some have 80 observations
# One qudrat has just under 60 observations... something strange there

# Plants per quadrat
full_data_df |> group_by(tag_app) |> summarize(
  qid = first(qid)
) |>
  group_by(qid) |> count() |>
  ggplot(aes(x=qid, y=n)) + geom_point()
# Most have 15, which is perfect
# Should double check: 2 quads have 14 plants, 1 has 13, and 1 has 11

# CHECK for those > 15
full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(qid = first(qid)) %>% 
  group_by(qid) %>% 
  count() %>% 
  filter(n>15)

# It seems we sampled 16 plants in this Q each time 
full_data_df %>% 
  filter(qid == 609) %>% 
  group_by(tag_app) %>% 
  count()

# CHECK for those < 15
full_data_df %>% 
  group_by(tag_app) %>% 
  summarise(qid = first(qid)) %>% 
  group_by(qid) %>% 
  count() %>% 
  filter(n<15)

# HR B 4
full_data_df %>% 
  filter(qid == 639) %>% 
  group_by(tag_app) %>% 
  count()

# MC B 1
full_data_df %>% 
  filter(qid == 898) %>% 
  group_by(tag_app) %>% 
  count()

# MC B 1
full_data_df %>% 
  filter(qid == 914) %>% 
  group_by(tag_app) %>% 
  count()


# 6. Examine the ranges of numeric variables ####
hist(full_data_df$el)
hist(full_data_df$el_band)
hist(full_data_df$D1_p)
hist(full_data_df$D2_p)
hist(full_data_df$D3_p)
hist(full_data_df$D6_p)
hist(full_data_df$D7_p)
hist(full_data_df$PH) # not numeric, I see at least one 'na'
hist(full_data_df$PD) # not numeric
hist(full_data_df$FlC, breaks=100)
sort(full_data_df$FlC, decreasing=TRUE) # Maybe check observation with 25 flws
hist(full_data_df$FrC) # not numeric


# 7. Does change in FlC through time make sense
full_data_df |> 
  mutate(
    band = factor(band, levels = 1:10)
  ) |>
  ggplot(aes(x=Date, y=FlC, group = tag_app)) +
  geom_point(alpha = 0.6) +
  geom_line(alpha = 0.6) +
  facet_grid(loc ~ band)
# Looks pretty good. Nothing too crazy going on.
# Maybe the one thing to check is that I see lone points without lines in the
# last sample for MC 2 and 3. Not sure what's going on there.
# Maybe it's an issue with NAs? # I'll check out the lone points by counting NAs
full_data_df |>
  filter(!is.na(FlC)) |>
  group_by(tag_app) |>
  count() |>
  filter(n == 1)

# Looks like there are 41 plants with only 1 non-NA value for FlC.
# This could just mean that those plants died after the first sampling
# But worth digging into this a little more

# Also check out number of non-NA FlC for each tag
full_data_df |>
  filter(!is.na(FlC)) |>
  count(tag_app) |>
  count(n)
# 3 tags with 5 non-NA FlC and 1 tag with 7 non-NA FlC

# Try diving down to the plant level
full_data_df |> 
  filter(tag_app %in% sample(unique(tag_app), size = 81)) |>
  ggplot(aes(x=Date, y=FlC, group = tag_app)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ tag_app)

# Check out one problematic tag: 458.464
full_data_df |>
  filter(tag_app == "458.464") |>
  select(Date, FlC)
# Ah, there are rows with duplicate dates... both real values and NAs
# Let's look at all the data for this plant:
full_data_df |>
  filter(tag_app == "458.464") |>
  arrange(Date)
# Some rows with all NA data. That's good that real data aren't spread across
# multiple rows from the same date. This suggests that the wrangling and clean
# up code may have produced duplicate rows filled with NAs.

# How widespread is this problem? How many duplicate date-tag combos?
full_data_df |>
  count(tag_app, Date) |>
  count(n)
# Most tag-date combos appear in just one row, which is good.
# But 45 date-tag combos appear twice and many others appear more times.

# 8. Does change in damage through time make sense
# total damage first
full_data_df |> 
  mutate(
    band = factor(band, levels = 1:10),
    dtot = D1_p + D2_p + D3_p + D6_p + D7_p
  ) |>
  ggplot(aes(x=Date, y=dtot, group = tag_app)) +
  geom_point(alpha = 0.6) +
  geom_line(alpha = 0.6) +
  facet_grid(loc ~ band) +
  scale_y_sqrt() # Plot y on sqrt scale to make it easier to see
# Looks good in general. A couple of things to check:
# Some orphaned points like in the FlC plot
# I see one spot in MC band 3 where a line looks like it should connect pairs of
# points, but it doesn't. All had high damage. 

# Dive down to plant scale
full_data_df |> 
  filter(tag_app %in% sample(unique(tag_app), size = 81)) |>
  mutate(
    dtot = D1_p + D2_p + D3_p + D6_p + D7_p
  ) |>
  ggplot(aes(x=Date, y=dtot, group = tag_app)) +
  geom_point() +
  geom_line() +
  facet_wrap(~ tag_app)

full_data_df |>
  filter(tag_app == "838.231") |>
  arrange(Date)

full_data_df |>
  filter(tag_app == "94.161") |>
  arrange(Date)
