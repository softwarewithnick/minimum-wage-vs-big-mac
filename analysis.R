library(dplyr)
library(fuzzyjoin)
library(ggplot2)

# read in/clean data
df1 = read.csv("data/big-mac-historical-source-data.csv")
df1_usa = df1 %>%
  filter(name == "United States") %>%
  select(name, local_price, date) %>%
  mutate(date = as.Date(date))

df2 = read.csv("data/big-mac-source-data-v2.csv")
df2_usa = df2 %>%
  filter(name == "United States") %>%
  select(name, local_price, date) %>%
  mutate(date = as.Date(date))

df_comb = bind_rows(df1_usa, df2_usa)

min_wage =  read.csv("data/FEDMINNFRWG.csv") %>%
  mutate(observation_date = as.Date(observation_date))

str(df_comb)
str(min_wage)

# Join by nearest date (absolute difference)
df_merged <- difference_inner_join(
  df_comb,
  min_wage,
  by = join_by("date" == "observation_date"),
  max_dist = Inf,
  distance_col = "date_diff"
) %>%
  group_by(date) %>%
  slice_min(date_diff, with_ties = FALSE) %>%
  ungroup() %>%
  select(name, local_price, FEDMINNFRWG, date) %>%
  mutate(bigmac_per_min_wage = FEDMINNFRWG / local_price)

# plot
ggplot(df_merged, aes(x = date, y = bigmac_per_min_wage)) + geom_line() +
  geom_smooth(method = 'lm', se = FALSE)

  