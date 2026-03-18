library(tidyverse)

# import data
aoc_fec <- read_csv("schedule_a-2026-03-17T13_14_58.csv")

str(aoc_fec)

# top ten contributors
top_donors <- aoc_fec %>% 
  group_by(contributor_name) %>% 
  summarize(total_contributions = sum(contribution_receipt_amount, na.rm=TRUE)) %>% 
  arrange(desc(total_contributions))

head(top_donors, 20)
# some of these exceed the individual limit of $3500/election, looks like they got refunds

aoc_data_small <- aoc_fec %>% 
  select(contributor_name, contributor_employer, contributor_occupation, contributor_city,contributor_state, contributor_aggregate_ytd) %>% 
  mutate(contributor_zip = substr(aoc_fec$contributor_zip,1,5))

aggregated_contribs <- aoc_data_small %>% 
  group_by(contributor_name) %>% 
  summarize(aggregate_donations = max(contributor_aggregate_ytd,na.rm=TRUE), .groups="drop") %>% 
  arrange(desc(aggregate_donations))# i think using aggregates like this is the best way to avoid contribs over the max


head(aggregated_contribs,20) # there are still some over the limit but less, looks like they got refunds


highest_cities <- aggregated_contribs %>% 
  group_by(city = paste(contributor_city, contributor_state, sep=", ")) %>% 
  summarize(total_donations = sum(aggregate_donations)) %>% 
  arrange(desc(total_donations))

write_csv(highest_cities, "aoc_contrib_highest_cities.csv")

highest_states <- aggregated_contribs %>% 
  group_by(contributor_state) %>% 
  summarize(total_donations = sum(aggregate_donations)) %>% 
  arrange(desc(total_donations))

write_csv(highest_states, "aoc_contrib_highest_states.csv")

highest_zips <- aggregated_contribs %>% 
  group_by(zip = paste0(contributor_city,", ",contributor_state," ",zip)) %>%
  summarize(total_donations = sum(aggregate_donations)) %>% 
  arrange(desc(total_donations))

highest_zips <- head(highest_zips, 100)

write_csv(highest_zips, "aoc_contrib_highest_zips.csv")

# how many people
num_of_donors <- n_distinct(aoc_fec$contributor_name)

# how many times per person
num_contribs <- aoc_fec %>% 
  count(contributor_name)

# average number of donations per person
mean(num_contribs$n)
# same as
nrow(aoc_fec)/num_of_donors

# median and average donations
central_tendencies <- aggregated_contribs %>% 
  summarize(mean = mean(aggregate_donations),
         median = median(aggregate_donations))
central_tendencies
