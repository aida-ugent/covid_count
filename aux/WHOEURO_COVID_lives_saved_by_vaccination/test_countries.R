library(dplyr)
deaths <- read.csv("Data/Weekly/tessy_aggregated_all_weeks_incl_new_age_sex_2023-W19.csv") %>% 
  filter(!CountryName == "Iceland")
cat("Countries after Iceland filter:", length(unique(deaths$CountryName)), "\n")
cat("First 15 countries:\n")
print(sort(unique(deaths$CountryName))[1:15])
