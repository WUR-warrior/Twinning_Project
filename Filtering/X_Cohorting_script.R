#Cohorting of samples broken down by age, herd and lactation. Potentially interesting in future, will see if they come up. If applicable might need to repeat with most up to date data.

#Filtering for final data and background data for twinning rate, in this case the Filter_IDs_of_0_animals_exclusive, needs to have downstream stuff added by Claudia. Need to extract interesting subset, read through the filtering steps I have so far to decide what is interesting to take and record. EG more than triplets? Other examples?

#might have to update/repeat this cohorting based on my final sample

#cohorting by year of birth,herd and parity
#load final_data from final data summary
library(dplyr)
library(tidyr)
library(purrr)

Keys_PTPT_YOB_ANMLKEY <- final_data %>%
  mutate(key = paste0(OWNR_PTPT_CD, "_", CALVING_YEAR,"_", DAM_ANML_KEY))

Duplicate_keys <- Keys_PTPT_YOB_ANMLKEY %>%
  group_by(key) %>%
  filter(n()>1)

Non_duplicate_keys <- anti_join(Keys_PTPT_YOB_ANMLKEY, Duplicate_keys, by = "key")

Non_duplicate_sex_births <- Non_duplicate_keys %>%
  count(SEX_CD)

save(Non_duplicate_keys, file = "PTPT_filter_fail_data.RData")

# Split the key into parts to allow filtering based on herd and year

herd_year_Duplicate_keys <- Duplicate_keys %>%
  mutate(key = str_remove(key, "_[^_]+$"))

count_herd_year_duplicate_keys <- herd_year_Duplicate_keys %>% 
  count(key)

grouped_herd_year_Duplicate_keys <- herd_year_Duplicate_keys %>%
  group_by(key) %>%
  group_split()

save(count_partial_duplicate_keys,grouped_herd_year_Duplicate_keys, file = "Number of samples cohorted by herd and year.RData")

#Trying to do cohorting based on year and lactation, should I also include herd?

lac_year_Duplicate_keys <- Duplicate_keys %>%
  mutate(key = paste0(LACT_NUM, "_", CALVING_YEAR))

count_lac_year_duplicate_keys <- lac_year_Duplicate_keys %>% 
  count(key)

grouped_lac_year_Duplicate_keys <- lac_year_Duplicate_keys %>%
  group_by(key) %>%
  group_split()

save(count_lac_year_duplicate_keys,grouped_lac_year_Duplicate_keys, file = "Number of samples cohorted by lactation number and year.RData")

#Trying to do cohorting based on year and Dam age, should I also include herd?

age_year_Duplicate_keys <- Duplicate_keys %>%
  mutate(key = paste0(AGE_AT_CALVING, "_", CALVING_YEAR))

count_age_year_duplicate_keys <- age_year_Duplicate_keys %>% 
  count(key)

grouped_age_year_Duplicate_keys <- age_year_Duplicate_keys %>%
  group_by(key) %>%
  group_split()

save(count_age_year_duplicate_keys,grouped_age_year_Duplicate_keys, file = "Number of samples cohorted by Dam age and year.RData")
save(count_age_year_duplicate_keys,count_herd_year_duplicate_keys,count_lac_year_duplicate_keys, file = "Counts of samples broken down by age, herd and lactation.RData")

