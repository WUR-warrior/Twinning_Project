library(dplyr)
library(readr)
library(lubridate)

#have to have the files from the initial filtering loaded for this filtering
#also need to have the combined column from filtering  loaded for later filtering
#animals sample for GWAS
all_aks_data <- read.table("all_aks.txt", header = TRUE, sep = ",")
glimpse("all_aks.txt")
head(all_aks_data)
rm(total_parentage_results)


names(all_aks_data)[1] <- "Animal_Key"
head(all_aks_data)
filtered_trio <- read.csv("filtered_trio_parentage_results.csv", header = TRUE, stringsAsFactors = FALSE)
filtered_duplicates <- read.csv("filtered_duplicates_results.csv", header = TRUE, stringsAsFactors = FALSE)
names(filtered_duplicates)[1] <- "Animal_Key"

#filtering to make sure the random filter doesn't contain samples which were flagged as potential twins
Filtered_1.2_control <- anti_join(all_aks_data, filtered_duplicates, by = "Animal_Key")
Filtered_1.2_control <- anti_join(Filtered_1.2_control, Parentage_tripletormore_animals, by = "Animal_Key") 
Filtered_1.2_control <- anti_join(Filtered_1.2_control, Parentage_twin_animals, by = "Animal_Key")

#Thinking I should also filter out DAMs who have had a twin birth, as they may have had non twin births with other pregnancies, would skew numbers? Should this also apply to sires?
#Combined_column comes from filtering of Claudia's data, and is saved in filter_twin_genotype_data
Dam_1.2_filtered <- Filtered_1.2_control |>
  rename(DAM_ID = Animal_Key)

Dam_1.2_filtered_control <- anti_join(Dam_1.2_filtered, Combined_column, by = "DAM_ID")

Sire_1.2_filtered <- Dam_1.2_filtered_control |>
  rename(SIRE_ANML_KEY = DAM_ID)

Sire_filtered_1.2_control <- anti_join(Sire_1.2_filtered, final_data, by = "SIRE_ANML_KEY")

Sex_filtered_1.2_control <- Sire_filtered_1.2_control |>
  rename(Animal_Key = SIRE_ANML_KEY)

save(Sex_filtered_1.2_control, file = "Sex_filtered_1.2_control.RData")

#waiting on getting information back for this filter
#loading data, control

Filtered_1.2_control <- samples_1.2m %>%
  filter(RCPNT_ANML_KEY <= 0, DAM_OFFL_CD == 7)

save(Filtered_1.2_control, file = "Filtered_1.2_control.RData")

filtered_1.2m_dam_and_sire_NA_for_0 <- filtered_1.2m_dam_and_sire %>%
  mutate(SIRE_ANML_KEY = na_if(SIRE_ANML_KEY, 0))

Sire_key_filtered_1.2_control <- anti_join(filtered_1.2m_dam_and_sire_NA_for_0, final_calves_data, by = "SIRE_ANML_KEY")
Dam_key_filtered_1.2_control <- anti_join(Sire_key_filtered_1.2_control, final_calves_data, by = "DAM_ANML_KEY")

save(Dam_key_filtered_1.2_control, file = "Fully_filtered_1.2_control.RData")

#sample filter for background comparisons
#load 6 million data, samples_6m
names(samples_6m)[1] <- "Animal_Key"

Filtered_6_control <- anti_join(samples_6m, filtered_duplicates, by = "Animal_Key")
Filtered_6_control <- anti_join(Filtered_6_control, Parentage_tripletormore_animals, by = "Animal_Key") 
Filtered_6_control <- anti_join(Filtered_6_control, Parentage_twin_animals, by = "Animal_Key")

Filtered_6_control <- Filtered_6_control %>%
  filter(RCPNT_ANML_KEY <= 0, DAM_OFFL_CD == 7)

save(Filtered_6_control, file = "Partially_filtered_6_control.RData")

Dam_6_filtered <- Filtered_6_control |>
  rename(DAM_ID = Animal_Key)

Dam_6_filtered_control <- anti_join(Dam_6_filtered, Combined_column, by = "DAM_ID")

Sire_6_filtered <- Dam_6_filtered_control |>
  rename(SIRE_ANML_KEY = DAM_ID)

Sire_filtered_6_control <- anti_join(Sire_6_filtered, final_data, by = "SIRE_ANML_KEY")

Sex_6_filtered_control <- Sire_filtered_6_control |>
  rename(Animal_Key = SIRE_ANML_KEY)

save(Sex_6_filtered_control, file = "Filtered_6_control.RData")

#For both of these controls still need to filter DAM_IDs and SIRE_IDs for animals born to a DAM or a SIRE involved in a twin birth. Is this too stringent? Given the size of the database should be ok? Although looking at the number of animals with breed proportions available might be reaching the edge of filtering available?

#load filtered_6m_dam_and_sire from Claudia
#filter DAM_ID against DAM_ID and SIRE_ID against SIRE_ID for the 6m and 1.2m groups to remove other pregnancies and offspring from animals who have had twins. Is this correct, they don't have the phenotype but are related so could interfere? Given the size of the data should leave enough non twin associated animals?

filtered_6m_dam_and_sire_NA_for_0 <- filtered_6m_dam_and_sire %>%
  mutate(SIRE_ANML_KEY = na_if(SIRE_ANML_KEY, 0))

Sire_key_filtered_6_control <- anti_join(filtered_6m_dam_and_sire_NA_for_0, final_calves_data, by = "SIRE_ANML_KEY")
Dam_key_filtered_6_control <- anti_join(Sire_key_filtered_6_control, final_calves_data, by = "DAM_ANML_KEY")

save(Dam_key_filtered_6_control, file = "Fully_filtered_6_control.RData")
#lots of overlap between sires who have had a twin and sires who have birthed other offspring, to be expected due to using sires multiple times across many animals, even though ET should have been filtered. Not a huge number of births attributed to Dams who have had a twin, about 3 per animal. But also to be expected given reproductive lifespan averages
No._non_twin_having_sires <- Sire_key_filtered_6_control %>% 
  count(SIRE_ANML_KEY) %>%
  distinct(SIRE_ANML_KEY) 

No._non_twin_having_dams <- Dam_key_filtered_6_control %>% 
  count(DAM_ANML_KEY) %>%
  distinct(DAM_ANML_KEY)  

No._twin_having_sires <- final_calves_data %>% 
  count(SIRE_ANML_KEY)

No._twin_having_dams <- final_calves_data %>% 
  count(DAM_ANML_KEY)

total_twin_sire_related_offpsring<- semi_join(filtered_6m_dam_and_sire_NA_for_0, No._twin_having_sires, by = "SIRE_ANML_KEY")

total_twin_dam_related_offpsring<- semi_join(filtered_6m_dam_and_sire_NA_for_0, No._twin_having_dams, by = "DAM_ANML_KEY")

#total_twin_related_offspring = (unique from final_calves_data + total_twin_sire_related_offspring)
total_twin_related_offspring <- bind_rows(
  total_twin_sire_related_offpsring %>% select(ANML_KEY),
  total_twin_dam_related_offpsring %>% select(ANML_KEY)
)

sum_unique_twin_related_offspring <- total_twin_related_offspring %>%
  distinct(ANML_KEY) 

total_non_twin_related_offpsring <- anti_join(Non_twin_offspring, sum_unique_twin_related_offspring, by = "ANML_KEY")

save(No._twin_having_sires,  No._twin_having_dams, No._non_twin_having_sires, No._non_twin_having_dams, total_twin_dam_related_offpsring,total_twin_dam_related_offpsring,sum_unique_twin_related_offspring,total_non_twin_related_offpsring, file = "Breakdown of twin parents relationship to 6m control.RData")
#a few sires are used a lot more than others, wide range of fertility in bulls, so are heavily selected, hence low number. Also yes the likelihood of having a twin is a function of usage. Additionally distortion of breeding for replacement vs billies.
#looked into this, 0 values not treated as NA but as a category, so a lot of animals born to 0. These boys get around though, lots of bulls around 1000.
#shouldn't remove siblings and half siblings as they create the gradation of genotype to see phenotype. So i should go with the se filtered file. Note that the twin offspring/controls should be labelled as twins or not and MZ vs DZ. Former is Binary, latter can be non binary 3 option? Same way as sex 2/1/0?

#Have survival data for filtering!
cols_to_check <- c(5, 9:12)

survival_notime_filtered_twins <- combined_calf_data %>%
  rowwise() %>%
  filter(any(pick(all_of(names(combined_calf_data)[cols_to_check])) %>%
               sapply(function(x) {
                 if (is.numeric(x)) {
                   !is.na(x) && x != 0
                 } else if (is.character(x)) {
                   !is.na(x) && x != ""
                 } else {
                   FALSE
                 }
               })))

cols_to_check2 <- c(5, 10:12)

survival_onlyfate_filtered_twins <- survival_notime_filtered_twins %>%
  rowwise() %>%
  filter(all(pick(all_of(names(survival_notime_filtered_twins)[cols_to_check2])) %>%
               sapply(function(x) {
                 if (is.numeric(x)) {
                   is.na(x) || x == 0
                 } else if (is.character(x)) {
                   is.na(x) || x == ""
                 } else {
                   TRUE  # treat other types as "empty" by default
                 }
               })))


final_filtered_calves_data <- anti_join(survival_notime_filtered_twins, survival_onlyfate_filtered_twins, by = "ANML_KEY")
save(final_filtered_calves_data, survival_notime_filtered_twins, survival_onlyfate_filtered_twins, file = "Survival_filtered_twins_data.RData")

#load the older calves data to get the other appended data
intersect(names(final_filtered_calves_data), names(final_calves_data))

final_calves_data_clean <- final_calves_data %>%
  select(-SEX_CD, -CALF_BREED, -OWNR_PTPT_CD, -DAM_ANML_KEY, -DAM_BREED, -CALVING_YEAR, -CALF_CNT, -AGE_AT_CALVING, -LACT_NUM, -TOTAL_LACTS, -SIRE_ANML_KEY,-SIRE_BREED, -DAM_BRTH_YEAR)

intersect(names(final_filtered_calves_data), names(final_calves_data_clean))

final_filtered_full_calves_data <- left_join(final_filtered_calves_data, final_calves_data_clean, by = "ANML_KEY")

final_filtered_full_calves_data <- final_filtered_full_calves_data %>%
  filter(RCPNT_ANML_KEY == 0)%>%
  filter(DAM_OFFL_CD == 7)

final_filtered_full_calves_data <- final_filtered_full_calves_data %>%
  group_by(BRTH_DATE_D) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  group_by(DAM_ANML_KEY) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  group_by(HERD_AT_BIRTH) %>%
  filter(n() > 1) %>%
  ungroup()

save(final_filtered_full_calves_data, file = "final_filtered_full_calves_data.RData")

Non_overlap <- anti_join(Combined_column, combined_calf_data, by = c("Animal_Key" = "ANML_KEY"))
anti
Cohorting_keyed_1.2 <- Filtered_1.2_control %>%
  mutate(BRTH_DATE_D = ymd(BRTH_DATE_D),
         BIRTH_YEAR = year(BRTH_DATE_D),
         KEY = paste0(HERD_ID, "_", BIRTH_YEAR))

filtered_calf_data_1.2 <- calf_data_1.2m%>%
  filter(CALF_CNT < 2)

save(filtered_calf_data_1.2, file = "Filtered_1.2_control_data.RData")


