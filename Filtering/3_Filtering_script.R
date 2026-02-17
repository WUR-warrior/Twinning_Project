library(dplyr)
library(readr)
library(data.table)
library(purrr)
library(tidyr)

#filtering based on there not being a recipient animal (AKA ET), birth dates the same as each other, both the calves born to the same DAM (Potential twins have been matched via sire official code and that this dam is shared by the two calves), Calf count filters, adding further filters later on for Living if statement structure. Herd data + year + Animal_key key useful not for filtering but for later cohorting. Might have to add filters to the final data section, depends how Claudia structures it.

#Load twins_genotype_data
filtered_dup_triplets_data <- dup_more_than_twins_data %>%
  filter(
    RCPNT_ANML_KEY_ORIG <= 0,
    BRTH_DATE_D_ORIG == BRTH_DATE_D_DUP,
    CALF_BORN_TO_DAM_ORIG,
    CALF_BORN_TO_DAM_DUP,
    DAM_OFFL_CD_ORIG == 7,
    DAM_OFFL_CD_DUP == 7,
    DAM_ANML_KEY_ORIG == DAM_ANML_KEY_DUP,
    CALF_CNT_ORIG <= 3,
    CALF_CNT_ORIG > 2
  )

filtered_dup_more_than_twins_data <- dup_more_than_twins_data %>%
  filter(
    RCPNT_ANML_KEY_ORIG <= 0,
    BRTH_DATE_D_ORIG == BRTH_DATE_D_DUP,
    CALF_BORN_TO_DAM_ORIG,
    CALF_BORN_TO_DAM_DUP,
    DAM_OFFL_CD_ORIG == 7,
    DAM_OFFL_CD_DUP == 7,
    DAM_ANML_KEY_ORIG == DAM_ANML_KEY_DUP,
    CALF_CNT_ORIG > 2
  )

filtered_dup_other_yr_data <- dup_other_yr_data %>%
  filter(
    RCPNT_ANML_KEY_ORIG <= 0,
    #BRTH_DATE_D_ORIG == BRTH_DATE_D_DUP,
    CALF_BORN_TO_DAM_ORIG,
    CALF_BORN_TO_DAM_DUP,
    DAM_OFFL_CD_ORIG == 7,
    DAM_OFFL_CD_DUP == 7,
    CALF_CNT_ORIG < 4,
    DAM_ANML_KEY_ORIG == DAM_ANML_KEY_DUP
  )
#relaxed match birthdate to save these animals to look at later, not sure why these matches would show up in quite disparate years? Frozen embryos?

filtered_dup_same_yr_diff_dam_data <- dup_same_yr_diff_dam_data %>%
  filter(
    RCPNT_ANML_KEY_ORIG <= 0,
    BRTH_DATE_D_ORIG == BRTH_DATE_D_DUP,
    CALF_BORN_TO_DAM_ORIG,
    CALF_BORN_TO_DAM_DUP,
    DAM_OFFL_CD_ORIG == 7,
    DAM_OFFL_CD_DUP == 7,
    CALF_CNT_ORIG < 4,
    DAM_ANML_KEY_ORIG == DAM_ANML_KEY_DUP
  )
#returns a couple of legit values, which are included in the same year same sex, so not an issue. Odd that they're in there at all...

filtered_dup_same_yr_diff_sex_data <- dup_same_yr_diff_sex_data %>%
  filter(
    RCPNT_ANML_KEY_ORIG <= 0,
    BRTH_DATE_D_ORIG == BRTH_DATE_D_DUP,
    CALF_BORN_TO_DAM_ORIG,
    CALF_BORN_TO_DAM_DUP,
    DAM_OFFL_CD_ORIG == 7,
    DAM_OFFL_CD_DUP == 7,
    CALF_CNT_ORIG < 4,
    DAM_ANML_KEY_ORIG == DAM_ANML_KEY_DUP
  )
#interesting subset to look at later, but currently exclude

filtered_dup_same_yr_sex_data <- dup_same_yr_sex_data %>%
  filter(
    RCPNT_ANML_KEY_ORIG <= 0,
    BRTH_DATE_D_ORIG == BRTH_DATE_D_DUP,
    CALF_BORN_TO_DAM_ORIG,
    CALF_BORN_TO_DAM_DUP,
    DAM_OFFL_CD_ORIG == 7,
    DAM_OFFL_CD_DUP == 7,
    CALF_CNT_ORIG < 4,
    DAM_ANML_KEY_ORIG == DAM_ANML_KEY_DUP
  )

#for the other_year, when I do include a date filter takes them all out, so none born around end of year. Without this filter only cuts half, but can be decades in between

#Update the following to have a section including duplicates first to see the overlap, then filter to be non-dup to say DZ rather than MZ

filtered_par_twin_data <- par_twin_data %>%
  filter(
    RCPNT_ANML_KEY <= 0,
    `2_NB_ANML_KEY`>= 0,
    DAM_OFFL_CD == 7,
    CALF_CNT < 3,
    CALF_BORN_TO_DAM
  )

filtered_par_twin_nondup_data <- filtered_par_twin_data %>%
  anti_join(filtered_dup_same_yr_sex_data,by = c("ANML_KEY" = "ANML_KEY_ORIG"))

#seems to overlap well but not completely? Circa 200 not included?

duplicates_not_present_in_parentage <- filtered_dup_same_yr_sex_data %>%
  anti_join(filtered_par_twin_data,by = c("ANML_KEY_ORIG" = "ANML_KEY"))

#those not included are mostly triplets, explain why they're not matching but indicates a failure in filtering earlier on to remove these triplets

checking_triples_weird_duplicates <- duplicates_not_present_in_parentage %>%
  left_join(filtered_par_triple_data,by = c("ANML_KEY_ORIG" = "ANML_KEY"))

#triplets appear to all have been included in the parentage filtering, so not a major concern, maybe a few odd duplicates lost

filtered_par_triple_data <- par_triple_data %>%
  filter(
    RCPNT_ANML_KEY <= 0,
    `3_NB_ANML_KEY`> 0,
    `2_NB_ANML_KEY`> 0,
    `1_NB_ANML_KEY`> 0,
    DAM_OFFL_CD == 7,
    CALF_BORN_TO_DAM,
    CALF_CNT <= 3,
    CALF_CNT > 2
  )

filtered_par_triple_nondup_data <- filtered_par_triple_data %>%
  anti_join(filtered_dup_more_than_twins_data,by = c("ANML_KEY" = "ANML_KEY_ORIG"))

#while this doesn't remove 70 samples as suggested by the number of dup more than twins samples there are deliberately multiple returns for each triplet there for later filtering, so not so bad.

filtered_par_multiples_data <- par_triple_data %>%
  filter(
    RCPNT_ANML_KEY <= 0,
    `3_NB_ANML_KEY`> 0,
    `2_NB_ANML_KEY`> 0,
    `1_NB_ANML_KEY`> 0,
    DAM_OFFL_CD == 7,
    CALF_BORN_TO_DAM,
    CALF_CNT > 3
  )
#interesting to hold onto these higher multiples to look at later

#setting up list of animals involved in twinning after further filtering based on Claudia's information
Columns_1 <- filtered_dup_triplets_data[c(1:3,6,10:17)]%>%
  mutate(Twinning_type = "MZ") %>%
  mutate(Offspring_number = 3) %>%
  distinct(ANML_KEY_ORIG, .keep_all = TRUE) %>%
  rename(DAM_ID = DAM_ANML_KEY_ORIG)%>%
  rename(CALVING_DATE = BRTH_DATE_D_ORIG)%>%
  rename(CALVING_YEAR = CALVING_YEAR_ORIG)
Columns_2 <- filtered_dup_other_yr_data[c(1:3,6,10:17)]%>%
  mutate(Twinning_type = "MZ")%>%
  mutate(Offspring_number = 2)%>%
  distinct(ANML_KEY_ORIG, .keep_all = TRUE) %>%
  rename(DAM_ID = DAM_ANML_KEY_ORIG)%>%
  rename(CALVING_DATE = BRTH_DATE_D_ORIG)%>%
  rename(CALVING_YEAR = CALVING_YEAR_ORIG)
Columns_3 <- filtered_dup_same_yr_diff_dam_data[c(1:3,6,10:17)]%>%
  mutate(Twinning_type = "MZ")%>%
  mutate(Offspring_number = 2)%>%
  distinct(ANML_KEY_ORIG, .keep_all = TRUE) %>%
  rename(DAM_ID = DAM_ANML_KEY_ORIG)%>%
  rename(CALVING_DATE = BRTH_DATE_D_ORIG)%>%
  rename(CALVING_YEAR = CALVING_YEAR_ORIG)
Columns_4 <- filtered_dup_same_yr_diff_sex_data[c(1:3,6,10:17)]%>%
  mutate(Twinning_type = "MZ")%>%
  mutate(Offspring_number = 2)%>%
  distinct(ANML_KEY_ORIG, .keep_all = TRUE) %>%
  rename(DAM_ID = DAM_ANML_KEY_ORIG)%>%
  rename(CALVING_DATE = BRTH_DATE_D_ORIG)%>%
  rename(CALVING_YEAR = CALVING_YEAR_ORIG)
Columns_5 <- filtered_dup_same_yr_sex_data[c(1:3,6,10:17)]%>%
  mutate(Twinning_type = "MZ")%>%
  mutate(Offspring_number = 2)%>%
  distinct(ANML_KEY_ORIG, .keep_all = TRUE) %>%
  rename(DAM_ID = DAM_ANML_KEY_ORIG)%>%
  rename(CALVING_DATE = BRTH_DATE_D_ORIG)%>%
  rename(CALVING_YEAR = CALVING_YEAR_ORIG)
Columns_6 <- filtered_par_twin_nondup_data[c(1:3,6,9:17)]%>%
  mutate(Twinning_type = "DZ")%>%
  rename( Offsrping_number = CALF_CNT )%>%
  rename(DAM_ID = DAM_ANML_KEY)%>%
  rename(CALVING_DATE = BRTH_DATE_D)
Columns_7 <- filtered_par_triple_nondup_data[c(1:3,6,10:17)]%>%
  mutate(Twinning_type = "DZ")%>%
  mutate(Offspring_number = 3)%>%
  rename(DAM_ID = DAM_ANML_KEY)%>%
  rename(CALVING_DATE = BRTH_DATE_D)

Selected_columns <- bind_rows(
  Columns_1,
  Columns_2,
  Columns_3,
  Columns_4,
  Columns_5,
  Columns_6,
  Columns_7
)

Duplicate_filtered_columns <-  bind_rows(
  Columns_1,
  Columns_2,
  Columns_3,
  Columns_4,
  Columns_5
)

Duplicates_surviving_filtering <- Duplicate_filtered_columns %>%
  pivot_longer(cols = -c(Twinning_type, Offspring_number, DAM_ID,CALVING_DATE,CALVING_YEAR), values_to = "Animal_Key") %>%
  distinct(Animal_Key, .keep_all = TRUE) %>%   
  select(Animal_Key, Offspring_number, Twinning_type, DAM_ID, CALVING_DATE,CALVING_YEAR)

#Non_parentage_duplicates_surviving_filtering <- anti_join(Duplicates_surviving_filtering, Parentage_duplicate_overlap, by = "Animal_Key")

#Vast majority of the samples present in my duplicates aka monozygotic appear to be those those present in the parentage overlap, which is encouraging as it is expected true twins would show up in both. Perhaps a large number of the filtered out duplicates were ET or incorrect Data entry. Is this enough grounds to exclude those which don't? Would also need a means how those are the ones maintained in filtering of parentage, but took them out to avoid duplicates early on. Maybe change that in the next run?

#save(Non_parentage_duplicates_surviving_filtering, file = "Duplicates_not_present_in_parentage_after_filtering.RData")

# Stack the columns, remove NA values and duplicates to produce one column of animal keys
Combined_column <- Selected_columns %>%
  pivot_longer(cols = -c(Twinning_type, Offspring_number, DAM_ID,CALVING_DATE,CALVING_YEAR), values_to = "Animal_Key") %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE) %>% 
  select(Animal_Key, Offspring_number, Twinning_type, DAM_ID, CALVING_DATE,CALVING_YEAR)

table(Combined_column$Twinning_type)
save(Combined_column, file = "Combined_column1.RData")
#About 300 fewer samples than the previous version, largely attributed to not including those duplicates not present in the parentage run

save(filtered_par__multiples_data, filtered_dup_same_yr_diff_dam_data, filtered_dup_same_yr_diff_sex_data, duplicates_not_present_in_parentage, checking_triples_weird_duplicates, file ="Interesting oddities from filtering.RData")

#filtering background sample to work out twinning rate by cohort, need further info to ID cohorts
#very large file taking a bit 

Animal_keys_duplicate_triplets<- checking_triples_weird_duplicates %>%
  select(ANML_KEY_ORIG)%>%
  distinct()
save(Animal_keys_duplicate_triplets, file = "Duplicate triplet keys to check.RData")
