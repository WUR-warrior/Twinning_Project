library(dplyr)
library(readr)
library(data.table)
library(purrr)

#first basic set of filters, look functional but perhaps structuring as a longer if chain rather than individual filters would have been advisable for producing cleaner downstream ata. Also some fun oddities files produced to have a look at.

#Reading in and naming files
filtered_trio <- read.csv("filtered_trio_parentage_results.csv", header = TRUE, stringsAsFactors = FALSE)
filtered_duplicates <- read.csv("filtered_duplicates_results.csv", header = TRUE, stringsAsFactors = FALSE)
masterGTs.ped <- read.table("masterGTs.ped", header = FALSE, stringsAsFactors = FALSE)
names(masterGTs.ped)[1:6] <- c("Family_ID","Animal_Key","Sire_ID","Dam_ID","Sex","YOB")
names(masterGTs.ped)
names(filtered_trio)
names(filtered_duplicates)

#rename filtered duplicate "sample" to "Animal_Key", change the name of the first column
names(filtered_duplicates)[1] <- "Animal_Key"


library(dplyr)

#joining of ped and CSV for duplicates
joined_duplicates <- filtered_duplicates %>%
  left_join(masterGTs.ped, by = "Animal_Key")

#Filtering of joined file for only duplicate containing samples
Filtered_joined_duplicates <- joined_duplicates %>%
  filter(!is.na(Duplicate_Sample) & Duplicate_Sample != 0) %>%
  filter(Informative_Markers > 90)

#Removing inverse pairs of duplicates while storing YOB, Sex and Dam_ID of Duplicates
No_Inverse_joined_duplicates <- Filtered_joined_duplicates %>%
  mutate(pair_id = pmap_chr(list(Animal_Key, Duplicate_Sample), ~ paste(sort(c(...)), collapse = "_"))) %>%
  distinct(pair_id, .keep_all = TRUE)

yob_sex_Dam_lookup <- Filtered_joined_duplicates %>%
  select(Animal_Key, YOB, Sex, Dam_ID) %>%
  distinct()

names(yob_sex_Dam_lookup)[2] <- "YOB_duplicate"
names(yob_sex_Dam_lookup)[3] <- "Sex_duplicate"
names(yob_sex_Dam_lookup)[4] <- "Dam_ID_duplicate"

No_Inverse_joined_duplicates <- No_Inverse_joined_duplicates %>%
  left_join(yob_sex_Dam_lookup, by = c("Duplicate_Sample" = "Animal_Key"))

#filtering for duplicates born in a different year 
Other_Year_duplicates <- No_Inverse_joined_duplicates %>%
  filter(!(YOB == YOB_duplicate))%>%
  group_by(Animal_Key) %>%
  filter(n() < 2) %>%
  ungroup()

Duplicate_other_year <- Other_Year_duplicates %>%
  count(Animal_Key, Duplicate_Sample)

Duplicate_other_year_animals <- Duplicate_other_year %>%
  pivot_longer(cols = 1:2, values_to = "Animal_Key") %>%
  select(Animal_Key) %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE) 

#filtering for duplicates born in the same year 
Duplicates_same_year <- No_Inverse_joined_duplicates %>%
  filter(YOB == YOB_duplicate)%>%
  group_by(Animal_Key) %>%
  filter(n() < 2) %>%
  ungroup()

#filtering for duplicates born in the same year with the same sex
Duplicates_same_year_sex <- No_Inverse_joined_duplicates %>%
  filter(YOB == YOB_duplicate & Sex == Sex_duplicate)

Duplicate_same_year_sex_count <- Duplicates_same_year_sex %>%
  count(Animal_Key, Duplicate_Sample)

Duplicate_same_year_sex_animals <- Duplicate_same_year_sex_count %>%
  pivot_longer(cols = 1:2, values_to = "Animal_Key") %>%
  select(Animal_Key) %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE) 


#filtering for subset which are the same year different sex
Duplicates_same_year_different_sex <- anti_join(Duplicates_same_year, Duplicates_same_year_sex, by = "Animal_Key")

Duplicate_same_year_different_sex <- Duplicates_same_year_different_sex %>%
  count(Animal_Key, Duplicate_Sample)

Duplicate_same_year_different_sex_animals <- Duplicate_same_year_different_sex %>%
  pivot_longer(cols = 1:2, values_to = "Animal_Key") %>%
  select(Animal_Key) %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE) 

#filtering for duplicates born in the same year with a different Dam_ID
Duplicates_same_year_other_dam <- Duplicates_same_year %>%
  filter(YOB == YOB_duplicate & Dam_ID != Dam_ID_duplicate)

#filtering for subset which are the same year different Dam
#Same_Year_Different_Dam_duplicates <- anti_join(Duplicates_same_year, Duplicates_same_year_other_dam, by = "Animal_Key")

Duplicate_same_year_different_dam <- Duplicates_same_year_other_dam %>%
  count(Animal_Key, Duplicate_Sample)

Duplicate_same_year_different_dam_animals <- Duplicate_same_year_different_dam %>%
  pivot_longer(cols = 1:2, values_to = "Animal_Key") %>%
  select(Animal_Key) %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE) 

#filtering for higher number than twins
More_than_twins <- No_Inverse_joined_duplicates %>%
  group_by(Animal_Key) %>%
  filter(n() > 1) %>%
  ungroup()

Duplicate_more_than_twins <- More_than_twins %>%
  count(Animal_Key, Duplicate_Sample)

Duplicate_more_than_twins_animals <- Duplicate_more_than_twins %>%
  pivot_longer(cols = 1:2, values_to = "Animal_Key") %>%
  select(Animal_Key) %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE) 

#Quite a lot of duplicates aren't born in the same year
#Most born are the same sex irrespective of year
Selected_columns <- bind_rows(
  Duplicate_more_than_twins_animals,
  Duplicate_other_year_animals,
  Duplicate_same_year_sex_animals,
  Duplicate_same_year_different_dam_animals,
  Duplicate_same_year_different_sex_animals
)
Duplicates_column <- Selected_columns %>%
  pivot_longer(cols = Animal_Key, values_to = "Animal_Key") %>%
  select(Animal_Key) %>%
  filter(!is.na(Animal_Key) & Animal_Key != 0) %>%
  distinct(Animal_Key, .keep_all = TRUE)  

#Parentage Section

#Joining of ped and CSV for parentage
joined <- filtered_trio %>%
  left_join(masterGTs.ped, by = "Animal_Key")

# Step 1: Create a key from Dam_ID and YOB(year of Birth)
Keys_Dam_ID_YOB <- joined %>%
  mutate(key = paste0(Dam_ID, "_", YOB))

# Step 2: Filter out rows where Sire_ID and Dam_ID are both 0, or Dam_ID is 0
Filter_IDs_of_0 <- Keys_Dam_ID_YOB %>%
  filter(!(Sire_ID == 0 & Dam_ID == 0), Dam_ID != 0) %>%
  filter(!is.na(Child_informative_SNP), Child_informative_SNP > 90)

# Step 3: Count >1 occurrences of each key aka twins or more and >2 keys for triplets or more
Number_of_repeat_keys <- Filter_IDs_of_0 %>%
  count(key) %>%
  filter(n > 1)

Number_of_tripletormore_keys <- Filter_IDs_of_0 %>%
  count(key) %>%
  filter(n > 2)

#apparently the following was not an effective filter for triplets

Number_of_twin_keys <- anti_join(Number_of_repeat_keys, Number_of_tripletormore_keys, by = "key")

Number_of_filtered_tripletsormore <- semi_join(Filter_IDs_of_0, Number_of_tripletormore_keys, by = "key")

Number_of_filtered_twins <- semi_join(Filter_IDs_of_0, Number_of_twin_keys, by = "key")

#Checking the overlap between duplicates aka monozygotes and parentage aka mainly dizygotes but should also capture monozygotes. Only c. half the samples overlap which is interesting. Will see if those are the samples which are retained in later filtering.

Parentage_duplicate_overlap <- semi_join(Number_of_filtered_twins, Duplicates_column, by = "Animal_Key")

Parentage_twin_animals <- Number_of_filtered_twins %>%
  count(Animal_Key)

Parentage_duplicate_overlap_animals <- Parentage_duplicate_overlap %>%
  count(Animal_Key)

Parentage_tripletormore_animals <- Number_of_filtered_tripletsormore %>%
  count(Animal_Key)

# Extract YOB from the 'key' column
Number_of_repeat_keys$YOB <- str_extract(Number_of_repeat_keys$key, "\\d{4}$")

# Step 8: Keep only rows with duplicated keys
Animals_with_Repeat_keys <- Filter_IDs_of_0 %>%
  filter(key %in% Number_of_repeat_keys$key)

Filter_IDs_of_0_animals <- Filter_IDs_of_0 %>%
  count(Animal_Key)

#non multiple birth, useful as a background sample for comparison and cohorting
Filter_IDs_of_0_animals_exclusive <- anti_join(Filter_IDs_of_0_animals, Number_of_filtered_twins, by = "Animal_Key")
Filter_IDs_of_0_animals_exclusive <- anti_join(Filter_IDs_of_0_animals_exclusive, Parentage_tripletormore_animals, by = "Animal_Key")

joined_Filter_IDs_of_0_animals_exclusive <- Filter_IDs_of_0_animals_exclusive %>%
  left_join(masterGTs.ped, by = "Animal_Key") %>%
  distinct()
joined_YOBfilter_Filter_IDs_of_0_animals_exclusive <- joined_Filter_IDs_of_0_animals_exclusive %>%
  filter(YOB > 1995) %>%
  filter(!(Sire_ID == 0 & Dam_ID == 0), Dam_ID != 0)

tail(joined_YOBfilter_Filter_IDs_of_0_animals_exclusive)
#Note that a key corresponds to a Dam being related to multiple calves in a given year. This can be multiple births but also includes ET. Multiple births past triplets are possible but usually contain a high number of stillborn animals, unlikely to be recorded?

summary(Animals_with_Repeat_keys)
summary(Keys_Dam_ID_YOB)

#for bash commands
#system()          

save(Duplicate_more_than_twins, Duplicate_other_year, Duplicate_same_year_different_dam, Duplicate_same_year_different_sex, Duplicate_same_year_sex_count, Parentage_twin_animals, Parentage_tripletormore_animals, Parentage_duplicate_overlap_animals, Filter_IDs_of_0_animals_exclusive, file = "Select_output_updated_23_10.RData")

save(filtered_duplicates, Parentage_tripletormore_animals, Parentage_twin_animals, file ="Control_filter_data_23_10.RData")

library(ggplot2)
library(dplyr)

values <- c()

summary_value <- 


categories <- c("Twins","Triplets")

# Data for stacked bar
stacked_df <- tibble(
  category = categories,
  value = values,
  bar = "barplot"
)

# Data for summary bar
summary_df <- tibble(
  category = "Sum of unique Keys",
  value = summary_value,
  bar = "Unique_keys"
)

# Combine
plot_df <- bind_rows(stacked_df, summary_df)

ggplot(stacked_df, aes(x = bar, y = value, fill = category)) +
  scale_fill_viridis_d() +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Stacked Bar of twins", x = "Type", y = "Animal Keys") +
  theme_minimal()

