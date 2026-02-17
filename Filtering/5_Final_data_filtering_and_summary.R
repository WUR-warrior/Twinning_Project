library(dplyr)
library(readr)
library(data.table)
library(purrr)
library(ggplot2)

#need to have final_data from Claudia loaded
final_data <- final_calves_data
final_data <- semi_join(final_data, Combined_column, by = c("ANML_KEY" = "Animal_Key"))
final_data_excluded <- anti_join(Combined_column, final_data, by = c("Animal_Key" = "ANML_KEY"))

save(final_data_excluded, file = "final_data_excluded.RData")
#not a complete subset of old filtering included in new filtering, wonder why, in my mind I had just made my filtering somewhat more stringent, not left room for more samples to be included?
#don't delete old code, don't know when it'll be useful again

All_legit_final_data <- bind_rows(
  final_data,
  Duplicate_keys[, 1:20]
)
#cleared working directory and couldn't find the duplicate keys, only a few samples different, annoying but not game ending
#not sure breed proportions is important as claudia now adding them rather than me, so can be disregarded

breed_proportions <- all_breed_proportions %>%
  select(,c(1,3:7))

breed_proportions <- rename(breed_proportions, ANML_KEY = LICAnimalKey)

final_calves_data <- final_data %>%
  distinct(ANML_KEY, .keep_all = TRUE)
  
final_calves_data <- left_join(final_calves_data, breed_proportions, by = "ANML_KEY")

final_calves_data_proportion_filtered <- final_calves_data %>%
  filter(!is.na(breed_prop_HOL))

final_dams_data <- final_data %>%
  select(DAM_ANML_KEY, everything())

final_dams_data <- left_join(final_dams_data, breed_proportions, by = c("DAM_ANML_KEY" = "ANML_KEY"))

final_dams_data_animals <- final_dams_data %>%
  select(DAM_ANML_KEY) %>%
  distinct(DAM_ANML_KEY, .keep_all = TRUE)

final_dams_data_proportion_filtered <- final_dams_data %>%
  filter(!is.na(breed_prop_HOL))

ggplot(data = final_dams_data,
       mapping = aes(x = CALVING_YEAR, y = breed_prop_HOL)) +
  geom_count()

save(final_calves_data, final_dams_data, file = "calves_dam_centric_dataframes.RData")
save(final_dams_data_animals, file = "Dams who have had twin calves.RData")

#making sure all valid pairs are included, this was on the basis of having redone my filtering, not the most elegant, can be ignored in future runs

Final_calving <- final_data %>%
  filter(LACT_NUM == TOTAL_LACTS)
 
Multiple_duplicate_births <- final_data %>%
  group_by(DAM_ANML_KEY) %>%
  filter(n() > 3)

Twins_having_twins <- final_data %>%
  filter(DAM_ANML_KEY == ANML_KEY)
#am I misunderstanding Dam key as being the animal key of the DAM, maybe it is different? Nope theyre the same, yippee!
          
Dam_breed_births <- final_data %>%
  count(DAM_AE_BREED)

Sire_breed_births <- final_data %>%
  count(SIRE_AE_BREED)

Dam_breed_proportions_births <- final_data %>%
  count(DAM_BREED)

Sire_breed_proportions_births <- final_data %>%
  count(SIRE_BREED)

Twinning_type <- final_data %>%
  count(TWINNING_TYPE)

Sex_births <- final_data %>%
  count(SEX_CD)

Age_parity_at_twin <- final_data %>%
  summarise(
    mean_age = mean(AGE_AT_CALVING, na.rm = TRUE),
    mean_lact = mean(LACT_NUM, na.rm = TRUE)
  )

save(final_data,Twinning_type,Sire_breed_births,Dam_breed_births,Multiple_duplicate_births,Age_parity_at_twin,Sex_births, file = "Final_data_summary2.Rdata")

ggplot(
  data = final_data,
  mapping = aes(x = CALVING_YEAR, y = SIRE_AE_BREED)
) +
  geom_count() 
ggsave("Calving year vs Sirebreed.png")

ggplot(
  data = final_data,
  mapping = aes(x = CALVING_YEAR, y = DAM_AE_BREED)
) +
  geom_count() 
ggsave("Calving year vs Dambreed.png")

ggplot(
  data = final_data,
  mapping = aes(x = CALVING_YEAR, y = CALF_AE_BREED)
) +
  geom_count() 
ggsave("Calving year vs Calfbreed.png")

ggplot(
  data = final_data,
  mapping = aes(x = CALVING_YEAR, y = AGE_AT_CALVING)
) +
  geom_smooth()+
  geom_count()
ggsave("Calving year vs age at calving + breed.png")

ggplot(
  data = final_data,
  mapping = aes(x = CALVING_YEAR, y = LACT_NUM)
) +
  geom_smooth()+
  geom_count()
ggsave("Calving year vs lactation + breed.png")

#plotting of final data vs 6.5m data plots


# Add a source column and combine
final_filtered_full_calves_data$source <- "final_data"
final_calves_data_6m$source <- "final_calves_data_6m"

combined_6m_plotting <- bind_rows(final_filtered_full_calves_data, final_calves_data_6m)

combined_6m_plotting <- combined_6m_plotting %>%
  mutate(CALF_BREED_KEY = case_when(
    nchar(CALF_BREED) >= 4 & grepl("[0-9]", substr(CALF_BREED, 3, 3)) ~ 
      paste0(substr(CALF_BREED, 1, 1), substr(CALF_BREED, 4, 4)),
    
    nchar(CALF_BREED) >= 4 & grepl("[A-Za-z]", substr(CALF_BREED, 3, 3)) ~ 
      paste0(substr(CALF_BREED, 1, 1), substr(CALF_BREED, 3, 3)),
    
    nchar(CALF_BREED) >= 1 ~ 
      substr(CALF_BREED, 1, 1),
    
    TRUE ~ NA_character_
  ))

combined_6m_plotting <- combined_6m_plotting %>%
  mutate(DAM_BREED_KEY = case_when(
    nchar(DAM_BREED) >= 4 & grepl("[0-9]", substr(DAM_BREED, 3, 3)) ~ 
      paste0(substr(DAM_BREED, 1, 1), substr(DAM_BREED, 4, 4)),
    
    nchar(DAM_BREED) >= 4 & grepl("[A-Za-z]", substr(DAM_BREED, 3, 3)) ~ 
      paste0(substr(DAM_BREED, 1, 1), substr(DAM_BREED, 3, 3)),
    
    nchar(DAM_BREED) >= 1 ~ 
      substr(DAM_BREED, 1, 1),
    
    TRUE ~ NA_character_
  ))

combined_6m_plotting <- combined_6m_plotting %>%
  mutate(SIRE_BREED_KEY = case_when(
    nchar(SIRE_BREED) >= 4 & grepl("[0-9]", substr(SIRE_BREED, 3, 3)) ~ 
      paste0(substr(SIRE_BREED, 1, 1), substr(SIRE_BREED, 4, 4)),
    
    nchar(SIRE_BREED) >= 4 & grepl("[A-Za-z]", substr(SIRE_BREED, 3, 3)) ~ 
      paste0(substr(SIRE_BREED, 1, 1), substr(SIRE_BREED, 3, 3)),
    
    nchar(SIRE_BREED) >= 1 ~ 
      substr(SIRE_BREED, 1, 1),
    
    TRUE ~ NA_character_
  ))


combined_6m_plotting_groups <- combined_6m_plotting %>%
  mutate(CALF_BREED_GROUP = substr(CALF_BREED_KEY, 1, 1))%>%
  mutate(SIRE_BREED_GROUP = substr(SIRE_BREED_KEY, 1, 1))%>%
  mutate(DAM_BREED_GROUP = substr(DAM_BREED_KEY, 1, 1))
  
save(combined_6m_plotting,combined_6m_plotting_groups, file = "Combined_6m_plot_data.RData")
#combined_6m_plotting <- combined_6m_plotting %>%
  #rename(CALF_BREED_KEY = KEY)
calf_groups <- unique(combined_6m_plotting_groups$SIRE_BREED_GROUP)

calf_plots <- lapply(calf_groups, function(g) {
  combined_6m_plotting_groups %>%
    filter(!is.na(CALVING_YEAR), !is.na(CALF_BREED_KEY), !is.na(source)) %>%
    filter(CALF_BREED_GROUP == g) %>%
    mutate(
      CALF_BREED_KEY = as.factor(CALF_BREED_KEY),
      source = as.factor(source)
    ) %>%
    ggplot(aes(x = CALVING_YEAR, y = CALF_BREED_KEY, colour = source)) +
    geom_count()+
    scale_size_area(trans = "log10")  + 
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.text.y = element_text(angle = 45, hjust = 1))
})

sire_groups <- unique(combined_6m_plotting_groups$SIRE_BREED_GROUP)

sire_plots <- lapply(sire_groups, function(g) {
combined_6m_plotting_groups %>%
  filter(!is.na(CALVING_YEAR), !is.na(SIRE_BREED_KEY), !is.na(source)) %>%
    filter(SIRE_BREED_GROUP == g) %>%
    mutate(
    SIRE_BREED_KEY = as.factor(SIRE_BREED_KEY),
    source = as.factor(source)
  ) %>%
  ggplot(aes(x = CALVING_YEAR, y = SIRE_BREED_KEY, colour = source)) +
  geom_count()+
  scale_size_area(trans = "log10")  +   
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text.y = element_text(angle = 45, hjust = 1))
})

dam_groups <- unique(combined_6m_plotting_groups$DAM_BREED_GROUP)

dam_year_plots <- lapply(dam_groups, function(g) {
  combined_6m_plotting_groups %>%
    filter(!is.na(CALVING_YEAR), !is.na(DAM_BREED_KEY), !is.na(source)) %>%
    filter(DAM_BREED_GROUP == g) %>%
    mutate(
      DAM_BREED_KEY = as.factor(DAM_BREED_KEY),
      source = as.factor(source)
    ) %>%
    ggplot(aes(x = CALVING_YEAR, y = DAM_BREED_KEY, colour = source)) +
    geom_count()+
    scale_size_area(trans = "log10")  +   
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.text.y = element_text(angle = 45, hjust = 1))
})

dam_plots <- lapply(dam_groups, function(g) {
  combined_6m_plotting_groups %>%
    filter(!is.na(CALVING_YEAR), !is.na(DAM_BREED_KEY), !is.na(source)) %>%
    filter(DAM_BREED_GROUP == g) %>%
    mutate(
      DAM_BREED_KEY = as.factor(DAM_BREED_KEY),
      source = as.factor(source)
    ) %>%
    ggplot(aes(x = CALVING_YEAR, y = DAM_BREED_KEY, colour = source)) +
    geom_count()+
    scale_size_area(trans = "log10")  +   
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.text.y = element_text(angle = 45, hjust = 1))
})

ggplot(
  data = combined_6m_plotting,
  mapping = aes(x = CALVING_YEAR, y = CALF_BREED_KEY, colour = source)
) +
  geom_count() 
ggsave("Calving year vs Calfbreed.png")

ggplot(
  data = combined_6m_plotting,
  mapping = aes(x = CALVING_YEAR, y = AGE_AT_CALVING, colour = source)
) +
  geom_smooth()
ggsave("6M vs True_Twins Calving year vs age at calving.png")

ggplot(
  data = combined_6m_plotting,
  mapping = aes(x = CALVING_YEAR, y = LACT_NUM, colour = source)
) +
  geom_smooth()
ggsave("6M vs True_Twins Calving year vs lactation.png")


