library(dplyr)
library(readr)
library(data.table)
library(purrr)
library(ggplot2)
library(tidyr)
library(patchwork)
#contains a lot of the final plots as well as investigation of different interesting parts of the data, such as triplets, twinning types, fate and mixed sex twins. A bit messy and a fair amount is redundant. Also a fair amount of overlap which may be concerning?

#need to have final_data loaded. This code should now be redundant as final data is the name of the final_data
final_data <- final_filtered_full_calves_data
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
#not sure breed proportions is important, so can be disregarded
#just to reiterate this section seems redundant now, added this data, might well delete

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

#rerunning having recoded and removed triplet data

final_data <- Recoded_nontriplets_final_data

Final_calving <- final_data %>%
  filter(LACT_NUM == TOTAL_LACTS)
 
Multiple_duplicate_births <- final_data %>%
  distinct(DAM_ANML_KEY, BRTH_DATE_D, LACT_NUM)%>%
  count(DAM_ANML_KEY)%>%
  filter(n >= 2)

save(Multiple_duplicate_births, file = "Multiple_duplicate_births.RData")

Twins_having_twins <- final_data %>%
  filter(DAM_ANML_KEY == ANML_KEY)
#am I misunderstanding Dam key as being the animal key of the DAM, maybe it is different? Nope they're the same, yippee!
          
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

final_data$LACT_NUM <- as.numeric(final_data$LACT_NUM)

Age_parity_at_twin <- final_data %>%
  summarise(
    mean_age = mean(AGE_AT_CALVING, na.rm = TRUE),
    mean_lact = mean(LACT_NUM, na.rm = TRUE)
  )

#Ah this is where the mixed sex twin files were produced, maybe copy or move across?

Mixed_sex_twin_result <- final_data %>%
  inner_join(final_data, by = c("BRTH_DATE_D", "HERD_AT_BIRTH", "DAM_ANML_KEY")) %>%
  filter(SEX_CD.x != SEX_CD.y)
  
Mixed_sex_twin_result <- Mixed_sex_twin_result %>%
  filter(SEX_CD.x < SEX_CD.y)%>%
  unique()%>%
  select(TWINNING_TYPE.x, TWINNING_TYPE.y, everything())

Mixed_sex_twin_twinning_type_discordant <- Mixed_sex_twin_result %>%
  filter(TWINNING_TYPE.x != TWINNING_TYPE.y)%>%
  select(TWINNING_TYPE.x, TWINNING_TYPE.y, ANML_KEY.x,ANML_KEY.y, CALF_CNT.x, CALF_CNT.y, everything())

Mixed_sex_twin_twinning_type_concordant <- Mixed_sex_twin_result%>%
  select(TWINNING_TYPE.x, TWINNING_TYPE.y, SEX_CD.x, SEX_CD.y, ANML_KEY.x,ANML_KEY.y, CALF_CNT.x, CALF_CNT.y, everything())

calving_cnt <- Mixed_sex_twin_twinning_type_concordant %>%
  count(ANML_KEY.x, CALF_CALVING_DATE.x > 0)

Concordant_animals <- Mixed_sex_twin_twinning_type_concordant %>%
  select(ANML_KEY.x, ANML_KEY.y) %>%
  pivot_longer(cols = everything(), values_to = "ANML_KEY") %>%
  filter(!is.na(ANML_KEY)) %>%
  distinct(ANML_KEY) 
  
Discordant_animals <- Mixed_sex_twin_twinning_type_discordant %>%
  select(ANML_KEY.x, ANML_KEY.y) %>%
  pivot_longer(cols = everything(), values_to = "ANML_KEY") %>%
  filter(!is.na(ANML_KEY)) %>%
  distinct(ANML_KEY) 

save(Concordant_animals, Discordant_animals, file = "Animals to check Calf_Cnt.RData")

count_con_x <- count(Mixed_sex_twin_twinning_type_concordant, ANML_KEY.x)
count_con_y <- count(Mixed_sex_twin_twinning_type_concordant, ANML_KEY.y)

final_data <- final_data %>%
  mutate(
    TWINNING_TYPE = if_else(
      ANML_KEY %in% unique(na.omit(c(
        Mixed_sex_twin_twinning_type_discordant$ANML_KEY.x,
        Mixed_sex_twin_twinning_type_discordant$ANML_KEY.y
      ))),
      "DZ",                # set to DZ when either key matches
      TWINNING_TYPE        # otherwise keep original
    ))
    

keys <- unique(na.omit(c(
  Mixed_sex_twin_twinning_type_discordant$ANML_KEY.x,
  Mixed_sex_twin_twinning_type_discordant$ANML_KEY.y
)))

rows_to_inspect <- final_data[ final_data$ANML_KEY %in% keys, ]
# optional cleanup

Mixed_sex_twin_males <- unique(Mixed_sex_twin_result$ANML_KEY.y)
Mixed_sex_twin_males <- data_frame(ANML_KEY.x = Mixed_sex_twin_males)
Mixed_sex_twin_males <- Mixed_sex_twin_males%>%
  unique()

Male_sex_twin_result <- final_data %>%
  inner_join(final_data, by = c("BRTH_DATE_D", "HERD_AT_BIRTH")) %>%
  filter(SEX_CD.x == "M") %>%
  filter(SEX_CD.y == "M")

Male_sex_twin_result <- Male_sex_twin_result %>%
  filter(ANML_KEY.x < ANML_KEY.y)%>%
  unique()

Twin_males_mixed_same_overlap <- Mixed_sex_twin_males%>%
  semi_join(Male_sex_twin_result, by = "ANML_KEY.x" )

Mixed_sex_twin_males <- Mixed_sex_twin_males%>%
  anti_join(Twin_males_mixed_same_overlap, by = "ANML_KEY.x")

Male_twin_male <- Male_sex_twin_result[c(1, 39)]

Male_twin_animals <- bind_rows(
  Male_twin_male,
  Mixed_sex_twin_males
)

Male_twin_animals <- Male_twin_animals%>%
  pivot_longer(c(ANML_KEY.x, ANML_KEY.y), values_to = "ANML_KEY")%>%
  distinct()

Twins_Herds <- final_data %>%
  count(HERD_AT_BIRTH)

Triplets <-   final_data %>%
  filter(CALF_CNT >2)

Triplets_counts <- Triplets%>%
  count(BRTH_DATE_D, DAM_ANML_KEY, TWINNING_TYPE)

final_data <- final_data_noNA %>%
  filter(ANML_KEY != c(""))

Twins_SIRES <- final_data %>%
  count(SIRE_ANML_KEY)

Twins_SIRES_no <- Twins_SIRES %>%
  summarise(total_n = sum(n, na.rm = TRUE))

Twins_DAMS <- final_data %>%
  count(DAM_ANML_KEY)

Twins_DAMS_no <- Twins_DAMS %>%
  summarise(total_n = sum(n, na.rm = TRUE))
save(Twins_Herds, file = "Herds where twins occur.RData")

Parity_bin <- final_data %>%
  count(LACT_NUM, TWINNING_TYPE)

Parity_plot <- ggplot(Parity_bin, aes(x = LACT_NUM, y = n)) +
  geom_point(aes(color = TWINNING_TYPE)) +
  scale_y_log10() +
  labs(x = "Parity (LACT_NUM)", y = "Count (log scale)", color = "Twinning type")

Parity_plot
fate_cause_mixed_females <- Mixed_sex_twin_result %>%
  count(FATE_CAUSE_CD.x)
Mixed_sex_twin_breeding <- Mixed_sex_twin_result %>%
  filter(SEX_CD.x == "F")%>%
  filter(CALF_CALVING_DATE.x > 0)

Female_twins <- final_data %>%
  filter(SEX_CD == "F")

Female_twin_breeding <- final_data %>%
  filter(SEX_CD == "F")%>%
  filter(CALF_CALVING_DATE > 0)

Female_twins <- anti_join(Female_twins, Mixed_sex_twin_breeding,by = c("ANML_KEY" = "ANML_KEY.x"))

Female_twin_breeding <- anti_join(Female_twin_breeding, Mixed_sex_twin_breeding,by = c("ANML_KEY" = "ANML_KEY.x"))

count(Mixed_sex_twin_breeding)/count(Mixed_sex_twin_result)
count(Female_twin_breeding)/count(Female_twins)

save(final_data,Twinning_type,Sire_breed_births,Dam_breed_births,Multiple_duplicate_births,Age_parity_at_twin,Sex_births, file = "Final_data_summary_fully_filtered.Rdata")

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
final_data$source <- "final_data"
final_calves_data_6m$source <- "final_calves_data_6m"
final_calves_data_6m$LACT_NUM <- as.numeric(final_calves_data_6m$LACT_NUM)

combined_6m_plotting <- bind_rows(final_data, final_calves_data_6m)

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


save(combined_6m_plotting, file = "Combined_6m_plot_data.RData")
#combined_6m_plotting <- combined_6m_plotting %>%
  #rename(CALF_BREED_KEY = KEY)


combined_6m_plotting_top3 <- combined_6m_plotting %>%
  filter(SIRE_BREED_KEY %in% c(""))

combined_6m_plotting_top3 <- combined_6m_plotting_top3 %>%
  mutate(SIRE_BREED_GROUP = ifelse(nchar(SIRE_BREED_KEY) == 2, "Crosses", substr(SIRE_BREED_KEY, 1, 1)))

combined_6m_plotting_top3 <- combined_6m_plotting_top3 %>%
  filter(DAM_BREED_KEY %in% c(""))

combined_6m_plotting_top3 <- combined_6m_plotting_top3 %>%
  mutate(DAM_BREED_GROUP = ifelse(nchar(DAM_BREED_KEY) == 2, "Crosses", substr(DAM_BREED_KEY, 1, 1)))

combined_6m_plotting_top3 <- combined_6m_plotting_top3 %>%
  filter(CALF_BREED_KEY %in% c(""))

combined_6m_plotting_top3 <- combined_6m_plotting_top3 %>%
  mutate(CALF_BREED_GROUP = ifelse(nchar(CALF_BREED_KEY) == 2, "Crosses", substr(CALF_BREED_KEY, 1, 1)))

groups_SIRE <- unique(combined_6m_plotting_top3$SIRE_BREED_GROUP)

plots_SIRE <- lapply(groups_SIRE, function(g) {
  combined_6m_plotting_top3 %>%
    filter(SIRE_BREED_GROUP == g) %>%
    ggplot(aes(x = CALVING_YEAR, y = SIRE_BREED_KEY, colour = source)) +
    geom_bar() +
    scale_size_area(trans = "log10") +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    ggtitle(paste("Group:", g))
})

# Aggregate counts
count_data_SIRE <- combined_6m_plotting_top3 %>%
  group_by(CALVING_YEAR, source, SIRE_BREED_GROUP) %>%
  summarise(count = n(), .groups = "drop")

# Plot
Sire_by_year_plot <- ggplot(count_data_SIRE, aes(x = CALVING_YEAR, y = count, color = source, group = source)) +
  geom_point(alpha = 0.6)+
  geom_smooth(se = FALSE, method = "loess") +
  facet_wrap(~ SIRE_BREED_GROUP, labeller = labeller(SIRE_BREED_GROUP = c("")))+
  scale_y_log10(breaks = c(1, 10, 100, 1000, 10000,100000),labels = scales::comma)+
  scale_color_manual(values = c("final_calves_data_6m" = "firebrick", "final_data" = "steelblue"),
                     labels = c("final_calves_data_6m" = "Control", "final_data" = "Twins")) +
  scale_x_continuous(
    breaks = c(2013,2015,2017,2019,2021,2023),
    limits = c(2013, 2023)  # trims data outside limits; use expand if you need padding
  )+ theme_custom()+
  labs(
    x = "Calving Year",
    y = "Count (log scale)",
    color = "Source"
  )
ggsave("Sire_by_year_plot.png", plot = Sire_by_year_plot, dpi = 600)

theme_custom <- function() {
  theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.title = element_text(size = 14, margin = 8),
      axis.text = element_text(size = 12),
      panel.grid.major.x = element_blank(), 
      panel.grid.minor.x = element_blank(),
      panel.background = element_rect(fill = "white")
    )
}

# Aggregate counts
count_data_DAM <- combined_6m_plotting_top3 %>%
  group_by(CALVING_YEAR, source, DAM_BREED_GROUP) %>%
  summarise(count = n(), .groups = "drop")

# Plot
Dam_by_year_plot <- ggplot(count_data_DAM, aes(x = CALVING_YEAR, y = count, color = source, group = source)) +
  geom_point(alpha = 0.6)+
  geom_smooth(se = FALSE, method = "loess") +
  facet_wrap(~ DAM_BREED_GROUP, labeller = labeller(DAM_BREED_GROUP = c("")))+
  scale_y_log10(breaks = c(1, 10, 100, 1000, 10000,100000),labels = scales::comma)+
  scale_color_manual(values = c("final_calves_data_6m" = "firebrick", "final_data" = "steelblue"),
                     labels = c("final_calves_data_6m" = "Control", "final_data" = "Twins")) +
  scale_x_continuous(
    breaks = c(2013,2015,2017,2019,2021,2023),
    limits = c(2013, 2023)  # trims data outside limits; use expand if you need padding
  )+ theme_custom()+
  labs(
    x = "Calving Year",
    y = "Count (log scale)",
    color = "Source"
  )
ggsave("Dam_by_year_plot.png", plot = Dam_by_year_plot, dpi = 600)

# Aggregate counts
count_data_CALF <- combined_6m_plotting_top3 %>%
  group_by(CALVING_YEAR, source, CALF_BREED_GROUP) %>%
  summarise(count = n(), .groups = "drop")

# Plot
Calf_by_year_plot <- ggplot(count_data_CALF, aes(x = CALVING_YEAR, y = count, color = source, group = source)) +
  geom_point(alpha = 0.6)+
  geom_smooth(se = FALSE, method = "loess") +
  facet_wrap(~ CALF_BREED_GROUP, labeller = labeller(CALF_BREED_GROUP = c("")))+
  scale_y_log10(breaks = c(1, 10, 100, 1000, 10000,100000),labels = scales::comma)+
  scale_color_manual(values = c("final_calves_data_6m" = "firebrick", "final_data" = "steelblue"),
                     labels = c("final_calves_data_6m" = "Control", "final_data" = "Twins")) +
  scale_x_continuous(
    breaks = c(2013,2015,2017,2019,2021,2023),
    limits = c(2013, 2023)  # trims data outside limits; use expand if you need padding
  )+ theme_custom()+
  labs(
    x = "Calving Year",
    y = "Count (log scale)",
    color = "Source"
  )
ggsave("Calf_by_year_plot.png", plot = Calf_by_year_plot, dpi = 600)

count_data_twin <- final_data %>%
  group_by(CALVING_YEAR) %>%
  summarise(count = n(), .groups = "drop")

# Plot
twin_overall_plot <- ggplot(count_data_twin, aes(x = CALVING_YEAR, y = count)) +
  geom_col(alpha = 1, fill = "steelblue")+
  labs(
    x = "Calving Year",
    y = "Count"
  )+theme_custom()

count_data_control <- combined_6m_plotting %>%
  group_by(CALVING_YEAR) %>%
  summarise(count = n(), .groups = "drop")

control_overall_plot <- ggplot(count_data_control, aes(x = CALVING_YEAR, y = count)) +
  geom_col(fill = "steelblue") +
  scale_y_continuous(
    labels = label_number(scale = 1e-2, accuracy = 1)    
  ) +
  labs(x = "Calving Year", y = "Count (x100)") +
  theme_custom()

control_overall_plot | twin_overall_plot

ggsave("control_overall_plot.png", plot = control_overall_plot, dpi = 600)
ggsave("twin_overall_plot.png", plot = twin_overall_plot, dpi = 600)

# Summarize the numeric column by year, breed, group, and source
summary_data_lact <- combined_6m_plotting_top3 %>%
  group_by(CALVING_YEAR, DAM_BREED_GROUP, source) %>%
  summarise(mean_value = mean(LACT_NUM, na.rm = TRUE), .groups = "drop")

# Create plots for lactation
Lac_by_year_plot <- ggplot(summary_data_lact, aes(x = CALVING_YEAR, y = mean_value, colour = source, group = source)) +
  geom_point(alpha = 0.6)+
  geom_smooth(se = FALSE) +
  facet_wrap(~ DAM_BREED_GROUP, labeller = labeller(DAM_BREED_GROUP = c("")))+
  scale_color_manual(values = c("final_calves_data_6m" = "firebrick", "final_data" = "steelblue"),
                     labels = c("final_calves_data_6m" = "Control", "final_data" = "Twins"))+
  scale_x_continuous(
    breaks = c(2013,2015,2017,2019,2021,2023),
    limits = c(2013, 2023)  # trims data outside limits; use expand if you need padding
  )+ theme_custom()+
  labs(
    x = "Calving Year",
    y = "Mean Lactation",
    color = "Source"
  )+theme_custom()

ggsave("Lac_by_year_plot.png", plot = Lac_by_year_plot, dpi = 600)

# Summarize the numeric column by year, breed, group, and source
summary_data_age <- combined_6m_plotting_top3 %>%
  group_by(CALVING_YEAR, DAM_BREED_GROUP, source) %>%
  summarise(mean_value = mean(AGE_AT_CALVING, na.rm = TRUE), .groups = "drop")

# Create plots for age
Age_by_year_plot <- ggplot(summary_data_age, aes(x = CALVING_YEAR, y = mean_value, colour = source, group = source)) +
  geom_point(alpha = 0.6)+
  geom_smooth(se = FALSE) +
  facet_wrap(~ DAM_BREED_GROUP, labeller = labeller(DAM_BREED_GROUP = c("")))+
  scale_color_manual(values = c("final_calves_data_6m" = "firebrick", "final_data" = "steelblue"),
                     labels = c("final_calves_data_6m" = "Control", "final_data" = "Twins"))+
  scale_x_continuous(
    breaks = c(2013,2015,2017,2019,2021,2023),
    limits = c(2013, 2023)  # trims data outside limits; use expand if you need padding
  )+ theme_custom()+
  labs(
    x = "Calving Year",
    y = "Mean Age",
    color = "Source"
  )+theme_custom()

ggsave("Age_by_year_plot.png", plot = Age_by_year_plot, dpi = 600)



#stuff after this point was experimental or not particularly valuable plots, data better presented in a table

selected_groups <- c("S")

# Summarize means by year, breed group, and source
summary_data_filtered <- combined_6m_plotting %>%
  mutate(DAM_BREED_GROUP = substr(DAM_BREED_KEY, 1, 1)) %>%
  filter(DAM_BREED_GROUP %in% selected_groups) %>%
  group_by(CALVING_YEAR, DAM_BREED_GROUP, source) %>%
  summarise(mean_value = mean(LACT_NUM, na.rm = TRUE), .groups = "drop")

# Overlay breed groups in one plot
ggplot(summary_data_filtered, aes(x = CALVING_YEAR, y = mean_value,
                                  colour = source,
                                  group = interaction(DAM_BREED_GROUP, source))) +
  geom_smooth(se = FALSE) +
  geom_point() +  # Optional: show actual mean points
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Jersey Mean lactation Twin vs Control",
       x = "Calving Year", y = "Mean Value")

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

#haven't written save file as I manually alter which file is output based on breed, and many are of poor quality due to small samples, so manually selected which to keep. Tended to be the Jersey and Holstein as these had the highest population so worked best. Many others gave a lot of error messages. Be careful of replacing titles between runs.



install.packages("VennDiagram")
library(VennDiagram)

A_only <- 
B_only <- 
A_and_B <- 

draw.pairwise.venn(
  area1 = A_only + A_and_B,
  area2 = B_only + A_and_B,
  cross.area = A_and_B,
  category = c("Duplicates", "Parentage"),
  fill = c("firebrick", "steelblue")
)

#excluding NA values from sire plots
Twins_SIRES_filtered <- Twins_SIRES %>%
  filter(SIRE_ANML_KEY != "0")

ggplot(Twins_SIRES_filtered, aes(x = n)) +
  geom_density(fill = "orange", alpha = 0.6) +
  labs(title = "Density Plot of Twin Offspring by Sire", x = "Counts of Offspring", y = "Density")

ggplot(Twins_SIRES_filtered, aes(x = n)) +
  geom_density(fill = "orange", alpha = 0.6) +
  scale_x_log10() +
  labs(title = "Density Plot of Twin Offspring by Sire (Log Scale)", x = "Counts of Offspring (log10)", y = "Density")

#repeated for Dams, far narrower distribution, so log scaling not necessary

ggplot(Twins_DAMS, aes(x = n)) +
  geom_density(fill = "orange", alpha = 0.6) +
  labs(title = "Density Plot of Twin Offspring by Dam", x = "Counts of Offspring", y = "Density")

ggplot(Twins_DAMS, aes(x = n)) +
  geom_density(fill = "orange", alpha = 0.6) +
  scale_x_log10() +
  labs(title = "Density Plot of Twin Offspring by Dam (Log Scale)", x = "Counts of Offspring (log10)", y = "Density")

Fate_list <- final_data%>%
  count(FATE_CD)%>%
  arrange(desc(n))

#Looking at fate code for the twins and controls, did try including FATE_CAUSE_CD, but made it messy and don't think it added a huge amount

ggplot(data = Fate_list, mapping = aes(x = reorder(FATE_CD, -n), y = n))+
  geom_bar(stat = "identity", fill = "orange")+
  labs(title = "Bar Chart of Counts of Twin Fate", x = "Fate Code", y = "Count")

Fate_list_control <- combined_6m_plotting%>%
  count(FATE_CD)%>%
  arrange(desc(n))

ggplot(data = Fate_list_control, mapping = aes(x = reorder(FATE_CD, -n), y = n))+
  geom_bar(stat = "identity", fill = "orange")+
  labs(title = "Bar Chart of Counts of Control Fate", x = "Fate Code", y = "Count")

sex_breakdown <- final_data%>%
  count(SEX_CD, TWINNING_TYPE)

#not sure what the CD code T means, have extracted and checking it currently with help
T_samples <- final_data%>%
  filter(FATE_CD == "T")

T_samples_control <- combined_6m_plotting%>%
  filter(FATE_CD == "T")

save(T_samples, T_samples_control, file = "T samples from twins and control.RData")

#looking to see if there is a difference in calving and surviving to mating between twins and the control
calving_breakdown <- final_data%>%
  filter(SEX_CD == "F")

Calving_calves <- calving_breakdown%>%
  filter(CALF_CALVING_DATE > 0)

Non_calving_calves <- anti_join(calving_breakdown, Calving_calves, by = "ANML_KEY")

Mated_non_calving_calves <- Non_calving_calves%>%
  filter(CALF_MATING_DATE > 0)

calving_breakdown_control <- combined_6m_plotting%>%
  filter(SEX_CD == "F") %>%
  filter(source == "final_calves_data_6m")

Calving_calves_control <- calving_breakdown_control%>%
  filter(CALF_CALVING_DATE > 0)

Non_calving_calves_control <- anti_join(calving_breakdown_control, Calving_calves_control, by = "ANML_KEY")

Mated_non_calving_calves_control <- Non_calving_calves_control%>%
  filter(CALF_MATING_DATE > 0)

Breed_twinningtype_breakdown <- combined_6m_plotting_top3%>%
  count(DAM_BREED_GROUP, TWINNING_TYPE, source)

ggplot(Twins_SIRES_filtered, aes(x = n)) +
  geom_histogram(fill = "orange", alpha = 0.6, bins = 30) +
  scale_x_log10() +
  labs(title = "Histogram of Twin Offspring by Sire", x = "Counts of Offspring", y = "Number of Sires")

ggplot() +
  # Area plot for final_calves_data_6m
  geom_area(data = subset(count_data_CALF, source == "final_calves_data_6m"),
            aes(x = CALVING_YEAR, y = count, fill = source, group = source),
            alpha = 0.4) +
  
  # Point plot for final_data
  geom_point(data = subset(count_data_CALF, source == "final_data"),
             aes(x = CALVING_YEAR, y = count, color = source),
             size = 2) +
  
  # Smooth line for final_data
  geom_smooth(data = subset(count_data_CALF, source == "final_data"),
              aes(x = CALVING_YEAR, y = count, color = source),
              method = "loess", se = FALSE, linewidth = 1) +
  
  facet_wrap(~ CALF_BREED_GROUP,
             labeller = labeller(CALF_BREED_GROUP = c(""))) +
  
  scale_y_log10(breaks = c(1, 10, 100, 1000, 10000, 100000), labels = scales::comma) +
  
  scale_fill_manual(values = c("final_calves_data_6m" = "cornflowerblue"),
                    labels = c("final_calves_data_6m" = "General Population")) +
  
  scale_color_manual(values = c("final_data" = "steelblue"),
                     labels = c("final_data" = "Twins")) +
  
  theme_minimal() +
  labs(
    title = "Counts of Calf Breed by Calving Year",
    x = "Calving Year",
    y = "Count (log scale)",
    fill = "Source",
    color = "Source"
  )

library(ggridges)

ggplot(count_data_CALF, 
       aes(x = CALVING_YEAR, y = CALF_BREED_GROUP, fill = CALF_BREED_GROUP)) +
  geom_density_ridges() + 
  theme_ridges() +
  labs("Calf Breed Group by Year") +
  theme(legend.position = "none")+
  scale_x_continuous(limits = c(1995, 2025))

