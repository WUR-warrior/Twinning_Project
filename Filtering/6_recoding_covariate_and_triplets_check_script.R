#make sure to load the updated LAC file from Claudia, 1.2, and would have to edit to use the true final data  for this analysis. Investigates multiples including triplets without a surviving triple triplets and what happened to them, followed by removal and recoding. Also investigates DAMs involved, as well as some plotting of lactation and age data
library(ggplot2)
library(scales)
library(stringr)
library(gridBase)
library(tidyverse)
library(dplyr)
library(broom)

calf_data_1.2m$LACT_NUM <- as.numeric(as.character(calf_data_1.2m$LACT_NUM))
final_filtered_full_calves_data$LACT_NUM <- as.numeric(as.character(final_filtered_full_calves_data$LACT_NUM))

Twin_Phenotype_and_covariate_file_work <- final_data[c(1,2,3,4,6,14,16,20,21,22,24,26,38)]
Control_Phenotype_and_covariate_file_work <- filtered_calf_data_1.2[c(1,2,3,4,6,14,16,20,21,22,24,26)]

         
Recoded_Twin_Phenotype_and_covariate_file_work <- Twin_Phenotype_and_covariate_file_work %>%
  mutate(
    SEX_CD = ifelse(SEX_CD == "M", "1", SEX_CD),
    SEX_CD = ifelse(SEX_CD == "F", "2", SEX_CD),
    CALF_CNT = ifelse(CALF_CNT == "2", "1", CALF_CNT),
    CALF_CNT = ifelse(CALF_CNT == "3", "2", CALF_CNT)
  )

Recoded_Twin_Phenotype_and_covariate_file_work <- Recoded_Twin_Phenotype_and_covariate_file_work %>%
  mutate(FID = 0) %>%
  select(FID, everything())%>%
  rename(IID = ANML_KEY)%>%
  mutate(Phenotype = 1) 

Recoded_Control_Phenotype_and_covariate_file_work <- Control_Phenotype_and_covariate_file_work %>%
  mutate(FID = 0) %>%
  select(FID, everything())%>%
  rename(IID = ANML_KEY)%>%
  mutate(Phenotype = 0) %>%
  mutate(
    SEX_CD = ifelse(SEX_CD == "M", "1", SEX_CD),
    SEX_CD = ifelse(SEX_CD == "F", "2", SEX_CD),
    CALF_CNT = ifelse(CALF_CNT == "2", "1", CALF_CNT),
    CALF_CNT = ifelse(CALF_CNT == "3", "2", CALF_CNT),
    CALF_CNT = ifelse(CALF_CNT == "1", "0", CALF_CNT)
  )

#Lac_more_than_years <- calf_data_1.2m %>%
 #filter(LACT_NUM > AGE_AT_CALVING)

#Lac_more_than_years_twins <- final_filtered_full_calves_data %>%
  #filter(LACT_NUM > AGE_AT_CALVING)

#save(Lac_more_than_years, file = "lactations > years.RData")
#save(Lac_more_than_years_twins, file = "lactations > years twins.RData")
#problem solved by claudia, weird lac being more than age

age_breaks <- quantile(filtered_calf_data_1.2$AGE_AT_CALVING, probs = seq(0, 1, length.out = 4))
ggplot(filtered_calf_data_1.2, aes(x = AGE_AT_CALVING)) +
  geom_histogram(breaks = c(1,3,5,26))

Recoded_Control_Phenotype_and_covariate_file_work <- Recoded_Control_Phenotype_and_covariate_file_work %>%
  mutate(age_bin = cut(AGE_AT_CALVING,
                       breaks = c(1,3,5,26),
                       include.lowest = TRUE,
                       labels = c("0", "1", "2")))

Recoded_Twin_Phenotype_and_covariate_file_work <- Recoded_Twin_Phenotype_and_covariate_file_work %>%
  mutate(age_bin = cut(AGE_AT_CALVING,
                       breaks = c(1,3,5,26),
                       include.lowest = TRUE,
                       labels = c("0", "1", "2")))

lact_breaks <- quantile(filtered_calf_data_1.2$LACT_NUM, probs = seq(0, 1, length.out = 4))
ggplot(filtered_calf_data_1.2, aes(x = LACT_NUM)) +
  geom_histogram(breaks = c(1,2,4,26))

Recoded_Control_Phenotype_and_covariate_file_work <- Recoded_Control_Phenotype_and_covariate_file_work %>%
  mutate(lact_bin = cut(LACT_NUM,
                       breaks = c(1,2,4,26),
                       include.lowest = TRUE,
                       labels = c("0", "1", "2")))

Recoded_Twin_Phenotype_and_covariate_file_work <- Recoded_Twin_Phenotype_and_covariate_file_work %>%
  mutate(lact_bin = cut(LACT_NUM,
                       breaks = c(1,2,4,26),
                       include.lowest = TRUE,
                       labels = c("0", "1", "2")))

write_csv(Recoded_Twin_Phenotype_and_covariate_file_work, "Twin with covariates.csv")

write_csv(Recoded_Control_Phenotype_and_covariate_file_work, "1.2 control with covariates.csv")
#might have to semi join the above files with the removed and recoded files produced below?
#nope just reran the recoding with the updated file


Duplicate_Dams <- final_filtered_full_calves_data %>%
  add_count(DAM_ANML_KEY)%>%
  filter(n == 3)%>%
  select(DAM_ANML_KEY, BRTH_DATE_D) %>%
  distinct() %>%
  count(DAM_ANML_KEY)%>%
  filter(n >= 2)
#identified that there are some singleton births included as my filtering wasn't all at the same time, separate birth date and dam filters

"Unpaired?" <- final_filtered_full_calves_data %>%
  filter(BRTH_DATE_D == "")

Non_twin_dams <- final_filtered_full_calves_data %>%
  count(DAM_ANML_KEY)%>%
  filter(n < 2)#Does not show values, which is somewhat encouraging. However my previous filters may have been done individually rather than as a key, allowing some offspring from multiple births to slip through. Check triplets.

#Identified and removed 384 animals
Non_twin_dams <- final_filtered_full_calves_data %>%
  add_count(DAM_ANML_KEY) %>%     
  filter(n < 2) %>%
  select(DAM_ANML_KEY, BRTH_DATE_D)

Left_over_dams <- final_filtered_full_calves_data %>%
  count(DAM_ANML_KEY) %>%     
  filter(n < 2)

Duplicate_Dams <- final_filtered_full_calves_data %>%
  count(DAM_ANML_KEY)%>%
  filter(n >= 4)

Duplicate_dam_keys <- Duplicate_Dams%>%
  select(DAM_ANML_KEY) %>%
  distinct()

"" <- final_calves_data %>%
  filter(DAM_ANML_KEY == )

Triplets <- final_filtered_full_calves_data %>%
  filter(CALF_CNT == 3)

#also rather than removal, re-coding as twins
Nontriplet3Dams <- final_filtered_full_calves_data %>%
  semi_join(Duplicate_Dams, by = c("DAM_ANML_KEY"))

Singletons <- Nontriplet3Dams %>%
  add_count(BRTH_DATE_D)%>%
  filter(n == 1)

triplet <- final_filtered_full_calves_data %>%
  add_count(BRTH_DATE_D, DAM_ANML_KEY)%>%
  filter(n == 3)

twinnottriplet <- final_filtered_full_calves_data %>%
  filter(CALF_CNT == 3) %>%
  add_count(BRTH_DATE_D, DAM_ANML_KEY)%>%
  filter(n == 2)
  
Removed_nontriplets_final_data <- final_filtered_full_calves_data %>%
  anti_join(twinnottriplet)

twinnottriplet$CALF_CNT[twinnottriplet$CALF_CNT == 3] <- 2
count(twinnottriplet, SEX_CD)

Recoded_nontriplets_final_data <- Removed_nontriplets_final_data %>%
  bind_rows(twinnottriplet)

final_data <- final_data %>%
  filter(!is.na(TWINNING_TYPE))
count(final_data_noNA, HERD_AT_BIRTH)

NA_keys <- anti_join(final_filtered_full_calves_data , final_data_noNA, by = "ANML_KEY")

save(final_data_noNA, NA_keys, file ="Removed NA and NA keys final data.RData")
save(Removed_nontriplets_final_data, Recoded_nontriplets_final_data, file ="Removed and Recoded triplets.RData")

#Ok so an interesting subset but would like to have proportion of births as well as comparison to the control set
#so this is the working out of proportion for the whole set
Total_dam_no <- final_filtered_full_calves_data%>%
  count(DAM_ANML_KEY)%>%
  distinct()

library(dplyr)
library(ggplot2)

freq_by_n <- Total_dam_no %>%
  count(n, name = "freq")

ggplot(freq_by_n, aes(x = n, y = freq)) +
  geom_col(fill = "#3C8DBC") +
  labs(x = "Count per dam (n)", y = "Number of dams",
       title = "Number of dams by count n")

#struggling with how to deal with incomplete triplet sets? Should they be treated as a triplet or as a pair of twins? Trying both

Potential_triplets <- final_filtered_full_calves_data%>%
  select(DAM_ANML_KEY, TOTAL_LACTS, LACT_NUM, CALF_CNT)%>%
  filter(CALF_CNT == 3)

Triplet_dam_count <- Potential_triplets%>%
  add_count(DAM_ANML_KEY)%>%
  filter(n == 3)%>%
  distinct()

Potential_twins <- final_filtered_full_calves_data%>%
  select(DAM_ANML_KEY, TOTAL_LACTS, LACT_NUM, CALF_CNT)%>%
  filter(CALF_CNT == 2)

Twin_dam_count <- Potential_twins%>%
  add_count(DAM_ANML_KEY)%>%
  filter(n >= 2)%>%
  distinct()

overlap <- semi_join(Twin_dam_count, Triplet_dam_count, by = "DAM_ANML_KEY")
special_sample <- final_filtered_full_calves_data%>%
  filter(DAM_ANML_KEY == "")

special_sample2 <- Triplet_dam_count%>%
  filter(DAM_ANML_KEY == "")

Triplet_dam_count <- anti_join(Triplet_dam_count, special_sample, by = "DAM_ANML_KEY")
Triplet_dam_count <- anti_join(Triplet_dam_count, special_sample2, by = "DAM_ANML_KEY")

#There is a double triplet but both have been re listed as twins :_-(

Dam_centric_triplets_offspring_no_proportion <- Triplet_dam_count%>%
  mutate(mult_prop = (n/3) / TOTAL_LACTS)%>%
  mutate(offspring_no = (TOTAL_LACTS - (n/3)) + n)%>%
  distinct()

Dam_centric_twins_offspring_no_proportion <- Twin_dam_count%>%
  mutate(mult_prop = (n/2) / TOTAL_LACTS)%>%
  mutate(offspring_no = (TOTAL_LACTS - (n/2)) + n)%>%
  distinct()

"" <- 
  tibble(
    DAM_ANML_KEY = ,
    TOTAL_LACTS  = 6L,
    mult_prop    = 1/3,
    offspring_no = 9L
  )


Dam_centric_twins <- bind_rows(
  Dam_centric_triplets_offspring_no_proportion,
  Dam_centric_twins_offspring_no_proportion,
  tibble(
    DAM_ANML_KEY = ,
    TOTAL_LACTS  = 6L,
    mult_prop    = 1/3,
    offspring_no = 9L
  ),
  tibble(
    DAM_ANML_KEY = ,
    TOTAL_LACTS  = 5,
    mult_prop    = 2/5,
    offspring_no = 7L  
  )
) 

Dam_centric_twins_distinct <- Dam_centric_twins %>%
  select(DAM_ANML_KEY, mult_prop, TOTAL_LACTS, offspring_no) %>%
  distinct()%>%
  na.omit()


#repeat process for control
Total_dam_no_control <- calf_data_1.2m%>%
  count(DAM_ANML_KEY)%>%
  distinct()

freq_by_n_control <- Total_dam_no_control %>%
  count(n, name = "freq")

ggplot(freq_by_n_control, aes(x = n, y = freq)) +
  geom_col(fill = "#3C8DBC") +
  labs(x = "Count per dam (n)", y = "Number of dams",
       title = "Number of dams by count n")

Dam_centric_control <- calf_data_1.2m%>%
  anti_join(final_calves_data, by = "DAM_ANML_KEY")%>%
  select(DAM_ANML_KEY, TOTAL_LACTS, LACT_NUM, CALF_CNT)%>%
  add_count(DAM_ANML_KEY)%>%
  filter(CALF_CNT == 1)%>%
  mutate(offspring_no = (n*CALF_CNT) +(1 * (TOTAL_LACTS-n)))%>%
  distinct()

Dam_centric_control_distinct <- Dam_centric_control %>%
  select(DAM_ANML_KEY, TOTAL_LACTS, offspring_no) %>%
  distinct()%>%
  na.omit()

save(Dam_centric_twins, Dam_centric_twins_distinct, Dam_centric_control, Dam_centric_control_distinct, file = "Proportion and offspring number calculations updated.RData")

Lactions_vs_births <- ggplot(Dam_centric_twins_distinct, aes(TOTAL_LACTS, mult_prop)) +
  geom_smooth(se = TRUE) +
  labs(
    x = "Total Lactations of Dam",
    y = "Proportion of Twin Births"
  )

Lactions_vs_births + theme_custom()

Lactions_vs_offspring_twin <- ggplot(Dam_centric_twins_distinct, aes(TOTAL_LACTS, offspring_no)) +
  geom_smooth(method = lm) +
  labs(
    x = "Total Lactations of Dam",
    y = "Offspring Number"
  )


fit <- lm(offspring_no ~ TOTAL_LACTS, data = Dam_centric_twins_distinct)
coef_tbl <- broom::tidy(fit)
intercept_est <- coef_tbl %>% filter(term == "(Intercept)") %>% pull(estimate)
slope_est <- coef_tbl %>% filter(term == "TOTAL_LACTS") %>% pull(estimate)
x_anno <- Inf
y_anno <- -Inf
lab <- sprintf("Slope = %.3f  |  Intercept = %.3f", slope_est, intercept_est)

Lactions_vs_offspring_twin +
  theme_custom() +
  annotate("text",
           x = x_anno, y = y_anno,
           label = lab,
           hjust = 1, vjust = 0,
           colour = "black", size = 5)



Lactions_vs_offspring_control <- ggplot(Dam_centric_control_distinct, aes(TOTAL_LACTS, offspring_no)) +
  geom_smooth(method = lm) +
  labs(x = "Total Lactations of Dam", y = "Offspring Number")

fit_ctrl <- lm(offspring_no ~ TOTAL_LACTS, data = Dam_centric_control_distinct)
coef_ctrl <- broom::tidy(fit_ctrl)
intercept_ctrl <- coef_ctrl %>% filter(term == "(Intercept)") %>% pull(estimate)
slope_ctrl <- coef_ctrl %>% filter(term == "TOTAL_LACTS") %>% pull(estimate)
lab_ctrl <- sprintf("Slope = %.3f  |  Intercept = %.3f", slope_ctrl, intercept_ctrl)

Lactions_vs_offspring_control +
  theme_custom() +
  annotate("text",
           x = Inf, y = -Inf,
           label = lab_ctrl,
           hjust = 1, vjust = 0,
           colour = "black", size = 5)

#very small effect from duplicate births, otherwise the same line plus one for multiples having animals

Finality <- final_data%>%
  filter(LACT_NUM == TOTAL_LACTS)%>%
  distinct(DAM_ANML_KEY)

Finality_less1 <- final_data%>%
  filter(LACT_NUM == TOTAL_LACTS)%>%
  filter(LACT_NUM > 1)%>%
  distinct(DAM_ANML_KEY)

Multiples_finality <- semi_join(Finality, Multiple_duplicate_births, by = "DAM_ANML_KEY")

Finality_control <- calf_data_1.2m%>%
  filter(if_all(c(LACT_NUM, TOTAL_LACTS), ~ !is.na(.)))%>%
  filter(LACT_NUM == TOTAL_LACTS)%>%
  distinct(DAM_ANML_KEY)

save(Finality, Finality_less1, Multiples_finality, Finality_control, file = "Finality_data.RData")
