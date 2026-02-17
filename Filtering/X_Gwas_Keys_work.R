#Need to have final data and 1.2 data loaded. Investigates Twinning and triplets in the dataset. Currently saves as .txt files but have since worked out this does not work, so would need to edit if using in future.

final_overlap <- anti_join(final_data, Recoded_nontriplets_final_data, by = "ANML_KEY")

MZ_Twins <- final_data %>%
  filter(TWINNING_TYPE == "MZ")%>%
  select(ANML_KEY)%>%
  rename(MZ_Twin_Keys = ANML_KEY)

DZ_Twins <- final_data %>%
  filter(TWINNING_TYPE == "DZ")%>%
  select(ANML_KEY)%>%
  rename(DZ_Twin_Keys = ANML_KEY)

recoded_triplets <- anti_join(Recoded_nontriplets_final_data, Removed_nontriplets_final_data)
recoded_triplets <- recoded_triplets %>%
  select(ANML_KEY)%>%
  rename(Recoded_triplet_Keys = ANML_KEY)

removed_nontriplets <- Removed_nontriplets_final_data %>%
  select(ANML_KEY)%>%
  rename(Removed_triplet_Keys = ANML_KEY)

Control_keys <- control_1.2 %>%
  select(ANML_KEY)

Triplets <- final_data %>%
  filter(CALF_CNT == 3)%>%
  select(ANML_KEY)%>%
  rename(Triplet_Keys = ANML_KEY)

Final_data_keys <- final_data %>%
  select(ANML_KEY)

Multi_triplet <- final_data %>%
  count(DAM_ANML_KEY)%>%
  filter(n >3)

Multi_dams <- final_data %>%
  filter(DAM_ANML_KEY == "32263470")

Clean_control <- anti_join(final_data_noNA, final_data, by = "ANML_KEY")
write_csv(Clean_control, file='aks_to_remove.txt')
  
write_csv(DZ_Twins, file = "DZ_Twins.txt")
write_csv(MZ_Twins, file = "MZ_Twins.txt")
write_csv(recoded_triplets, file = "Recoded_Triplets.txt")
write_csv(removed_nontriplets, file = "Removed_Triplets.txt")
write_csv(Control_keys, file = "1.2_Control_keys.txt")
write_csv(Triplets, file = "Triplets.txt")
write_csv(Final_data_keys, file ="Final_data_keys.txt")

Dams_twins2 <- final_data %>%
  select(DAM_ANML_KEY)%>%
  distinct() %>%
  rename(Dam_Twins_Keys = DAM_ANML_KEY)

Non_overlap_dams <- anti_join(Dams_twins2, Dams_twins, by = "Dam_Twins_Keys")
Non_overlap_dams_info <- semi_join(final_data, Non_overlap_dams, by = c("DAM_ANML_KEY" = "Dam_Twins_Keys"))

Dams_control2 <- filtered_calf_data_1.2 %>%
  select(DAM_ANML_KEY)%>%
  distinct()%>%
  rename(Dam_control_Keys = DAM_ANML_KEY)

repeat_controls <- filtered_calf_data_1.2 %>%
  count(DAM_ANML_KEY)%>%
  filter(n >= 2)%>%
  select(DAM_ANML_KEY)%>%
  distinct()%>%
  rename(Dam_control_Keys = DAM_ANML_KEY)

Dams_MZ <- final_data %>%
  filter(TWINNING_TYPE == "MZ")%>%
  select(DAM_ANML_KEY)%>%
  distinct() %>%
  rename(Dam_MZ_Keys = DAM_ANML_KEY)

Dams_DZ <- final_data %>%
  filter(TWINNING_TYPE == "DZ")%>%
  select(DAM_ANML_KEY)%>%
  distinct() %>%
  rename(Dam_DZ_Keys = DAM_ANML_KEY)

Dams_Triple <- final_data %>%
  filter(CALF_CNT == 3)%>%
  select(DAM_ANML_KEY)%>%
  distinct() %>%
  rename(Dam_Triple_Keys = DAM_ANML_KEY)

write_csv(repeat_controls, file = "Dams_control.csv")
write_csv(Dams_twins2, file = "Dams_twins.csv")
write_csv(Dams_DZ, file ="Dams_DZ.csv")
write_csv(Dams_MZ, file ="Dams_MZ.txt")
write_csv(Dams_Triple, file = "Dams_Triple.txt")

library(dplyr)

Lact_keys <- final_data %>%
  mutate(
    Lact_key = case_when(
      LACT_NUM == 1        ~ 0L,
      LACT_NUM == 2        ~ 1L,
      LACT_NUM == 3        ~ 2L,
      LACT_NUM >= 4        ~ 3L,
      TRUE                 ~ NA_integer_  # fallback for unexpected values
    )
  )
Lact_keys_dam <- Lact_keys %>%
  select(DAM_ANML_KEY, Lact_key, BRTH_DATE_D)%>%
  distinct()

Lact_keys_calf <- Lact_keys %>%
  select(ANML_KEY, Lact_key, BRTH_DATE_D)%>%
  distinct()

Lact_keys_control <- control_1.2 %>%
  mutate(
    Lact_key = case_when(
      LACT_NUM == 1        ~ 0L,
      LACT_NUM == 2        ~ 1L,
      LACT_NUM == 3        ~ 2L,
      LACT_NUM >= 4        ~ 3L,
      TRUE                 ~ NA_integer_  # fallback for unexpected values
    )
  )

Lact_keys_control_dam <- Lact_keys_control %>%
  select(DAM_ANML_KEY,Lact_key, BRTH_DATE_D)%>%
  distinct()

Lact_keys_control_calf <- Lact_keys_control %>%
  select(ANML_KEY,Lact_key, BRTH_DATE_D)%>%
  distinct()

write_csv(Lact_keys_dam, file = "Lact_keys_dam.csv")
write_csv(Lact_keys_control_dam, file = "Lact_keys_control_dam.csv")
write_csv(Lact_keys_calf, file = "Lact_keys_calf.csv")
write_csv(Lact_keys_control_calf, file = "Lact_keys_control_calf.csv")

No._of_off <- final_data %>%
  filter(CALF_CNT == 3) #%>%
  select(DAM_ANML_KEY) %>%
  distinct()

Non_triplet_dams <- final_data %>%
  filter(DAM_ANML_KEY == "")
  
Dams_Triple <- anti_join(Dams_Triple, Non_triplet_dams, by = c("Dam_Triple_Keys"= "DAM_ANML_KEY"))

filtered_6m_sample <- combined_6m_plotting %>%
  anti_join(final_data, by = "ANML_KEY")


Sex_recoded <- final_data %>%
  mutate(SEX_REC = case_when(
    SEX_CD == "M" ~ 1,
    SEX_CD == "F" ~ 2,
    TRUE ~ NA_integer_))
Sex_recoded <- Sex_recoded %>%
  select(ANML_KEY, SEX_REC, DAM_ANML_KEY)

Sex_recoded_control <- control_1.2 %>%
  mutate(SEX_REC = case_when(
    SEX_CD == "M" ~ 1,
    SEX_CD == "F" ~ 2,
    TRUE ~ NA_integer_))


write_csv(Sex_recoded, "Sex_recoded.csv")

Breed_props <- final_data%>%
  select(ANML_KEY, breed_prop_FRI, breed_prop_HOL, breed_prop_JER, breed_prop_OTH, breed_prop_RDC)

Sires <- combined_6m_plotting %>%
  count(combined_6m_plotting, SIRE_ANML_KEY))
  
Sires_select <- Sires %>%
  filter(n > 20000)

Sires_select_twins <- final_data %>%
  semi_join(Sires_select, by = "SIRE_ANML_KEY")

Sires_select_twins_counts <- Sires_select_twins %>%
  count(SIRE_ANML_KEY) %>%
  rename("twin_count" = "n")

Sires_select <- Sires_select%>%
  inner_join(Sires_select_twins_counts, by = "SIRE_ANML_KEY")

Sires_select <- Sires_select%>%    
  mutate("Proportion" = twin_count/n)

write_csv(Sires_select, file = "Top_sires_twin_rate.csv")

Breed_props <- final_keys_data %>%
  filter(!if_all(3:7, is.na))

Breed_props_control <- control_1.2_keys_data %>%
  filter(!if_all(3:7, is.na))

Breed_props_control_dams <- Breed_props_control %>%
  filter("AnimalDKEY" %in% Dams_control_ids)

Breed_props_control <- Breed_props_control %>%
  filter(ANML_KEY %in% control_ids)

Breed_props_dz_dams <- Breed_props %>%
  filter(AnimalDKEY %in% Dams_dz_ids)

Breed_props_mz_dams <- Breed_props %>%
  filter(AnimalDKEY %in% Dams_mz_ids)  

Breed_props_dz <- Breed_props %>%
  filter(ANML_KEY %in% dz_ids)

Breed_props_mz <- Breed_props %>%
  filter(ANML_KEY %in% mz_ids)
