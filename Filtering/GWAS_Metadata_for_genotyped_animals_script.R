#using the lists of animals for which genotyping is actually available to get metadata
library(dplyr)
library(readr)

control_ids <- readr::read_lines("control_aks.txt")
dz_ids <- readr::read_lines("dz_aks.txt")
mz_ids <- readr::read_lines("mz_aks.txt")
triplet_ids <- readr::read_lines("triplet_aks.txt")
Dams_control_ids <- readr::read_lines("Dams_control_new.txt")
Dams_dz_ids <- readr::read_lines("Dams_dz_affected.txt")
Dams_mz_ids <- readr::read_lines("Dams_mz_affected.txt")

overlap_dams_control_lact_keys <- Lact_keys_dam%>%
  semi_join(control_1.2, by = ("DAM_ANML_KEY"="DAM_ANML_KEY"))

Dams_mz_metadata <- final_data %>%
  semi_join(overlap_dams_control_MZ)%>%
  select(DAM_ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(Dams_mz_metadata, "Dams_mz_metadata.csv")

Dams_dz_metadata <- final_data %>%
  semi_join(overlap_dams_control_DZ)%>%
  select(DAM_ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(Dams_dz_metadata, "Dams_dz_metadata.csv")

Dams_control_metadata <- control_1.2 %>%
  filter(DAM_ANML_KEY %in% Dams_control_ids)%>%
  select(DAM_ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(Dams_control_metadata, "Dams_control_metadata.csv")

mz_metadata <- final_data %>%
  filter(ANML_KEY %in% mz_ids)%>%
  select(ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(mz_metadata, "mz_metadata.csv")

dz_metadata <- final_data %>%
  filter(ANML_KEY %in% dz_ids)%>%
  select(ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(dz_metadata, "dz_metadata.csv")

triplet_metadata <- final_data %>%
  filter(ANML_KEY %in% triplet_ids)%>%
  select(ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(triplet_metadata, "triplet_metadata.csv")

control_metadata <- control_1.2 %>%
  filter(ANML_KEY %in% control_ids)%>%
  select(ANML_KEY, HERD_AT_BIRTH, BRTH_DATE_D)%>%
  distinct()

write_csv(control_metadata, "control_metadata.csv")

save(Dams_mz_metadata,Dams_dz_metadata,Dams_control_metadata,mz_metadata,dz_metadata,triplet_metadata,control_metadata, file = "Metadata_appended_Dams_and_twins.RData" )

lac_to_go_mz <- Sex_recoded %>%
  inner_join(mz_metadata, by = "ANML_KEY")

covariates_mz <- Lact_keys_calf %>%
  inner_join(lac_to_go_mz, by = c("ANML_KEY", "BRTH_DATE_D")) %>%
  select(ANML_KEY, SEX_REC, Lact_key, HERD_AT_BIRTH, BRTH_DATE_D)

lac_to_go_dz <- Sex_recoded %>%
  inner_join(dz_metadata, by = "ANML_KEY")

covariates_dz <- Lact_keys_calf %>%
  inner_join(lac_to_go_dz, by = c("ANML_KEY", "BRTH_DATE_D")) %>%
  select(ANML_KEY, SEX_REC, Lact_key, HERD_AT_BIRTH, BRTH_DATE_D)

covariates_dz_dams <- Lact_keys_dam %>%
  inner_join(Dams_dz_metadata, by = c("DAM_ANML_KEY", "BRTH_DATE_D")) %>%
  select(DAM_ANML_KEY, Lact_key, HERD_AT_BIRTH, BRTH_DATE_D)

covariates_mz_dams <- Lact_keys_dam %>%
  inner_join(Dams_mz_metadata, by = c("DAM_ANML_KEY", "BRTH_DATE_D")) %>%
  select(DAM_ANML_KEY, Lact_key, HERD_AT_BIRTH, BRTH_DATE_D)

covariates_control <- Lact_keys_control %>%
  inner_join(Sex_recoded_control, by = c("ANML_KEY", "BRTH_DATE_D", "HERD_AT_BIRTH"))%>%
  select(ANML_KEY, SEX_REC, Lact_key, HERD_AT_BIRTH, BRTH_DATE_D)

covariates_control_dam <- Lact_keys_control_dam %>%
  inner_join(Sex_recoded_control, by = c("DAM_ANML_KEY", "BRTH_DATE_D"))%>%
  select(DAM_ANML_KEY, SEX_REC, Lact_key, HERD_AT_BIRTH, BRTH_DATE_D)

write_tsv(covariates_mz, "Fac_cov_mz.tsv")
write_tsv(covariates_dz, "Fac_cov_dz.tsv")
write_tsv(covariates_mz_dams, "Fac_cov_mz_dams.tsv")
write_tsv(covariates_dz_dams, "Fac_cov_dz_dams.tsv")
write_tsv(covariates_control, "Fac_cov_control.tsv")
write_tsv(covariates_control_dam, "Fac_cov_control_dams.tsv")

con_covariates_control_dam <- control_1.2_keys_data %>%
  rename(DAM_ANML_KEY = AnimalDKey) %>%
  inner_join(
    Sex_recoded_control,
    by = "DAM_ANML_KEY"
  ) %>%
  select(DAM_ANML_KEY, BRTH_DATE_D, breed_prop_HOL, breed_prop_FRI, breed_prop_JER)

con_covariates_dz_dam <- final_keys_data %>%
  rename(DAM_ANML_KEY = AnimalDKey) %>%
  inner_join(
    covariates_dz_dams,
    by = "DAM_ANML_KEY"
  ) %>%
  select(DAM_ANML_KEY, BRTH_DATE_D, breed_prop_HOL, breed_prop_FRI, breed_prop_JER)

con_covariates_mz_dam <- final_keys_data %>%
  rename(DAM_ANML_KEY = AnimalDKey) %>%
  inner_join(
    Dams_mz_metadata,
    by = "DAM_ANML_KEY"
  ) %>%
  select(DAM_ANML_KEY, BRTH_DATE_D, breed_prop_HOL, breed_prop_FRI, breed_prop_JER)

con_covariates_mz<- final_keys_data %>%
  inner_join(mz_metadata, by = "ANML_KEY") %>%
  select(ANML_KEY, BRTH_DATE_D, breed_prop_HOL, breed_prop_FRI, breed_prop_JER)

con_covariates_dz<- final_keys_data %>%
  inner_join(dz_metadata, by = "ANML_KEY") %>%
  select(ANML_KEY, BRTH_DATE_D, breed_prop_HOL, breed_prop_FRI, breed_prop_JER)

con_covariates_control<- control_1.2_keys_data %>%
  inner_join(control_metadata, by = "ANML_KEY") %>%
  select(ANML_KEY, BRTH_DATE_D, breed_prop_HOL, breed_prop_FRI, breed_prop_JER)

write_tsv(con_covariates_mz, "Con_cov_mz.tsv")
write_tsv(con_covariates_dz, "Con_cov_dz.tsv")
write_tsv(con_covariates_control, "Con_cov_con.tsv")


library(dplyr)

data <- data %>%
  mutate(FID = DAM_ANML_KEY)%>%
  select(FID, DAM_ANML_KEY, breed_prop_HOL, breed_prop_FRI, breed_prop_JER, breed_prop_RDC, breed_prop_OTH)%>%
  rename(IID = DAM_ANML_KEY)

mz_data <- data%>%
  anti_join(dz_dams_keys, by = c("FID" = "DAM_ANML_KEY"))
dz_data <- data%>%
  anti_join(mz_dams_keys, by = c("FID" = "DAM_ANML_KEY"))

write_tsv(dz_data, "Con_cov_con_dams_dz.tsv")
write_tsv(mz_data, "Con_cov_con_dams_mz.tsv")

# Check number of rows in each table
nrow(final_keys_data)
nrow(Dams_dz_metadata)

# Check number of unique keys in each table
length(unique(final_keys_data$ANML_KEY))
length(unique(Dams_dz_metadata$DAM_ANML_KEY))  # or AnimalDKey if that's the column name

# Check intersection size
length(intersect(Dams_control_metadata$DAM_ANML_KEY, control_metadata$ANML_KEY))

distinct(Dams_control_metadata, DAM_ANML_KEY)

dz_dams_keys <- covariates_dz_dams %>% select("DAM_ANML_KEY")
mz_dams_keys <- covariates_mz_dams %>% select("DAM_ANML_KEY")
control_dams_keys <- Dams_control_metadata %>% select("DAM_ANML_KEY")

Dam_breed_keys <- bind_rows(dz_dams_keys, mz_dams_keys, control_dams_keys)%>%
  unique()
write_csv(Dam_breed_keys, file = "Dam_breed_keys.txt")

write_tsv(mz_dams_keys, file = "mz_dam_breed_keys.txt")
write_tsv(dz_dams_keys, file = "dz_dam_breed_keys.txt")


length(unique(control_1.2$HERD_AT_BIRTH))

