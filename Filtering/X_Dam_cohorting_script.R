library(readr)
library(dplyr)

Dam_dz_lac <- read_tsv("Fac_cov_con_dz_dams.tsv")

Dam_dz_lac_filtered <- Dam_dz_lac %>%
  group_by(IID) %>%
  slice_max(order_by = Lact_key, n = 1, with_ties = FALSE) %>%
  ungroup()

dz_breed_keys <- read_table("dz_dam_breed_keys.txt")

dz_twin_dams_lac <- Dam_dz_lac%>%
  semi_join(dz_breed_keys, by= c("IID" = "DAM_ANML_KEY"))

dz_twin_dams_lac_filtered <- dz_twin_dams_lac %>%
  group_by(IID) %>%
  slice_min(order_by = Lact_key, n = 1, with_ties = FALSE) %>%
  ungroup()

Dam_dz_lac_filtered_no_twins <- Dam_dz_lac_filtered%>%
  anti_join(dz_breed_keys, by= c("IID" = "DAM_ANML_KEY"))

Lackey_reordered_dz <- bind_rows(dz_twin_dams_lac_filtered, Dam_dz_lac_filtered_no_twins)

Dam_mz_lac <- read_tsv("Fac_cov_con_mz_dams.tsv")

Dam_mz_lac_filtered <- Dam_mz_lac %>%
  group_by(IID) %>%
  slice_max(order_by = Lact_key, n = 1, with_ties = FALSE) %>%
  ungroup()

mz_breed_keys <- read_table("mz_dam_breed_keys.txt")

mz_twin_dams_lac <- Dam_mz_lac%>%
  semi_join(mz_breed_keys, by= c("IID" = "DAM_ANML_KEY"))

mz_twin_dams_lac_filtered <- mz_twin_dams_lac %>%
  group_by(IID) %>%
  slice_min(order_by = Lact_key, n = 1, with_ties = FALSE) %>%
  ungroup()

Dam_mz_lac_filtered_no_twins <- Dam_mz_lac_filtered%>%
  anti_join(mz_breed_keys, by= c("IID" = "DAM_ANML_KEY"))

Lackey_reordered_mz <- bind_rows(mz_twin_dams_lac_filtered, Dam_mz_lac_filtered_no_twins)

write_tsv(Lackey_reordered_dz, file = "Fac_cov_con_dz_dams.tsv")
write_tsv(Lackey_reordered_mz, file = "Fac_cov_con_mz_dams.tsv")

Dam_dz_con <- read_tsv("Con_cov_con_dams_dz.tsv")

Dam_dz_con_filtered <- Dam_dz_con %>%
  distinct()

Dam_mz_con <- read_tsv("Con_cov_con_dams_mz.tsv")

Dam_mz_con_filtered <- Dam_mz_con %>%
  distinct()
