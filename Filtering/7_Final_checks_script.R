count(final_data, HERD_AT_BIRTH)
count(combined_6m_plotting_top3, TWINNING_TYPE, CALF_BREED_GROUP)

count(final_data_noNA, TWINNING_TYPE, CALF_CNT)
weirdos <- final_data_noNA %>%
  filter(TWINNING_TYPE == "MZ") %>%
  filter(CALF_CNT == 3)

double_weirdos <- final_data_noNA %>%
  count(BRTH_DATE_D, DAM_ANML_KEY, CALF_CNT)%>%
  filter(CALF_CNT == 2)
double_weirdos <- double_weirdos %>%
  filter(n == 1)
interesting_double_dams <- final_data_noNA %>%
  semi_join(double_weirdos, by = c("BRTH_DATE_D", "DAM_ANML_KEY"))

triple_weirdos <- final_data_noNA %>%
  count(BRTH_DATE_D, DAM_ANML_KEY, CALF_CNT)%>%
  filter(CALF_CNT == 3)
interesting_DAMs<- final_data_noNA %>%
  filter(DAM_ANML_KEY == c())

final_data <- anti_join(final_data_noNA, interesting_DAMs)
final_data <- anti_join(final_data, interesting_double_dams)
save(final_data, file = "Filtered final data.RData" )

count(final_data, TWINNING_TYPE)
count(final_data, SEX_CD)
count(final_data, SIRE_ANML_KEY)
count(final_data, DAM_ANML_KEY)
count(final_data, HERD_AT_BIRTH)
count(final_data, FATE_CD)
count(combined_6m_plotting_top3, CALF_BREED_GROUP, TWINNING_TYPE)
filter(combined_6m_plotting, source == "final_calves_data_6m") %>%
  count(FATE_CD)

save()