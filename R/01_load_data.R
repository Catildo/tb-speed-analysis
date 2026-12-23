# ============================================================
# 01 — LEITURA DE DADOS + CHECKS DE ESTRUTURA
# ============================================================

cohort     <- read_csv(source1, show_col_types = FALSE)
main_study <- read_csv(source2, show_col_types = FALSE)

message("main_study: ", nrow(main_study), " linhas")
message("cohort:     ", nrow(cohort), " linhas")

# Eventos por estudo
table(main_study$redcap_event_name)
table(cohort$redcap_event_name)

# Contagens por instrumento repetido (main study)
sum(main_study$redcap_event_name == "day_0_arm_1", na.rm = TRUE)
sum(main_study$redcap_repeat_instrument == "chest_xray",   na.rm = TRUE)
sum(main_study$redcap_repeat_instrument == "biobank",      na.rm = TRUE)
sum(main_study$redcap_repeat_instrument == "xpert_mtbrif", na.rm = TRUE)

table(main_study$redcap_event_name,
      main_study$redcap_repeat_instrument,
      useNA = "ifany")

main_study |>
  filter(redcap_event_name == "day_0_arm_1") |>
  count(redcap_repeat_instrument)