# ============================================================
# 02 — MAIN STUDY: pivot wide + agregados de blocos repetidos
# ============================================================

# Helper para agregar blocos repetidos (1 linha por participante)
agg_block <- function(df, block, name) {
  df |>
    filter(data_block == block) |>
    count(pat_ide, name = name)
}

main_study <- main_study |>
  mutate(
    event_short = str_remove(redcap_event_name, "_arm_[0-9]+$"),
    data_block  = paste0(event_short, "_",
                         coalesce(redcap_repeat_instrument, "main"))
  )

table(main_study$data_block, useNA = "ifany")

main_study_wide <- main_study |>
  filter(str_ends(data_block, "_main")) |>
  pivot_wider(
    id_cols     = c(pat_ide, redcap_data_access_group),
    names_from  = event_short,
    values_from = -c(pat_ide, redcap_data_access_group, redcap_event_name,
                     event_short, data_block, starts_with("redcap_"))
  ) |>
  select(where(~ !all(is.na(.x))))

message("main_study_wide: ", nrow(main_study_wide), " participantes")
stopifnot(sum(duplicated(main_study_wide$pat_ide)) == 0)

# Agregados dos blocos repetidos
main_study_wide <- main_study_wide |>
  left_join(agg_block(main_study, "day_0_xpert_mtbrif", "n_xpert"),      by = "pat_ide") |>
  left_join(agg_block(main_study, "day_0_chest_xray",   "n_cxr_d0"),     by = "pat_ide") |>
  left_join(agg_block(main_study, "day_7_chest_xray",   "n_cxr_d7"),     by = "pat_ide") |>
  left_join(agg_block(main_study, "day_0_biobank",      "n_biobank_d0"), by = "pat_ide") |>
  left_join(agg_block(main_study, "day_7_biobank",      "n_biobank_d7"), by = "pat_ide") |>
  left_join(agg_block(main_study, "additional_form_serious_adverse_event_1",
                      "n_sae"), by = "pat_ide")

stopifnot(sum(duplicated(main_study_wide$pat_ide)) == 0)