# ############################################################
# 03 — COHORT: pivot wide + agregados de blocos repetidos
# ############################################################

cohort <- cohort |>
  mutate(
    event_short = str_remove(redcap_event_name, "_arm_[0-9]+$"),
    data_block  = paste0(event_short, "_",
                         coalesce(redcap_repeat_instrument, "cohort"))
  )

table(cohort$data_block, useNA = "ifany")

cohort_wide <- cohort |>
  filter(str_ends(data_block, "_cohort")) |>
  pivot_wider(
    id_cols     = c(pat_ide, redcap_data_access_group),
    names_from  = event_short,
    values_from = -c(pat_ide, redcap_data_access_group, redcap_event_name,
                     event_short, data_block, starts_with("redcap_"))
  ) |>
  select(where(~ !all(is.na(.x))))

message("cohort_wide: ", nrow(cohort_wide), " participantes")

# Agregados (CXR e biobank por visita)
cohort_wide <- cohort_wide |>
  left_join(agg_block(cohort, "m0_chest_xray", "n_cxr_m0"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m2_chest_xray", "n_cxr_m2"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m4_chest_xray", "n_cxr_m4"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m6_chest_xray", "n_cxr_m6"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m0_biobank",    "n_biobank_m0"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m2_biobank",    "n_biobank_m2"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m4_biobank",    "n_biobank_m4"), by = "pat_ide") |>
  left_join(agg_block(cohort, "m6_biobank",    "n_biobank_m6"), by = "pat_ide")

stopifnot(sum(duplicated(cohort_wide$pat_ide)) == 0)

# Indicador de coorte
main_study_wide <- main_study_wide |> mutate(in_cohort = 0)
cohort_wide     <- cohort_wide     |> mutate(in_cohort = 1)

message("Em ambos os estudos: ",
        length(intersect(main_study_wide$pat_ide, cohort_wide$pat_ide)))