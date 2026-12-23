# ############################################################
# 05 — CHECKS E OUTPUTS AGREGADOS (sem IDs)
# ############################################################

# ------------------------------------------------------------------
# 5.1 Categóricas
# ------------------------------------------------------------------
table(main_study_wide$enr_gen_day_0, useNA = "ifany")
table(main_study_wide$country,       useNA = "ifany")
table(main_study_wide$diag_class,    useNA = "ifany")
table(main_study_wide$whzsc,         useNA = "ifany")
table(main_study_wide$previous_tb,   useNA = "ifany")
table(main_study_wide$bcg,           useNA = "ifany")
table(main_study_wide$hiv_reported,  useNA = "ifany")
table(main_study_wide$malnutrition_combined, useNA = "ifany")

# ------------------------------------------------------------------
# 5.2 Validação de idade (agregado)
# ------------------------------------------------------------------
main_study_wide |>
  count(age_validation, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

main_study_wide |>
  summarise(
    n_available = sum(!is.na(age_years)),
    n_missing   = sum(is.na(age_years)),
    min_age     = min(age_years, na.rm = TRUE),
    median_age  = median(age_years, na.rm = TRUE),
    mean_age    = mean(age_years, na.rm = TRUE),
    max_age     = max(age_years, na.rm = TRUE)
  )

main_study_wide |>
  count(age_group, .drop = FALSE, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# Outliers de idade — contagem por país (SEM IDs)
main_study_wide |>
  filter(age_validation %in% c("Invalid age", "Outside eligibility age")) |>
  count(country, age_validation, name = "n")

# ------------------------------------------------------------------
# 5.3 Tratamento e pesos (agregado)
# ------------------------------------------------------------------
table(main_study_wide$treated, useNA = "ifany")
table(cohort_wide$treated,     useNA = "ifany")
table(cohort_wide$weight,      useNA = "ifany")

# Origem do tratamento (agregado)
main_study_wide |>
  mutate(
    source = case_when(
      (tbt_trt_day_0 %in% c(1,2,9)) &
        !(tbt_trt_day_7 %in% c(1,2,9)) &
        !(tbt_trt_additional_form %in% c(1,2,9)) ~ "day 0 only",
      !(tbt_trt_day_0 %in% c(1,2,9)) &
        (tbt_trt_day_7 %in% c(1,2,9)) &
        !(tbt_trt_additional_form %in% c(1,2,9)) ~ "day 7 only",
      !(tbt_trt_day_0 %in% c(1,2,9)) &
        !(tbt_trt_day_7 %in% c(1,2,9)) &
        (tbt_trt_additional_form %in% c(1,2,9)) ~ "additional only",
      (tbt_trt_day_0 %in% c(1,2,9)) &
        (tbt_trt_day_7 %in% c(1,2,9)) ~ "day 0 + day 7",
      (tbt_trt_day_0 %in% c(1,2,9)) &
        (tbt_trt_additional_form %in% c(1,2,9)) ~ "day 0 + additional",
      (tbt_trt_day_7 %in% c(1,2,9)) &
        (tbt_trt_additional_form %in% c(1,2,9)) ~ "day 7 + additional",
      TRUE ~ "no treatment"
    )
  ) |>
  count(source, name = "n") |>
  arrange(desc(n))

# Recuperação populacional
n_main     <- nrow(main_study_wide)
n_weighted <- sum(cohort_wide$weight, na.rm = TRUE)
data.frame(
  population      = n_main,
  weighted_cohort = n_weighted,
  ratio           = round(n_weighted / n_main, 3)
)

# ------------------------------------------------------------------
# 5.4 Composição da coorte por país (SEM IDs)
# ------------------------------------------------------------------
q2 <- main_study_wide |>
  count(country, treated, name = "n_main") |>
  tidyr::pivot_wider(names_from = treated, values_from = n_main,
                     names_prefix = "n_main_") |>
  left_join(
    cohort_wide |>
      count(country, treated, name = "n_cohort") |>
      tidyr::pivot_wider(names_from = treated, values_from = n_cohort,
                         names_prefix = "n_cohort_"),
    by = "country"
  ) |>
  mutate(
    frac_untreated = round(n_cohort_FALSE / n_main_FALSE, 3),
    frac_treated   = round(n_cohort_TRUE  / n_main_TRUE,  3)
  )

print(q2)
write.csv(q2, file = file.path(output_dir, "qc_cohort_composition_by_country.csv"),
          row.names = FALSE)

# ------------------------------------------------------------------
# 5.5 Inconsistências tratamento vs decisão clínica (agregado)
# ------------------------------------------------------------------
table(main_study_wide$tbt_trt_day_0,
      main_study_wide$ini_aft_dec_day_0,
      useNA = "ifany")

q1_summary <- main_study_wide |>
  filter(
    (tbt_trt_day_0 %in% c(1, 2, 9) & ini_aft_dec_day_0 == 0) |
      (is.na(tbt_trt_day_0) & ini_aft_dec_day_0 == 1) |
      (is.na(tbt_trt_day_0) & is.na(ini_aft_dec_day_0))
  ) |>
  mutate(
    inconsistency_type = case_when(
      tbt_trt_day_0 %in% c(1, 2, 9) & ini_aft_dec_day_0 == 0 ~ "A: treated but decision = no TB",
      is.na(tbt_trt_day_0) & ini_aft_dec_day_0 == 1           ~ "B: decision = treat but no treatment",
      is.na(tbt_trt_day_0) & is.na(ini_aft_dec_day_0)         ~ "C: missing in both",
      TRUE ~ NA_character_
    )
  ) |>
  count(inconsistency_type, country, name = "n")

print(q1_summary)
write.csv(q1_summary,
          file = file.path(output_dir, "qc_treatment_decision_inconsistencies.csv"),
          row.names = FALSE)

# ------------------------------------------------------------------
# 5.6 Tratados não selecionados para a coorte (agregado)
# ------------------------------------------------------------------
missing_treated_summary <- main_study_wide |>
  filter(treated == TRUE) |>
  anti_join(cohort_wide |> select(pat_ide), by = "pat_ide") |>
  count(country, name = "n_missing_treated")

print(missing_treated_summary)
write.csv(missing_treated_summary,
          file = file.path(output_dir, "qc_missing_treated_by_country.csv"),
          row.names = FALSE)

# ------------------------------------------------------------------
# 5.7 Verificações finais de integridade
# ------------------------------------------------------------------
stopifnot(all(cohort_wide$pat_ide %in% main_study_wide$pat_ide))
stopifnot(sum(duplicated(main_study_wide$pat_ide)) == 0)
stopifnot(sum(duplicated(cohort_wide$pat_ide)) == 0)

colSums(is.na(main_study_wide[, c("country", "age_years", "enr_gen_day_0",
                                  "diag_class", "malnutrition_combined")]))

message("Todos os checks concluídos. Outputs em: ", output_dir)