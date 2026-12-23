# ############################################################
# 04 — VARIÁVEIS DERIVADAS
# ############################################################

# ------------------------------------------------------------------
# 4.1 Categóricas simples
# ------------------------------------------------------------------
main_study_wide <- main_study_wide |>
  mutate(
    enr_gen_day_0 = factor(enr_gen_day_0, levels = c("1", "2"),
                           labels = c("Male", "Female")),
    country = factor(
      redcap_data_access_group,
      levels = c("ci", "cm", "kh", "mz", "sl", "ug_epicentre"),
      labels = c("Ivory Coast", "Cameroon", "Cambodia", "Mozambique",
                 "Sierra Leone", "Uganda")
    ),
    cough_d0       = factor(enr_cou_day_0, levels = c("0", "1"), labels = c("No", "Yes")),
    fever_d0       = factor(enr_fev_day_0, levels = c("0", "1"), labels = c("No", "Yes")),
    wgt_loss_d0    = factor(enr_wgt_day_0, levels = c("0", "1"), labels = c("No", "Yes")),
    his_contact_d0 = factor(enr_his_day_0, levels = c("0", "1"), labels = c("No", "Yes")),
    previous_tb    = factor(ini_med_tub_day_0, levels = c("0", "1", "9"),
                            labels = c("No", "Yes", "Unknown")),
    bcg            = factor(ini_med_imm_day_0, levels = c("0", "1", "9"),
                            labels = c("No", "Yes", "Unknown")),
    hiv_reported = factor(
      case_when(
        grepl("HIV|VIH", ini_med_com_spe_day_0, ignore.case = TRUE) ~ "Reported",
        is.na(ini_med_com_spe_day_0)                               ~ "Not reported",
        TRUE                                                       ~ "Not reported"
      ),
      levels = c("Reported", "Not reported")
    )
  )

cohort_wide <- cohort_wide |>
  mutate(
    country = factor(
      redcap_data_access_group,
      levels = c("ci", "cm", "kh", "mz", "sl", "ug_epicentre"),
      labels = c("Ivory Coast", "Cameroon", "Cambodia", "Mozambique",
                 "Sierra Leone", "Uganda")
    )
  )

# ------------------------------------------------------------------
# 4.2 Xpert: resultado agregado 
# ------------------------------------------------------------------
xpert_long <- main_study |>
  filter(data_block == "day_0_xpert_mtbrif")

xpert_res_wide <- xpert_long |>
  group_by(pat_ide) |>
  summarise(
    xpe_res_day_0 = case_when(
      any(xpe_res %in% c(1, 2, 3, 4), na.rm = TRUE) ~ 1,
      any(xpe_res == 5,               na.rm = TRUE) ~ 5,
      any(xpe_res == 0,               na.rm = TRUE) ~ 0,
      TRUE ~ NA_real_
    ),
    n_xpert_check = n(),
    .groups = "drop"
  )

main_study_wide <- main_study_wide |>
  left_join(xpert_res_wide, by = "pat_ide") |>
  select(-n_xpert_check)

main_study_wide <- main_study_wide |>
  mutate(
    diag_class = factor(
      case_when(
        xpe_res_day_0 %in% c(1, 2, 3, 4) ~ "Confirmed",
        xpe_res_day_0 == 0               ~ "Unconfirmed",
        xpe_res_day_0 == 5               ~ "Unlikely",
        TRUE                             ~ NA_character_
      ),
      levels = c("Confirmed", "Unconfirmed", "Unlikely")
    )
  )

# ------------------------------------------------------------------
# 4.3 Idade: cálculo, validação e grupos
# ------------------------------------------------------------------
main_study_wide <- main_study_wide |>
  mutate(
    birth_year          = suppressWarnings(as.numeric(as.character(enr_bir_yea_day_0))),
    birth_month         = suppressWarnings(as.numeric(as.character(enr_bir_mon_day_0))),
    reported_age_months = suppressWarnings(as.numeric(as.character(enr_age_mon_day_0))),
    reported_age_years  = suppressWarnings(as.numeric(as.character(enr_age_yea_day_0))),
    
    enrollment_date = if (inherits(enr_con_dat_day_0, "Date")) {
      enr_con_dat_day_0
    } else {
      mdy(as.character(enr_con_dat_day_0), quiet = TRUE)
    },
    
    dob_unknown       = coalesce(as.character(enr_bir_unk_day_0) == "1", FALSE),
    dob_flag_conflict = dob_unknown & (!is.na(birth_year) | !is.na(birth_month)),
    valid_age_months  = !is.na(reported_age_months) & between(reported_age_months, 0, 179),
    valid_age_years   = !is.na(reported_age_years)  & between(reported_age_years, 0, 15),
    
    age_source = case_when(
      dob_unknown & valid_age_months                    ~ "Reported months",
      dob_unknown & !valid_age_months & valid_age_years ~ "Reported years",
      !dob_unknown & !is.na(birth_year)                 ~ "Birth year",
      TRUE                                              ~ NA_character_
    ),
    
    age_years = case_when(
      age_source == "Reported months" ~ reported_age_months / 12,
      age_source == "Reported years"  ~ reported_age_years,
      age_source == "Birth year" & !is.na(enrollment_date) ~
        year(enrollment_date) - birth_year,
      TRUE ~ NA_real_
    ),
    
    age_validation = case_when(
      is.na(age_years) ~ "Age unavailable",
      age_years < 0    ~ "Invalid age",
      age_years > 15   ~ "Outside eligibility age",
      TRUE             ~ "Eligible age"
    ),
    
    age_group = factor(
      case_when(
        is.na(age_years) ~ NA_character_,
        age_years < 1    ~ "<1 year",
        age_years < 5    ~ "1-4 years",
        age_years < 10   ~ "5-9 years",
        age_years <= 15  ~ "10-15 years",
        TRUE             ~ NA_character_
      ),
      levels = c("<1 year", "1-4 years", "5-9 years", "10-15 years")
    )
  )

# ------------------------------------------------------------------
# 4.4 Desnutrição combinada (WHZ + MUAC)
# ------------------------------------------------------------------
main_study_wide <- main_study_wide |>
  mutate(
    muac_cm_clean = case_when(
      !is.na(ini_vit_mua_cms_day_0) &
        ini_vit_mua_cms_day_0 >= 5 &
        ini_vit_mua_cms_day_0 <= 30 ~ ini_vit_mua_cms_day_0,
      !is.na(ini_vit_mua_mms_day_0) &
        ini_vit_mua_mms_day_0 >= 50 &
        ini_vit_mua_mms_day_0 <= 300 ~ ini_vit_mua_mms_day_0 / 10,
      TRUE ~ NA_real_
    ),
    
    muac_cat = factor(
      case_when(
        is.na(muac_cm_clean) ~ NA_character_,
        age_years >= 5       ~ "Not applicable (>=5 years)",
        muac_cm_clean < 11.5 ~ "Severe",
        muac_cm_clean < 12.5 ~ "Moderate",
        TRUE                 ~ "Normal"
      ),
      levels = c("Severe", "Moderate", "Normal", "Not applicable (>=5 years)")
    ),
    
    malnutrition_combined = factor(
      case_when(
        is.na(ini_vit_zsc_day_0) & is.na(muac_cm_clean) ~ "Not assessed",
        is.na(ini_vit_zsc_day_0) & age_years >= 5       ~ "Not assessed",
        ini_vit_zsc_day_0 == 1                          ~ "Severe",
        age_years < 5 & muac_cm_clean < 11.5            ~ "Severe",
        ini_vit_zsc_day_0 == 2                          ~ "Moderate",
        age_years < 5 & muac_cm_clean < 12.5            ~ "Moderate",
        TRUE                                            ~ "Without malnutrition"
      ),
      levels = c("Severe", "Moderate", "Without malnutrition", "Not assessed")
    )
  )

# ------------------------------------------------------------------
# 4.5 Tratamento e pesos de amostragem
# ------------------------------------------------------------------
main_study_wide <- main_study_wide |>
  mutate(
    treated = (tbt_trt_day_0           %in% c(1, 2, 9)) |
      (tbt_trt_day_7           %in% c(1, 2, 9)) |
      (tbt_trt_additional_form %in% c(1, 2, 9))
  )

cohort_wide <- cohort_wide |>
  left_join(main_study_wide |> select(pat_ide, treated), by = "pat_ide") |>
  mutate(weight = if_else(treated, 1, 10))