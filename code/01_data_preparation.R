
# Library -----------------------------------------------------------------

library(tidyverse)
library(rio)


# User-defined functions

category_yn <- function(var) {
    dplyr::case_when(
        is.na(var) ~ 0,
        var %in% c('1', 'True', 'TRUE', 'Verdadeiro', 'VERDADEIRO') ~ 1,
        var %in% c('0', 'False', 'FALSE', 'Falso', 'FALSO') ~ 0,
        TRUE ~ NA_real_
    )
}

recategory_yn <- function(var1, var2) {
    dplyr::case_when(
        is.na(var1) & is.na(var2) ~ 0,
        var1 == 1 | var2 == 1 ~ 1,
        var1 == 0 | var2 == 0 ~ 0,
        TRUE ~ NA_real_
    )
}


# Data Input --------------------------------------------------------------
df_data <- 
    read_rds(here::here("data/data_ICU_admissions_2025-01-23.rds")) %>% 
    janitor::clean_names() %>% 
    mutate(
        unit_admission_date = lubridate::ymd(unit_admission_date),
        adm_year = lubridate::year(unit_admission_date)
    ) %>% 
    filter(
        adm_year %in% c(2022, 2023, 2024)
    ) %>% 
    filter(unit_admission_date <= "2024-12-31")


df_data_filter <- 
    df_data %>% 
    filter(age >= 16 & age <= 115) %>% 
    filter(!(is.na(gender) | gender == "U")) %>% 
    filter(!is.na(mf_ipoints)) %>% 
    filter(!is.na(saps3points)) %>% 
    filter(!is.na(chronic_health_status_name)) %>%
    filter(!is.na(admission_main_diagnosis_code)) %>%
    filter(admission_type_code == 1) %>% 
    filter(
        admission_source_code == 2
    ) %>% 
    # filter(
    #     !(admission_source_name %in% c("Obstetric room", "Operating room",
    #                                    "Transfer from other hospital") |
    #           is.na(admission_source_name))
    # ) %>% 
    filter(length_hospital_stay_prior_unit_admission <= 7) %>%
    filter(is_readmission == 0 & is_readmission24h == 0 & is_readmission48h == 0) %>% 
    filter(!is.na(hospital_discharge_code)) %>% 
    mutate(
        id = paste0(age, gender, medical_record, hospital_admission_date, hospital_code)
        ) %>% 
    group_by(id) %>%
    arrange(unit_admission_date) %>%
    filter(row_number() == 1) %>% 
    ungroup()


# Preparation - secondary diagnosis classification ------------------------

df_data_sec_diag <- 
    df_data_filter %>% 
    mutate_at(
        c("hospital_admission_date",
          "secondary_diag_date1",
          "secondary_diag_date2",
          "secondary_diag_date3",
          "secondary_diag_date4",
          "secondary_diag_date5",
          "secondary_diag_date6",
          "secondary_diag_date7",
          "secondary_diag_date8",
          "secondary_diag_date9",
          "secondary_diag_date10",
          "secondary_diag_date11",
          "secondary_diag_date12"),
        ~lubridate::dmy(.)
    ) %>% 
    mutate(
        is_cap_primary = case_when(
            admission_main_diagnosis_code == 1101010 |
                admission_main_diagnosis_code1 == 1101010 ~ 1),
        is_cap_secondary = case_when(
            admission_main_diagnosis_code2 == 1101010 |
                admission_main_diagnosis_code3 == 1101010 |
                admission_main_diagnosis_code4 == 1101010 |
                admission_main_diagnosis_code5 == 1101010 |
                admission_main_diagnosis_code6 == 1101010 |
                admission_main_diagnosis_code7 == 1101010 |
                admission_main_diagnosis_code8 == 1101010 |
                admission_main_diagnosis_code9 == 1101010 |
                admission_main_diagnosis_code10 == 1101010 |
                admission_main_diagnosis_code11 == 1101010 |
                admission_main_diagnosis_code12 == 1101010 ~ 1,
            TRUE ~ 0
        )
    ) %>% 
    mutate(
        is_cap_secondary_48h = case_when(
            is_cap_secondary == 1 & (
                secondary_diag_date1 - hospital_admission_date <= 2 |
                secondary_diag_date2 - hospital_admission_date <= 2 |
                secondary_diag_date3 - hospital_admission_date <= 2 |
                secondary_diag_date4 - hospital_admission_date <= 2 |
                secondary_diag_date5 - hospital_admission_date <= 2 |
                secondary_diag_date6 - hospital_admission_date <= 2 |
                secondary_diag_date7 - hospital_admission_date <= 2 |
                secondary_diag_date8 - hospital_admission_date <= 2 |
                secondary_diag_date9 - hospital_admission_date <= 2 |
                secondary_diag_date10 - hospital_admission_date <= 2 |
                secondary_diag_date11 - hospital_admission_date <= 2 |
                secondary_diag_date12 - hospital_admission_date <= 2 
                                     ) ~ 1,
            TRUE ~ 0
            )
    ) %>% 
    filter(
        is_cap_primary == 1 | is_cap_secondary_48h == 1
    )

df_elderly_cap <- 
    df_data_sec_diag %>% 
    filter(age >= 65) %>% 
    mutate(
        is_female = if_else(gender == "F", 1, 0),
        niv_1h  = category_yn(is_non_invasive_ventilation1h),
        niv_1d  = category_yn(is_non_invasive_ventilation),
        niv_all = category_yn(resource_is_non_invasive_ventilation),
        hfnc_all = category_yn(resource_is_hfnc),
        trac_all = category_yn(resource_is_tracheotomy),
        
        mv_1h  = category_yn(is_mechanical_ventilation1h),
        mv_1d  = category_yn(is_mechanical_ventilation),
        mv_all = category_yn(resource_is_mechanical_ventilation),

        vaso_1h  = category_yn(is_vasopressors1h),
        vaso_1d  = category_yn(is_vasopressors),
        vaso_all = category_yn(resource_is_vasopressors),

        rrt_1h  = category_yn(is_renal_replacement_therapy1h),
        rrt_1d  = category_yn(is_renal_replacement_therapy),
        rrt_all = category_yn(resource_is_renal_replacement_therapy),
        
        liver_failure = category_yn(is_liver_failure),
        aki_1h = category_yn(is_acute_kidney_injury1h),
        delirium = category_yn(is_icu_delirium),
        dementia = category_yn(is_dementia),
        
        icu_out  = if_else(unit_discharge_code == "A", 0, 1),
        hosp_out = if_else(hospital_discharge_code == "A", 0, 1),
    ) %>% 
    mutate(
        niv_1d = recategory_yn(niv_1h, niv_1d),
        niv_all = recategory_yn(niv_1d, niv_all),
        
        mv_1d = recategory_yn(mv_1h, mv_1d),
        mv_all = recategory_yn(mv_1d, mv_all),
        
        vaso_1d = recategory_yn(vaso_1h, vaso_1d),
        vaso_all = recategory_yn(vaso_1d, vaso_all),
        
        rrt_1d = recategory_yn(rrt_1h, rrt_1d),
        rrt_all = recategory_yn(rrt_1d, rrt_all)
    ) %>% 
    mutate(
        SOFA_resp = case_when(
            (is_acute_kidney_injury1h == 0 | is.na(is_acute_kidney_injury1h)) & (is_renal_replacement_therapy1h == 0 | is.na(is_renal_replacement_therapy1h)) & is.na(highest_fi_o21h) & is.na(lowest_pa_o2fi_o21h) ~ 0,
            (is_acute_kidney_injury1h == 1 | is_renal_replacement_therapy1h == 1) & is.na(highest_fi_o21h) & is.na(lowest_pa_o2fi_o21h) ~ 1,
            highest_fi_o21h > 400 | lowest_pa_o2fi_o21h > 400 ~ 0,
            highest_fi_o21h > 300 | lowest_pa_o2fi_o21h > 300 ~ 1,
            highest_fi_o21h > 200 | lowest_pa_o2fi_o21h > 200 ~ 2,
            highest_fi_o21h > 100 | lowest_pa_o2fi_o21h > 100 ~ 3, #### AQUI DEVERIA SER highest_fi_o21h MAS NAO TEM ESSA COLUNA
            TRUE ~ 4
        ),
        SOFA_cardio = case_when(
            is_vasopressors == 0 & is.na(lowest_mean_arterial_pressure1h) ~ 0,
            is_vasopressors == 1 ~ 4,
            lowest_mean_arterial_pressure1h < 70 ~ 1,
            TRUE ~ 0
        ),
        SOFA_hemato = case_when(
            is.na(lowest_platelets_count1h) ~ 0,
            lowest_platelets_count1h > 150 ~ 0,
            lowest_platelets_count1h > 100 ~ 1,
            lowest_platelets_count1h > 50 ~ 2,
            lowest_platelets_count1h > 20 ~ 3,
            TRUE ~ 4
        ),
        SOFA_renal = case_when(
            is_renal_replacement_therapy == 1 ~ 4,
            highest_creatinine1h >= 5 ~ 4,
            highest_creatinine1h >= 3.5 ~ 3,
            highest_creatinine1h >= 2 ~ 2,
            highest_creatinine1h >= 1.2 ~ 1,
            TRUE ~ 0
        ),
        SOFA_hepato = case_when(
            is.na(highest_bilirubin1h) ~ 0,
            highest_bilirubin1h >= 12 ~ 4,
            highest_bilirubin1h >= 6 ~ 3,
            highest_bilirubin1h >= 2 ~ 2,
            highest_bilirubin1h >= 1.2 ~ 1,
            TRUE ~ 0
        ),
        SOFA_neuro = case_when(
            is.na(lowest_glasgow_coma_scale1h) ~ 0,
            lowest_glasgow_coma_scale1h == 15 ~ 0,
            lowest_glasgow_coma_scale1h >= 13 ~ 1,
            lowest_glasgow_coma_scale1h >= 10 ~ 2,
            lowest_glasgow_coma_scale1h >= 6 ~ 3,
            TRUE ~ 4
        ),
        sofa_calculado = (SOFA_resp + SOFA_cardio + SOFA_hemato + SOFA_renal + SOFA_hepato + SOFA_neuro),
        # sofa_score = as.double(sofa_score),
        
        sofa_score = case_when(
            is.na(sofa_score) ~ sofa_calculado,
            TRUE ~ sofa_score
        )
    )



write_rds(df_elderly_cap,
         here::here("data/df_elderly_cap_2022_2023_2024.rds"), compress = "gz")



# Data Input microbiologia ------------------------------------------------
# df_micro_2017_2023_abr <- import(here::here("data/todas_amostras_2018_abr2023.csv"),
#                                    guess_max = Inf) %>% 
#     as_tibble() %>% 
#     mutate_all(as.character)
# # df_micro_2017_2023_abr <- read_csv(here::here("data/todas_amostras_2018_abr2023.csv"),
# #                                    guess_max = Inf) %>% 
# #     as_tibble()
# 
# 
# df_micro_2023_mai_nov <- import(here::here("data/todas_amostras_03-05-2023_a_24-11-2023.csv"),
#                                   guess_max = Inf) %>% 
#     as_tibble() %>% 
#     mutate_all(as.character)
# 
# 
# df_micro_2028_2023_nov <- 
#     bind_rows(
#         df_micro_2017_2023_abr,
#         df_micro_2023_mai_nov
#     ) %>% 
#     janitor::clean_names()
# 
# 
# export(df_micro_2028_2023_nov, 
#           here::here("output/todas_amostras_01-01-2017_a_24-11-2023.csv"))
# 
# export(df_micro_2028_2023_nov, 
#        here::here("output/todas_amostras_01-01-2017_a_24-11-2023.parquet"))
# 
# 
