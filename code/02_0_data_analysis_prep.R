
read_prep_data_analysis <- function() {
    library(magrittr)

    df_elderly_raw <- readr::read_rds(here::here("data/df_elderly_cap_2022_2023_2024.rds"))
    
    df_elderly_prep <- 
        df_elderly_raw %>%
        dplyr::mutate(
            renal_failure = dplyr::case_when(
                aki_1h == 1 | rrt_1d == 1 ~ 1,
                TRUE ~ 0
            ),
            neuro_disf = dplyr::case_when(
                lowest_glasgow_coma_scale1h < 15 | delirium == 1 ~ 1,
                TRUE ~ 0
            ),
            pcs = dplyr::case_when(
                unit_length_stay >= 10 ~ 1,
                TRUE ~ 0
            ),
            homecare = dplyr::case_when(
                (hosp_out == 0 & hospital_destination_name == 'Home-care') ~ 1,
                TRUE ~ 0
            ),
            outcome = dplyr::case_when(
                pcs == 1 | homecare == 1 | hosp_out == 1 ~ 1,
                TRUE ~ 0
            ),
            ecog = factor(chronic_health_status_name,
                          levels = c("Ambulant / independent",
                                     "Minor assistance",
                                     "Major assistance / bedridden"
                          ),
                          labels = c("Independent",
                                     "Minor assistance",
                                     "Bedridden")
            ),
            age_group = dplyr::case_when(
                age >= 65 & age <= 69 ~ "65-69",
                age >= 70 & age <= 74 ~ "70-74",
                age >= 75 & age <= 79 ~ "75-79",
                age >= 80 & age <= 84 ~ "80-84",
                age >= 85 ~ "85+",
                TRUE ~ NA_character_
            ),
            mfi_level = dplyr::case_when(
                mf_ipoints == 0 ~ 0,
                mf_ipoints <= 2 ~ 1,
                TRUE ~ 2,
            ),
            mfi_level = factor(mfi_level, 
                               levels = c(0, 1, 2), 
                               labels = c("Non Frail",
                                          "Pre-Frail",
                                          "Frail")),
            from_emergency = dplyr::case_when(
                admission_source_name == "Emergency room" ~ 1,
                TRUE ~ 0
            ),
            cci_imp = dplyr::if_else(is.na(charlson_comorbidity_index), 0, charlson_comorbidity_index),
            is_female = if_else(gender == "F", 1, 0)
        ) %>% 
        dplyr::mutate(
            center = paste0(hospital_code, unit_code)
        ) %>% 
       dplyr::mutate(
            n_comorb = 
                (cardio_disease == 1) +
                (chronic_kidney == 1) +
                (copd_asthma == 1) +
                (diabetes == 1) +
                (malignancy == 1),
            n_comorb_cat = dplyr::case_when(
                n_comorb == 0 ~ "None",
                n_comorb == 1 ~ "1",
                n_comorb == 2 ~ "2",
                n_comorb >= 3 ~ ">=3",
            ),
            n_comorb_cat = factor(n_comorb_cat, levels = c("None", "1", "2", ">=3"))
        )
    
    
    return(df_elderly_prep)
    
}



