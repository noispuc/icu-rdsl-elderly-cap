
# Library -----------------------------------------------------------------

library(tidyverse)
library(rio)


# Data Input --------------------------------------------------------------

df_data <- read_csv(here::here("data/RDSL_ICU_admissions_2019_2022_2023_2023-10-11.csv"))

# Preparation - secondary diagnosis classification ------------------------

df_data_sec_diag <- 
    df_data %>% 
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
                admission_main_diagnosis_code12 == 1101010 ~ 1
        )
    ) %>% 
    mutate(
        is_cap_secondary_48h = case_when(
            is_cap_secondary == 1 & (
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
                                     ) ~ 1
            )
    )
    


write_csv(df_data_sec_diag, 
         here::here("output/RDSL_ICU_admissions_2019_2022_2023_2023-10-11_V2.csv"))



# Data Input microbiologia ------------------------------------------------


df_micro_2017_2023_abr <- import(here::here("data/todas_amostras_2018_abr2023.csv"),
                                   guess_max = Inf) %>% 
    as_tibble() %>% 
    mutate_all(as.character)
# df_micro_2017_2023_abr <- read_csv(here::here("data/todas_amostras_2018_abr2023.csv"),
#                                    guess_max = Inf) %>% 
#     as_tibble()


df_micro_2023_mai_nov <- import(here::here("data/todas_amostras_03-05-2023_a_24-11-2023.csv"),
                                  guess_max = Inf) %>% 
    as_tibble() %>% 
    mutate_all(as.character)


df_micro_2028_2023_nov <- 
    bind_rows(
        df_micro_2017_2023_abr,
        df_micro_2023_mai_nov
    ) %>% 
    janitor::clean_names()


export(df_micro_2028_2023_nov, 
          here::here("output/todas_amostras_01-01-2017_a_24-11-2023.csv"))

export(df_micro_2028_2023_nov, 
       here::here("output/todas_amostras_01-01-2017_a_24-11-2023.parquet"))


