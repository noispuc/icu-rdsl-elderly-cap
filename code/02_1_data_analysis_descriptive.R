library(tidyverse)
library(gtsummary)

# Data input --------------------------------------------------------------
source(here::here("code/02_0_data_analysis_prep.R"))

df_elderly_prep <- read_prep_data_analysis()

write_csv(df_elderly_prep, "output/df_elderly_prep_2022_2024.csv")

write_excel_csv(df_elderly_prep %>% 
              select(-c(
                  id:beds, 
              )), "output/df_elderly_prep_2022_2024_V2.csv")


###########################################################################
###########################################################################
######################### --- MAIN ANALYSIS --- ###########################
###########################################################################
###########################################################################


################################################################################
####### DESCRIPTIVE ANALYSIS ###


#### COMBINED OUTCOME - ALL ADMISSIONS
ls_labels_all <- 
    list(
        age ~ "Age",
        age_group ~ "",
        is_female ~ "Female",
        mf_ipoints ~ "MFI Score",
        mfi_level ~ "",
        saps3points ~ "SAPS3 Points",
        sofa_score ~ "SOFA Score",
        cci_imp ~ "Charlson Comorbidity Index",
        n_comorb_cat ~ "Number of Commorbidities",
        cardio_disease ~ "Cardiovascular Disease",
        chronic_kidney ~ "Chronic Kidney Disease",
        copd_asthma ~ "COPD/Asthma",
        diabetes ~ "Diabetes Mellitus",
        malignancy ~ "Malignancy",
        liver_failure ~ "Liver Failure",
        renal_failure ~ "Renal Failure",
        neuro_disf ~ "Neurological Dysfunction",
        dementia ~ "Dementia",
        ecog ~ "Performance Status",
        niv_1d ~ "Noninvasive respiratory sypport (admission)",
        mv_1d ~ "Invasive Mechanical ventilation (admission)",
        vaso_1d ~ "Vasopressors (admission)",
        rrt_1d ~ "Renal Replacement Therapy (admission)",
        niv_all ~ "Noninvasive respiratory support",
        trac_all ~ "Tracheotomy",
        hfnc_all ~ "High-flow nasal cannula",
        mv_all ~ "Invasive Mechanical ventilation",
        vaso_all ~ "Vasopressors",
        rrt_all ~ "Renal Replacement Therapy",
        unit_length_stay ~ "Unit Length of Stay",
        hospital_length_stay ~ "Hospital Length of Stay",
        pcs ~ "Prolonged intensive care stay (PICS)",
        homecare ~ "Hospital Discharge to Home-care",
        icu_out ~ "ICU mortality",
        hosp_out ~ "In-hospital mortality"
        # outcome ~ "Negative combined outcome"
    )


#### Descriptive Table
tb_elderly_outcome <- 
    df_elderly_prep %>% 
    select(
        age,
        age_group,
        is_female,
        mf_ipoints,
        mfi_level,
        saps3points,
        sofa_score,
        cci_imp,
        n_comorb_cat,
        cardio_disease,
        diabetes,
        copd_asthma,
        malignancy,
        chronic_kidney,
        liver_failure,
        dementia,
        renal_failure,
        neuro_disf,
        ecog,
        niv_1d,
        mv_1d,
        vaso_1d,
        rrt_1d,
        niv_all,
        trac_all,
        hfnc_all,
        mv_all,
        vaso_all,
        rrt_all,
        unit_length_stay,
        hospital_length_stay,
        pcs,
        homecare,
        icu_out,
        hosp_out,
        outcome
    ) %>% 
    mutate(
        outcome = if_else(outcome == 1, "Worse", "Better")
    ) %>% 
    tbl_summary(
        by = outcome,
        label = ls_labels_all, 
        missing = "no", 
        type = list(mf_ipoints ~ "continuous")
        ) %>% 
    # add_n() %>% 
    add_overall() 


flextable::save_as_docx(as_flex_table(tb_elderly_outcome), path = here::here("output/tb_elderly_outcome.docx"))




#### COMBINED OUTCOME - SEVERE CAP PATIENTS (NIRS OR IMV OR VASOPRESSORS) - DAY 1

#### Descriptive Table
tb_elderly_outcome_vent <- 
    df_elderly_prep %>% 
    select(
        age,
        age_group,
        is_female,
        mf_ipoints,
        mfi_level,
        saps3points,
        sofa_score,
        cci_imp,
        n_comorb_cat,
        cardio_disease,
        diabetes,
        copd_asthma,
        malignancy,
        chronic_kidney,
        liver_failure,
        dementia,
        renal_failure,
        neuro_disf,
        dementia,
        ecog,
        niv_1d,
        mv_1d,
        vaso_1d,
        rrt_1d,
        niv_all,
        trac_all,
        hfnc_all,
        mv_all,
        vaso_all,
        rrt_all,
        unit_length_stay,
        hospital_length_stay,
        pcs,
        homecare,
        icu_out,
        hosp_out,
        outcome
    ) %>%
    filter(niv_1d == 1 | mv_1d == 1 | vaso_1d == 1) %>% 
    tbl_summary(
        by = outcome,
        label = ls_labels_all, 
        missing = "no", 
        type = list(mf_ipoints ~ "continuous")
    ) %>% 
    add_n() %>% 
    add_overall() %>% 
    add_p()


flextable::save_as_docx(as_flex_table(tb_elderly_outcome_vent), 
                        path = here::here("output/tb_elderly_outcome_vent.docx"))


# 
# 
# #### Descriptive Table
# tb_elderly_outcome_vent_IMV <- 
#     df_elderly_prep %>% 
#     select(
#         age,
#         age_group,
#         is_female,
#         mf_ipoints,
#         mfi_level,
#         saps3points,
#         sofa_score,
#         cci_imp,
#         n_comorb_cat,
#         cardio_disease,
#         diabetes,
#         copd_asthma,
#         malignancy,
#         chronic_kidney,
#         liver_failure,
#         dementia,
#         renal_failure,
#         neuro_disf,
#         dementia,
#         ecog,
#         niv_1d,
#         mv_1d,
#         vaso_1d,
#         rrt_1d,
#         niv_all,
#         trac_all,
#         hfnc_all,
#         mv_all,
#         vaso_all,
#         rrt_all,
#         unit_length_stay,
#         hospital_length_stay,
#         pcs,
#         homecare,
#         icu_out,
#         hosp_out,
#         outcome
#     ) %>%
#     filter(mv_all == 1) %>% 
#     tbl_summary(
#         by = outcome,
#         label = ls_labels_all, 
#         missing = "no", 
#         type = list(mf_ipoints ~ "continuous")
#     ) %>% 
#     add_n() %>% 
#     add_overall() %>% 
#     add_p()
# 
# 
# flextable::save_as_docx(as_flex_table(tb_elderly_outcome_vent_IMV), 
#                         path = here::here("output/tb_elderly_outcome_vent_IMV.docx"))
# 


#### MORTALITY OUTCOME - ALL ADMISSIONS
########## In-hospital mortality outcome Descriptive ############

ls_labels_death <- 
    list(
        age ~ "Age",
        age_group ~ "",
        is_female ~ "Female",
        mf_ipoints ~ "MFI Score",
        mfi_level ~ "",
        saps3points ~ "SAPS3 Points",
        sofa_score ~ "SOFA Score",
        cci_imp ~ "Charlson Comorbidity Index",
        n_comorb_cat ~ "Number of Commorbidities",
        cardio_disease ~ "Cardiovascular Disease",
        chronic_kidney ~ "Chronic Kidney Disease",
        copd_asthma ~ "COPD/Asthma",
        diabetes ~ "Diabetes Mellitus",
        malignancy ~ "Malignancy",
        liver_failure ~ "Liver Failure",
        renal_failure ~ "Renal Failure",
        neuro_disf ~ "Neurological Dysfunction",
        dementia ~ "Dementia",
        ecog ~ "Performance Status",
        niv_1d ~ "Noninvasive respiratory support (admission)",
        mv_1d ~ "Invasive Mechanical ventilation (admission)",
        vaso_1d ~ "Vasopressors (admission)",
        rrt_1d ~ "Renal Replacement Therapy (admission)",
        niv_all ~ "Noninvasive respiratory support",
        trac_all ~ "Tracheotomy",
        hfnc_all ~ "High-flow nasal cannula",
        mv_all ~ "Invasive Mechanical ventilation",
        vaso_all ~ "Vasopressors",
        rrt_all ~ "Renal Replacement Therapy",
        unit_length_stay ~ "Unit Length of Stay",
        hospital_length_stay ~ "Hospital Length of Stay",
        pcs ~ "Prolonged intensive care stay (PICS)",
        homecare ~ "Hospital Discharge to Home-care",
        icu_out ~ "ICU mortality",
        # hosp_out ~ "In-hospital mortality"
        outcome ~ "Negative combined outcome"
    )

#### Descriptive Table
tb_elderly_outcome_death <- 
    df_elderly_prep %>% 
    select(
        age,
        age_group,
        mf_ipoints,
        is_female,
        mfi_level,
        saps3points,
        sofa_score,
        cci_imp,
        n_comorb_cat,
        cardio_disease,
        diabetes,
        copd_asthma,
        malignancy,
        chronic_kidney,
        dementia,
        liver_failure,
        renal_failure,
        neuro_disf,
        ecog,
        niv_1d,
        mv_1d,
        vaso_1d,
        rrt_1d,
        niv_all,
        trac_all,
        hfnc_all,
        mv_all,
        vaso_all,
        rrt_all,
        unit_length_stay,
        hospital_length_stay,
        pcs,
        homecare,
        icu_out,
        hosp_out,
        outcome
    ) %>%
    # filter(niv_1h == 1 | mv_1h == 1) %>% 
    tbl_summary(
        by = hosp_out,
        label = ls_labels_death, 
        missing = "no", 
        type = list(mf_ipoints ~ "continuous")
    ) %>% 
    add_n() %>% 
    add_overall() %>% 
    add_p()


flextable::save_as_docx(as_flex_table(tb_elderly_outcome_death), 
                        path = here::here("output/tb_elderly_outcome_death.docx"))






#### CHARACTERISTICS PER YEAR - ALL ADMISSIONS

################################################################################
####### DESCRIPTIVE ANALYSIS ###

ls_labels_year <- 
    list(
        age ~ "Age",
        age_group ~ "",
        is_female ~ "",
        mf_ipoints ~ "MFI Score",
        mfi_level ~ "",
        saps3points ~ "SAPS3 Points",
        sofa_score ~ "SOFA Score",
        cci_imp ~ "Charlson Comorbidity Index",
        n_comorb_cat ~ "Number of Commorbidities",
        cardio_disease ~ "Cardiovascular Disease",
        chronic_kidney ~ "Chronic Kidney Disease",
        copd_asthma ~ "COPD/Asthma",
        diabetes ~ "Diabetes Mellitus",
        malignancy ~ "Malignancy",
        liver_failure ~ "Liver Failure",
        renal_failure ~ "Renal Failure",
        neuro_disf ~ "Neurological Dysfunction",
        dementia ~ "Dementia",
        ecog ~ "Performance Status",
        niv_1d ~ "Noninvasive respiratory sypport (admission)",
        mv_1d ~ "Invasive Mechanical ventilation (admission)",
        vaso_1d ~ "Vasopressors (admission)",
        rrt_1d ~ "Renal Replacement Therapy (admission)",
        niv_all ~ "Noninvasive respiratory support",
        trac_all ~ "Tracheotomy",
        hfnc_all ~ "High-flow nasal cannula",
        mv_all ~ "Invasive Mechanical ventilation",
        vaso_all ~ "Vasopressors",
        rrt_all ~ "Renal Replacement Therapy",
        unit_length_stay ~ "Unit Length of Stay",
        hospital_length_stay ~ "Hospital Length of Stay",
        pcs ~ "Prolonged intensive care stay (PICS)",
        homecare ~ "Hospital Discharge to Home-care",
        icu_out ~ "ICU mortality",
        hosp_out ~ "In-hospital mortality",
        outcome ~ "Negative combined outcome"
    )


#### Descriptive Table
tb_elderly_year <- 
    df_elderly_prep %>% 
    select(
        age,
        age_group,
        is_female,
        mf_ipoints,
        mfi_level,
        saps3points,
        sofa_score,
        cci_imp,
        n_comorb_cat,
        cardio_disease,
        diabetes,
        copd_asthma,
        malignancy,
        chronic_kidney,
        liver_failure,
        dementia,
        renal_failure,
        neuro_disf,
        ecog,
        niv_1d,
        mv_1d,
        vaso_1d,
        rrt_1d,
        niv_all,
        trac_all,
        hfnc_all,
        mv_all,
        vaso_all,
        rrt_all,
        unit_length_stay,
        hospital_length_stay,
        pcs,
        homecare,
        icu_out,
        hosp_out,
        outcome,
        adm_year
    ) %>% 
    tbl_summary(
        by = adm_year,
        label = ls_labels_year, 
        missing = "no", 
        type = list(mf_ipoints ~ "continuous")
    ) %>% 
    # add_n() %>% 
    add_overall() 


flextable::save_as_docx(as_flex_table(tb_elderly_year), path = here::here("output/tb_elderly_year.docx"))
