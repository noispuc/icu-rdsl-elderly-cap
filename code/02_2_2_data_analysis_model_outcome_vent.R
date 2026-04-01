library(tidyverse)
library(gtsummary)

# Data input --------------------------------------------------------------
source(here::here("code/02_0_data_analysis_prep.R"))
source(here::here("code/99_userfun.R"))

df_elderly_prep <- read_prep_data_analysis() %>% 
    filter(niv_1d == 1 | mv_1d == 1 | vaso_1d == 1) 

#### PATIENTS THAT UNDERWENT VENTILATINO NIRS OR IMV
###########################################################################
###########################################################################
######################### --- MAIN ANALYSIS --- ###########################
###########################################################################
###########################################################################

################################################################################
####### MODELLING (MAIN) #######
library(lme4)

df_model_outcome <- 
    df_elderly_prep %>% 
    select(
        center,
        age,
        age_group,
        is_female,
        ecog,
        mf_ipoints,
        mfi_level,
        from_emergency,
        length_hospital_stay_prior_unit_admission,
        saps3points,
        sofa_score,
        cardio_disease,
        diabetes,
        copd_asthma,
        malignancy,
        chronic_kidney,
        liver_failure,
        renal_failure,
        neuro_disf,
        dementia,
        chronic_health_status_name,
        # niv_1h,
        # mv_1h,
        # vaso_1h,
        rrt_1h,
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
    ) 



########## OUTCOME (ALL ADMISSIONS) ##############
model_outcome <- glmer(outcome ~
                           age_group +
                           is_female +
                           cardio_disease +
                           diabetes +
                           copd_asthma +
                           malignancy +
                           chronic_kidney +
                           liver_failure +
                           dementia +
                           renal_failure +
                           neuro_disf +
                           ecog +
                           niv_1d +
                           mv_1d +
                           vaso_1d +
                           (1 | center),
                     family = "binomial",
                     data = df_model_outcome
                     )


model_outcome_estimate <- 
    broom.mixed::tidy(model_outcome, 
                      exponentiate = TRUE, conf.int = TRUE) %>% 
    mutate(
        estimate_ci = paste0(
            pad_num(estimate), " (",
            pad_num(conf.low), "-", 
            pad_num(conf.high), ")"
        ),
        p.value = round(p.value, 4)
    ) %>% 
    select(term, estimate_ci, p.value, estimate, conf.low, conf.high) 

    

writexl::write_xlsx(model_outcome_estimate, 
                    here::here("output/model_outcome_estimate_vent.xlsx"))
# tbl_summary(model_outcome)

plot_model_outcome_estimate <- 
    plot_forest_term(model_outcome_estimate)
    # model_outcome_estimate %>% 
    # filter(!(str_detect(term, "Intercept"))) %>% 
    # mutate(i = 1:n()) %>% 
    # ggplot(aes(x = estimate, y = fct_reorder(term, -i), xmin = conf.low, xmax = conf.high)) +
    # geom_pointrange() +  # Point estimate with CI
    # geom_vline(xintercept = 1, linetype = "dashed", color = "gray") +  # Reference line at OR = 1
    # scale_x_continuous(trans = "log10") +
    # labs(
    #     # title = "Forest Plot of Model Outcomes",
    #     x = "Odds Ratio (95% CI)",
    #     y = ""
    # ) +
    # theme_bw() 


ggsave(plot = plot_model_outcome_estimate, 
       filename = here::here("output/plot_model_outcome_estimate_vent_forest.png"),
       dpi = 800, units = "in",
       width = 7, height = 5)



### Marginal probability analysis
# Marginal by: 
# - Faixa etárias  (idade)
# - ECOG
# Change by:
# - vasopressor (vas_1d)
# - neurológica (neuro_disf) Functional neurologic disorder (FND)
# - disfunção renal (renal_failure) acute renal failure (ARF
# - ventilação (mv_1d) IMV

library(marginaleffects)


df_pred_marginal <-
    predictions(model_outcome,
                newdata = datagrid(age_group = unique(df_model_outcome$age_group),
                                   ecog = unique(df_model_outcome$ecog),
                                   mv_1d = c(0, 1),
                                   neuro_disf = c(0, 1),
                                   renal_failure = c(0, 1),
                                   vaso_1d = c(0, 1)
                )
    ) %>% 
    as_tibble() %>% 
    mutate(
        estimate_ci = paste0(
            round(100 * estimate, 1), " (",
            round(100 * conf.low, 1), "-", 
            round(100 * conf.high, 1), ")"
        )
    ) %>% 
    select(age_group, 
           ecog, 
           mv_1d, 
           renal_failure,
           neuro_disf,
           vaso_1d, 
           estimate,
           estimate_ci
    ) %>% 
    pivot_longer(-c(age_group, ecog, estimate, estimate_ci), names_to = "characteristic", values_to = "value") %>% 
    mutate(
        char_fact = factor(characteristic, levels = c("mv_1d", "vaso_1d", 
                                                      "neuro_disf", "renal_failure")),
    ) %>% 
    arrange(char_fact) %>% 
    mutate(
        char_label = case_when(
            characteristic == "mv_1d" ~ "IMV",
            characteristic == "vaso_1d" ~ "Vasopressors",
            characteristic == "renal_failure" ~ "ARF",
            characteristic == "neuro_disf" ~ "ND"
        ),
        val_label = case_when(
            value == 1 ~ "+",
            value == 0 ~ "-"
        ),
        merged = paste0(char_label, " (", val_label, ")") 
    ) %>% 
    group_by(
        age_group, ecog, estimate
    ) %>% 
    mutate(
        merged_combination = paste(unique(merged), collapse = " | ")
    ) %>% 
    ungroup() %>% 
    distinct(
        age_group,
        ecog,
        estimate,
        estimate_ci,
        merged_combination
    ) %>% 
    mutate(
        merged_age_ecog = paste0(age_group, " | ", ecog)
    ) %>% 
    arrange(age_group, ecog)



## Tiles
plot_heat_marginal_prob_outcome <- 
    df_pred_marginal %>% 
    arrange(ecog) %>% 
    mutate(ecog_age_level = as.numeric(ecog)) %>% 
    mutate(estimate = round(100 * estimate, 1)) %>% 
    ggplot(aes(
        y = merged_combination,
        x = fct_reorder(merged_age_ecog, ecog_age_level)
    )) +
    geom_tile(
        aes(fill = estimate)) +
    geom_text(aes(label = format(estimate, nsmall = 1)),
              color = "black", size = 2.5) +
    scale_fill_gradient2(
        low = "blue",
        high = "red",
        midpoint = 50,
        limits = c(0, 100),
        # breaks = c(0, 0.25, 0.5, 0.75, 1),
        name = "Marginal\nProbability (%)") +
    scale_x_discrete() +
#   facet_wrap( ~ age_group + ecog, ncol = 3) +
    labs(
        x = "",
        y = ""
    ) +
    theme_bw() +
    theme(
        legend.position = "top",
        axis.text.x = element_text(angle = 90, hjust = 1)
    )



ggsave(plot = plot_heat_marginal_prob_outcome, 
       filename = here::here("output/plot_heat_marginal_prob_outcome_vent.png"),
       dpi = 800, units = "in",
       width = 8, height = 6)



## Exporting Marginal probabilities

df_pred_marginal_ci <- 
    df_pred_marginal %>% 
    select(merged_age_ecog, merged_combination, estimate_ci) %>% 
    pivot_wider(names_from = "merged_age_ecog", values_from = "estimate_ci")

writexl::write_xlsx(df_pred_marginal_ci, "output/df_pred_marginal_ci_vent.xlsx")
