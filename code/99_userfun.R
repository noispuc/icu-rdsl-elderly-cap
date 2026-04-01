plot_forest_term <- function(df) {
    
    
    
    df_plot <- 
        df %>% 
        mutate(
            term_label = case_when(
                term == "age_group70-74" ~ "Age: 70-74 years",
                term == "age_group75-79" ~ "Age: 75-79 years",
                term == "age_group80-84" ~ "Age: 80-84 years",
                term == "age_group85+" ~ "Age: 85+ years",
                term == "is_female" ~ "Female",
                term == "cardio_disease" ~ "Cardiovascular disease",
                term == "diabetes" ~ "Diabetes",
                term == "copd_asthma" ~ "COPD or Asthma",
                term == "malignancy" ~ "Malignancy",
                term == "chronic_kidney" ~ "Chronic Kidney Disease",
                term == "liver_failure" ~ "Liver failure",
                term == "dementia" ~ "Dementia",
                term == "ecogMinor assistance" ~ "PS: Minor assistance",
                term == "ecogBedridden" ~ "PS: Bedridden",
                term == "niv_1d" ~ "NIRS at admission",
                term == "mv_1d" ~ "IMV at admission",
                term == "vaso_1d" ~ "Vasopresors at admission",
                term == "renal_failure" ~ "Renal failure",
                term == "neuro_disf" ~ "Neurological disfunction",
            )
        ) %>% 
        filter(!(str_detect(term, "Intercept"))) %>%
        bind_rows(
            tibble(
                term = c("age_group65-69", "ecogIndependent"),
                term_label = c("Age: 65-69 years", "PS: Independent"),
                estimate = 1.00,
                estimate_ci = "Reference"
            )
        ) %>% 
        arrange(term) %>% 
        mutate(i = c(1, 2, 3, 4, 5,
                     7, 8, 9, 11, 10,
                     16, 14, 15, 6, 12,
                     13, 18, 21, 17, 20,
                     19))
    
    
    plot_model_outcome_estimate <-
        df_plot %>%
        ggplot(aes(x = estimate, y = fct_reorder(term_label, -i), 
                   xmin = conf.low, xmax = conf.high)) +
        geom_pointrange() +  # Point estimate with CI
        geom_vline(xintercept = 1, linetype = "dashed", color = "gray") +  # Reference line at OR = 1
        scale_x_continuous(trans = "log10") +
        labs(
            # title = "Forest Plot of Model Outcomes",
            x = "Odds Ratio (95% CI)",
            y = ""
        ) +
        theme_classic()
    # theme(
    #     axis.line.y = element_blank(),
    #     axis.ticks.y= element_blank(),
    #     axis.text.y= element_blank(),
    #     axis.title.y= element_blank()
    #     )
    
    # plot_model_outcome_estimate
    ## Plot with annotatino
    plot_note_ci <-
        df_plot %>%
        ggplot(aes(y = fct_reorder(term, -i))) +
        geom_text(aes(x = 0, label = NA), hjust = 0, fontface = "bold") +
        geom_text(
            aes(x = 1, label = estimate_ci),
            hjust = 0, size = 3.5
        ) +
        labs(
            x = "",
            y = ""
        ) +
        coord_cartesian(xlim = c(0, 4)) +
        theme_void() +
        theme(
            axis.line.y = element_blank(),
            axis.ticks.y = element_blank(),
            axis.text.y = element_blank(),
            axis.title.y = element_blank()
        )
    
    library(patchwork)
    layout <- c(
        area(t = 0, l = 0, b = 30, r = 5), # left plot, starts at the top of the page (0) and goes 30 units down and 3 units to the right
        area(t = 1, l = 4, b = 30, r = 10) # middle plot starts a little lower (t=1) because there's no title. starts 1 unit right of the left plot (l=4, whereas left plot is r=3), goes to the bottom of the page (30 units), and 6 units further over from the left plot (r=9 whereas left plot is r=3)
        # area(t = 0, l = 9, b = 30, r = 11) # right most plot starts at top of page, begins where middle plot ends (l=9, and middle plot is r=9), goes to bottom of page (b=30), and extends two units wide (r=11)
    )
    # final plot arrangement
    plot_model_outcome_estimate + plot_note_ci + plot_layout(design = layout)
    
    return(
        plot_model_outcome_estimate + plot_note_ci + plot_layout(design = layout)
    )
    
    
    
    
}


# 
# plot_forest_term(model_outcome_estimate)

pad_num <- function(x) {
    # x <- str_pad(
    #     as.character(round(x, 2)),
    #     width = 4,
    #     pad = "0",
    #     side = "right")
    x <- format(round(x, 2), nsmall = 2)
    
    return(x)
}