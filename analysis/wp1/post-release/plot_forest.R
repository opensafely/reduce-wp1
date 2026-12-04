# Import libraries #
library('tidyverse')
library('lubridate')
library('arrow')
library('here')
library('reshape2')
library('dplyr')
library('fs')
library('gtsummary')
library('gt')
library('here')

setwd("C:/Users/aschaffer/OneDrive - Nexus365/Documents/GitHub/reduce-wp1")

table <- read_csv("output/released files/wp1_main_cat.csv", show_col_types = FALSE) %>%
  mutate(tot_n = emerg_n + primary_n + none_n,
         tot_tot = emerg_tot + primary_tot + none_tot,
         emerg_pcent = emerg_n / (emerg_n + primary_n) * 100,
         emerg_rate = emerg_n / pyears * 1000,
         primary_rate = primary_n / pyears * 1000, 
         any_rate = (emerg_n + primary_n) / pyears * 1000,
         emerg_ratio = emerg_rate / primary_rate,
         test = "",
         category = ifelse(variable %in% c("age_group","ethnicity_cat",
                                           "sex","region","rural","imd_quintile"),
                           "Sociodemographics",
                           ifelse(variable %in% c("bmi_cat","smoking","af",
                                                  "ckd","copd","hypertension",
                                                  "ihd","t2dm"),
                                  "Clinical",
                                  "Underserved")),
         value = ifelse(
           (variable == "region" & (value == FALSE |is.na(value))
            | variable == "imd_quintile" & (value == FALSE | is.na(value))), "Missing", value),
         emerg_lci = if_else(emerg_n == 0, 0,
                             qchisq(0.025, 2 * emerg_n) / (2 * pyears) * 1000),
         emerg_uci = qchisq(0.975, 2 * (emerg_n + 1)) / (2 * pyears) * 1000,
         primary_lci = if_else(primary_n == 0, 0,
                             qchisq(0.025, 2 * primary_n) / (2 * pyears) * 1000),
         primary_uci = qchisq(0.975, 2 * (primary_n + 1)) / (2 * pyears) * 1000,
         
  ) %>%
  filter(!(variable %in% c("died_during_study", "hf_diagnosis_primary", "bmi_missing",
                           "hf_diagnosis_emerg","hf_emerg_primary_same_date",
                           "hf_death","hf_emerg_same_date","hf_diagnosis_both","hf_diagnosis_apc"))) %>%
  filter(!(variable %in% c("homeless_1yr","region"))) %>%
  select(!c("emerg_n","none_n","primary_n","emerg_tot","none_tot","primary_tot",
            "pdays","any_rate"))  


tot_rate <- read_csv("output/released files/wp1_main_cat.csv", show_col_types = FALSE) %>%
  filter(variable == "af") %>%
  group_by(emerg_tot, primary_tot) %>%
  summarise(pyears = sum(pdays / 365.25)) %>%
  ungroup() %>%
  mutate(emerg_ratio = (emerg_tot / pyears * 1000) / (primary_tot / pyears * 1000)) %>%
  select(emerg_ratio)

table_rate <- table %>%
  select(!emerg_ratio) %>%
  pivot_longer(
    cols = c(emerg_rate, emerg_lci, emerg_uci,
             primary_rate, primary_lci, primary_uci),
    names_to = c("hf_type", ".value"),
    names_sep = "_"
  ) %>%
  rename(
    lower_ci = lci,
    upper_ci = uci
  ) %>%
  mutate(
    hf_type = recode(
      hf_type,
      emerg = "Emergency diagnosis",
      primary = "Primary care diagnosis"
    )
  )
  

plot_data <- bind_rows(
  table_rate %>%
    transmute(
      category, variable, test, value, hf_type,
      x = rate,
      lower_ci = lower_ci,
      upper_ci = upper_ci,
      plot_type = "Rate per\n 1000 person-years"
    ),
  table %>%
    transmute(
      category, variable, test, value,
      hf_type = NA_character_,
      x = emerg_ratio,
      lower_ci = NA_real_,
      upper_ci = NA_real_,
      plot_type = "Ratio \n emergency:primary care"
    )
) %>%
  mutate(
    plot_type = factor(
      plot_type,
      levels = c("Rate per\n 1000 person-years", 
                 "Ratio \n emergency:primary care")
    )
  )

plot_data$variable <- factor(plot_data$variable, 
                             levels = c("age_group","sex","ethnicity_cat","imd_quintile",
                                        "region","rural",
                                        "bmi_cat","smoking","af","ckd",
                                        "copd","hypertension","ihd","t2dm","mltc",
                                        "smi","learndis","migrant",
                                        "non_english_speaking","substance_abuse_1yr"),
                             labels = c("Age","Sex","Ethnicity","IMD quintile",
                                        "Region","Rural",
                                        "Body mass index","Smoking","Atrial fibrillation",
                                        "Chronic Kidney Disease",
                                        "COPD","Hypertension","Ischaemic heart disease","Type 2 Diabetes",#
                                        "Multiple long-term conditions",
                                        "Severe mental illness",
                                        "Learning disabillity","Migrant",
                                        "Non-english speaking",
                                        "Substance abuse"))

plot_data$value <- factor(plot_data$value, 
                          levels = c("45-54 years","55-64 years","65-74 years",
                                     "75-84 years",">=85 years",
                                     
                                     "TRUE","FALSE", "Yes","No",
                                     
                                     "Underweight","Normal","Overweight",
                                     "Obese",
                                     
                                     "White","Asian","Black","Mixed","Other","Unknown",
                                     
                                     "1 (most deprived)","2","3","4","5 (least deprived)",
                                     
                                     "East","East Midlands","London","North East",
                                     "North West","South East","South West",
                                     "West Midlands","Yorkshire and The Humber",
                                     
                                     "female","male",
                                     "E","N","S","Missing"
                          ),
                          labels = c("45-54 years","55-64 years","65-74 years",
                                     "75-84 years","85+ years",
                                     
                                     "Yes","No", "Yes","No",
                                     
                                     "Underweight","Normal","Overweight",
                                     "Obese",
                                     
                                     "White","Asian","Black","Mixed","Other","Unknown",
                                     
                                     "1 (most deprived)","2","3","4","5 (least deprived)",
                                     
                                     "East","East Midlands","London","North East",
                                     "North West","South East","South West",
                                     "West Midlands","Yorkshire and The Humber",
                                     
                                     "Female","Male",
                                     "Former","Never","Current","Missing"))


plot_data <- plot_data %>%
  mutate(
    value = fct_rev(value)
  )

########

diagnosis_plot <- function(cat){
    
    d <- filter(plot_data, category == cat)
    
    # Preserve existing factor ordering
    value_levels <- levels(d$value)
    
    # Create heading rows
    headings <- d %>%
      distinct(variable, plot_type) %>%
      mutate(
        value = paste0("**", variable, "**"),
        x = NA_real_
      )
    
    # Combine category levels and headings
    d <- d %>%
      mutate(value = paste0("&nbsp;&nbsp;", as.character(value))) %>%
      bind_rows(headings) %>%
      mutate(
        value = factor(
          value,
          levels = c(
            paste0("&nbsp;&nbsp;", value_levels),
            paste0("**", levels(plot_data$variable), "**")
          )
        )
      )
    

  p <- ggplot(d, aes(x = x, y = value)) + 
    geom_vline(
      data = data.frame(
        plot_type = factor(
          "Ratio \n emergency:primary care",
          levels = levels(plot_data$plot_type)
        ),
        ref = tot_rate$emerg_ratio
      ),
      aes(xintercept = ref),
      linetype = "dashed",
      color = "grey40",
      linewidth = 0.5
    ) +
    geom_errorbar(
      data = \(d) filter(d, plot_type == "Rate per\n 1000 person-years"),
      aes(xmin = lower_ci, xmax = upper_ci,
          color = hf_type, group = hf_type),
      orientation = "y",
      position = position_dodge(width = 0.6, orientation = "y"),
      width = 0.2,
      linewidth = 0.5
    ) +
    geom_point(
      data = \(d) filter(d, plot_type == "Ratio \n emergency:primary care"),
      color = "maroon",
      shape = 15,
      width = 0.7
    ) +
    geom_blank(
      data = data.frame(
        plot_type = factor("Ratio \n emergency:primary care",
        levels = levels(plot_data$plot_type)
      ),
      x = c(0, 1)
      ),
      aes(x = x),
      inherit.aes = FALSE
    ) +
    geom_point(
      data = \(d) filter(d, plot_type == "Rate per\n 1000 person-years"),
      aes(color = hf_type, shape = hf_type, group = hf_type),
      position = position_dodge(width = 0.6, orientation = "y")
    ) +
  
    facet_grid(
      variable ~ plot_type,
      scales = "free",
      space = "free_y",
      switch = "y"
    ) +
    scale_color_manual(
      values = c("dodgerblue3", "goldenrod2"),
      na.translate = FALSE
    ) +
    scale_shape_manual(
      values = c(16, 17),
      na.translate = FALSE
    ) +
    labs(x = NULL, y = NULL, color = NULL, shape = NULL) +
    theme_bw() +
      theme(
        strip.placement = "outside",
        strip.background = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        strip.text.y = element_blank(),
        axis.text.y = ggtext::element_markdown(hjust = 1),
        axis.ticks.y = element_blank()
      )
  
  library(grid)
  
  g <- ggplotGrob(p)
  
  panel_cols <- unique(g$layout$l[grepl("^panel", g$layout$name)])
  
  g$widths[panel_cols] <- unit(c(2, 1.5), "null")
  
  grid.newpage()
  grid.draw(g)
  
  invisible(g)
}


p_demo <- diagnosis_plot("Sociodemographics")
p_under <- diagnosis_plot("Underserved")
p_clin <- diagnosis_plot("Clinical")

ggsave(
  filename = "output/figures/plot_forest_demo.png",
  plot = p_demo,
  width = 6,
  height = 6.5,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "output/figures/plot_forest_under.png",
  plot = p_under,
  width = 6,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "output/figures/plot_forest_clin.png",
  plot = p_clin,
  width = 6,
  height = 8,
  units = "in",
  dpi = 300,
  bg = "white"
)

