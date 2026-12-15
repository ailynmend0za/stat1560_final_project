#' @description - this .R script will statistical tests and regression models 
#' from the cleaned diabetes data frame 
#' (found in diabetes_treatments_functions). 
#' this .R script also includes visual graphs from raw (empirical) data 
#' and simulation data.
#' 
#' @param - a simulation data frame based off race, drug status, and efficacy 
#' (maximum glucose serum status and A1C levels) from the diabetic_data.csv.
#'
#' @return - .pngs of graphs of raw (empirical) data and simulation data; 
#' .csvs of statistical test outputs for raw (empirical) data 
#' and simulation data.

# load libraries
library(readr)
library(dplyr)
library(ggplot2)
library(purrr)
library(broom)
library(tidyverse)

# load source
source("diabetes_treatments_functions.R")

# load clean df
diabetic_df <- read_csv("diabetic_data.csv")

clean_diabetic_df <- diabetic_df %>% 
  select(race, metformin, glimepiride, glipizide, 
         max_glu_serum, A1Cresult) %>% 
  filter(race != "?",
         metformin != "Down",
         glipizide != "Down",
         max_glu_serum != "None",
         A1Cresult != "None") %>% 
  mutate(
    metformin_treated = case_when(
      metformin %in% c("Steady", "Down", "Up") ~ "Treated",
      metformin == "No" ~ "Untreated"),
    glimepiride_treated = case_when(
      glimepiride %in% c("Steady", "Down", "Up") ~ "Treated",
      glimepiride == "No" ~ "Untreated"),
    glipizide_treated = case_when(
      glipizide %in% c("Steady", "Down", "Up") ~ "Treated",
      glipizide == "No" ~ "Untreated"),
    max_glu_serum_cateogries = case_when(
      max_glu_serum == "Norm" ~ "Normal",
      max_glu_serum == ">200" ~ "High",
      max_glu_serum == ">300" ~ "Very High"),
    A1C_categories = case_when(
      A1Cresult == "Norm" ~ "Normal",
      A1Cresult == ">7" ~ "High",
      A1Cresult == ">8" ~ "Very High"),
    # binary 1/0 outcomes (1 = Normal/controlled) for binomial glm()
    max_glu_serum_controlled = if_else(max_glu_serum == "Normal", 1, 0),
    A1C_controlled = if_else(A1Cresult == "Normal", 1, 0)
  )

# plotting empirical glu data w/ ggplot
empirical_glu_plot <- ggplot(clean_diabetic_df, 
                             aes(x = race, 
                            fill = max_glu_serum_cateogries)) +
  geom_bar(position = "fill", width = 0.7, 
           color = "lightcoral", linewidth = 0.3) +
  labs(
title = "Empirical Maximum Glucose Serum Level Distribution by Patient Racial Group",
    x = "Patient Racial Group",
    y = "Proportion of Patients",
    fill = "Maximum Glucose Serum Status"
  ) +
  theme_minimal(base_size = 12) 

ggsave("analysis/empirical_glu_by_race.png", 
       empirical_glu_plot, width = 8, height = 5)

# plotting empirical A1C data w/ ggplot
empirical_A1C_plot <- ggplot(clean_diabetic_df, 
                             aes(x = race, 
                                 fill = A1C_categories)) +
  geom_bar(position = "fill", width = 0.7, 
           color = "lightblue", linewidth = 0.3) +
  labs(title = "Empirical A1C Status Distribution by Patient Racial Group",
    x = "Patient Racial Group",
    y = "Proportion of Patients",
    fill = "A1C Status"
  ) +
  theme_minimal(base_size = 12)

ggsave("analysis/empirical_A1C_by_race.png", 
       empirical_A1C_plot, width = 8, height = 5)

# chi-square analysis of empirical glu and A1C data
glu_serum_chi_sq <- chisq.test(table(clean_diabetic_df$race, 
                                     clean_diabetic_df$
                                       max_glu_serum_controlled))

A1C_chi_sq <- chisq.test(table(clean_diabetic_df$race, 
                               clean_diabetic_df$A1C_controlled))
  
# fisher's exact test for each drug (empirical glu and A1C)
glu_serum_met_fisher <- fisher.test(table(clean_diabetic_df$metformin_treated,
                                  clean_diabetic_df$max_glu_serum_cateogries),
                                  simulate.p.value = TRUE)

A1C_met_fisher <- fisher.test(table(clean_diabetic_df$metformin_treated,
                              clean_diabetic_df$A1C_categories),
                              simulate.p.value = TRUE)

glu_serum_gli_fisher <- fisher.test(table(clean_diabetic_df$glimepiride_treated,
                                    clean_diabetic_df$max_glu_serum_cateogries),
                                    simulate.p.value = TRUE)

A1C_gli_fisher <- fisher.test(table(clean_diabetic_df$glimepiride_treated,
                              clean_diabetic_df$A1C_categories),
                              simulate.p.value = TRUE)

glu_serum_glip_fisher <- fisher.test(table(clean_diabetic_df$glipizide_treated,
                                    clean_diabetic_df$max_glu_serum_cateogries),
                                     simulate.p.value = TRUE)

# tidying data
empirical_hypothesis_tests <- 
  bind_rows(tidy(glu_serum_chi_sq) %>% 
            mutate(test = "Chi-Square: Race vs Max Glucose Serum"),
            tidy(A1C_chi_sq) %>% 
              mutate(test = "Chi-Square: Race vs A1C"),
tidy(glu_serum_met_fisher) %>% mutate(test = "Fisher's: 
                                      Metformin vs Max Glucose Serum"),
tidy(A1C_met_fisher) %>% mutate(test = "Fisher's: Metformin vs A1C"),
tidy(glu_serum_gli_fisher) %>% mutate(test = "Fisher's: 
                                      Glimepiride vs Max Glucose Serum"),
tidy(A1C_gli_fisher) %>% mutate(test = "Fisher's: Glimepiride vs A1C"),
tidy(glu_serum_glip_fisher) %>% mutate(test = "Fisher's: 
                                       Glipizide vs Max Glucose Serum"),
tidy(A1C_glip_fisher) %>% mutate(test = "Fisher's: 
                                 Glipizide vs A1C")
) %>%
  select(test, statistic, p.value, method)

# writing chi-square and fisher's exact tests as .csv
write.csv(empirical_hypothesis_tests, 
          "analysis/empirical_hypothesis_tests.csv", 
          row.names = FALSE)

# plotting simulation data (glu controlled) w/ ggplot
glu_sim_summary_plot <- simulation_df %>%
  group_by(race, diabetes_treatment) %>%
  summarise(prop_controlled = mean(max_glu_controlled), 
            .groups = "drop") %>%
  mutate(treatment_status = if_else(diabetes_treatment == 1, 
                                    "Treated", "Untreated"))

glu_simulation_efficacy_plot <- ggplot(glu_sim_summary_plot, 
                                   aes(x = race, 
                                       y = prop_controlled, 
                                       fill = treatment_status)) +
  geom_col(position = "dodge") +
  labs(title = "Simulated A1C Control Rate by Patient Racial Group 
       and Treatment Status",
       x = "Patient Racial Group",
       y = "Proportion Controlled (Normal A1C)",
       fill = "Treatment Status") +
  theme_minimal()

# save as .png
ggsave("analysis/glu_simulation_efficacy_by_race.png", 
       glu_simulation_efficacy_plot, width = 8, height = 5)

# plotting simulation data (A1C controlled) w/ ggplot
A1C_sim_summary_plot <- simulation_df %>%
  group_by(race, diabetes_treatment) %>%
  summarise(prop_controlled = mean(A1C_controlled), 
            .groups = "drop") %>%
  mutate(treatment_status = if_else(diabetes_treatment == 1, 
                                    "Treated", "Untreated"))

A1C_simulation_efficacy_plot <- ggplot(A1C_sim_summary_plot, 
                                   aes(x = race, 
                                       y = prop_controlled, 
                                       fill = treatment_status)) +
  geom_col(position = "dodge") +
  labs(title = "Simulated A1C Control Rate by Patient Racial Group 
       and Treatment Status",
       x = "Patient Racial Group",
       y = "Proportion Controlled (Normal A1C)",
       fill = "Treatment Status") +
  theme_minimal()

# save as .png
ggsave("analysis/A1C_simulation_efficacy_by_race.png", 
       A1C_simulation_efficacy_plot, 
       width = 8, height = 5)

# statistical analysis of simulation data
# chi-square and fisher
run_contingency_tests <- function(tbl, analysis_level, 
                                  stratum_label, 
                                  outcome_label, A = 2000) {
  chisq_row <- tidy(chisq.test(tbl)) %>%
    mutate(test_type = "Chi-Square")
  
  fisher_row <- tidy(fisher.test(tbl, 
                                 simulate.p.value = TRUE,
                                 A = A)) %>%
    mutate(test_type = "Fisher Exact")
  
  # binding rows
  bind_rows(chisq_row, fisher_row) %>%
    mutate(analysis_level = analysis_level,
      stratum = stratum_label,
      outcome = outcome_label
    )
}

# grouping pooled and stratified test and results
run_pooled_and_stratified_tests <- function(df, outcome_col,
                                            outcome_label = outcome_col, 
                                            A = 2000) {
  pooled_result <- run_contingency_tests(
    tbl = table(df$race, df[[outcome_col]]),
    analysis_level = "Pooled",
    stratum_label = "All (Pooled)",
    outcome_label = outcome_label,
    B = B
  )
  
  stratified_result <- df %>%
    group_by(diabetes_treatment) %>%
    group_modify(~ {
      run_contingency_tests(
        tbl = table(.x$race, .x[[outcome_col]]),
        analysis_level = "Stratified",
        stratum_label = as.character(.y$diabetes_treatment),
        outcome_label = outcome_label,
        B = B
      )
    }) %>%
    ungroup()
  
  # binding rows
  bind_rows(pooled_result, stratified_result) %>%
    select(outcome, analysis_level, stratum, test_type,
           statistic, parameter, p.value, method)
}

# binding rows for pooled and stratified tests
simulation_data <- race_efficacy_simulation(n_pool = 500, seed = 1555)
sim_models <- simulation_models_evaluation(simulation_data)

sim_pooled_and_stratified_tests <- bind_rows(
  run_pooled_and_stratified_tests(simulation_data, "A1C_controlled",
                                  A = 2000),
  run_pooled_and_stratified_tests(simulation_data, "max_glu_serum_controlled", 
                                  A = 2000)
)

# writing pooled and stratified analyses as .csv
write.csv(
  sim_pooled_and_stratified_tests,
  file.path("analysis", "sim_pooled_and_stratified_tests.csv"),
  row.names = FALSE
)
