#' @description - this .R script will statistical tests and regression models 
#' from the cleaned diabetes data frame (found in diabetes_treatments_functions). 
#' this .R script also includes visual graphs from raw data and simulated data.
#' 
#' @param - the cleaned diabetes data frame (found in diabetes_treatments_functions
#' and a simulation data frame based from the cleaned diabetes dataframe.
#'
#' @return - statistical test outputs and regression models (CSV format) and 
#' graphs (png).

# load libraries
library(readr)     
library(dplyr)      
library(ggplot2) 
library(broom)      
library(gtsummary)

# load source
source("diabetes_treatments_functions.R")

# load clean df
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

# chi-square analysis for each drug in terms of efficacy (raw data)
# efficacy = determined by max_glu_serum_controlled and 
# A1C_controlled
glu_serum_chi_sq <- chisq.test(table(clean_diabetic_df$race, 
                                     clean_diabetic_df$
                                       max_glu_serum_controlled))

A1C_chi_sq <- chisq.test(table(clean_diabetic_df$race, 
                               clean_diabetic_df$A1C_controlled))

# fisher's exact test for each drug relative to max_glu_serum_cateogries
# and A1C_categories (raw data)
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

A1C_glip_fisher <- fisher.test(table(clean_diabetic_df$glipizide_treated,
                                     clean_diabetic_df$A1C_categories),
                               simulate.p.value = TRUE)

# logistic regression for each drug (raw data)
serum_logistic_met_reg <- glm(max_glu_serum_controlled ~ 
                                metformin_treated * race, 
                              data = clean_diabetic_df, 
                              family = binomial)

A1C_logistic_met_reg <- glm(A1C_controlled ~ metformin_treated * race, 
                            data = clean_diabetic_df, 
                            family = binomial)

serum_logistic_gli_reg <- glm(max_glu_serum_controlled ~ 
                                glimepiride_treated * race, 
                              data = clean_diabetic_df, 
                              family = binomial)

A1C_logistic_gli_reg <- glm(A1C_controlled ~ glimepiride_treated * race, 
                            data = clean_diabetic_df, 
                            family = binomial)

serum_logistic_glip_reg <- glm(max_glu_serum_controlled ~ 
                                 glipizide_treated * race, 
                               data = clean_diabetic_df, 
                               family = binomial)

A1C_logistic_glip_reg <- glm(A1C_controlled ~ glipizide_treated * race, 
                             data = clean_diabetic_df, 
                             family = binomial)

# exporting chi-square and fisher's exact tests to CSV
empirical_hypothesis_tests <- bind_rows(
  tidy(glu_serum_chi_sq) %>% mutate(test = "Chi-Square: Race vs Max Glucose Serum"),
  tidy(A1C_chi_sq) %>% mutate(test = "Chi-Square: Race vs A1C"),
  tidy(glu_serum_met_fisher) %>% mutate(test = "Fisher's: Metformin vs Max Glucose Serum"),
  tidy(A1C_met_fisher) %>% mutate(test = "Fisher's: Metformin vs A1C"),
  tidy(glu_serum_gli_fisher) %>% mutate(test = "Fisher's: Glimepiride vs Max Glucose Serum"),
  tidy(A1C_gli_fisher) %>% mutate(test = "Fisher's: Glimepiride vs A1C"),
  tidy(glu_serum_glip_fisher) %>% mutate(test = "Fisher's: Glipizide vs Max Glucose Serum"),
  tidy(A1C_glip_fisher) %>% mutate(test = "Fisher's: Glipizide vs A1C")
) %>%
  select(test, statistic, p.value, method)

write.csv(empirical_hypothesis_tests, 
          "analysis/empirical_hypothesis_tests.csv", 
          row.names = FALSE)

# export all 6 logistic regression models to CSV (as odds ratios with 95% CIs)
empirical_logistic_models <- bind_rows(
  tidy(serum_logistic_met_reg, exponentiate = TRUE, conf.int = FALSE) %>% mutate(model = "Metformin - Glucose Serum"),
  tidy(A1C_logistic_met_reg, exponentiate = TRUE, conf.int = FALSE) %>% mutate(model = "Metformin - A1C"),
  tidy(serum_logistic_gli_reg, exponentiate = TRUE, conf.int = FALSE) %>% mutate(model = "Glimepiride - Glucose Serum"),
  tidy(A1C_logistic_gli_reg, exponentiate = TRUE, conf.int = FALSE) %>% mutate(model = "Glimepiride - A1C"),
  tidy(serum_logistic_glip_reg, exponentiate = TRUE, conf.int = FALSE) %>% mutate(model = "Glipizide - Glucose Serum"),
  tidy(A1C_logistic_glip_reg, exponentiate = TRUE, conf.int = FALSE) %>% mutate(model = "Glipizide - A1C")
) %>%
  select(model, term, estimate, std.error, statistic, p.value)

write.csv(empirical_logistic_models, 
          "analysis/empirical_logistic_models.csv", 
          row.names = FALSE)

# ggplot of maximum glucose serum (raw data)
empirical_max_glu_serum_plot <- ggplot(clean_diabetic_df, aes(x = race, fill = max_glu_serum_cateogries)) +
  geom_bar(position = "fill") +
  labs(title = "Empirical Maximum Glucose Serum Level Distribution by Racial Group",
       x = "Racial Group",
       y = "Proportion of Patients",
       fill = "Maximum Glucose Serum Status") +
  theme_minimal()

# save
ggsave("analysis/empirical_max_glu_serum_.png", empirical_max_glu_serum_plot, width = 8, height = 5)

# ggplot of A1C (raw data)
empirical_a1c_plot <- ggplot(clean_diabetic_df, aes(x = race, fill = A1C_categories)) +
  geom_bar(position = "fill") +
  labs(title = "Empirical A1C Level Distribution by Racial Group",
       x = "Racial Group",
       y = "Proportion of Patients",
       fill = "A1C Levels Status") +
  theme_minimal()

# save
ggsave("analysis/empirical_a1c_by_race.png", empirical_a1c_plot, width = 8, height = 5)


# control graphs only
# empirical maximum glucose serum control rate (by race)
empirical_glu_summary <- clean_diabetic_df %>%
  group_by(race) %>%
  summarise(prop_controlled = mean(max_glu_serum_controlled), .groups = "drop")

empirical_max_glu_serum_plot <- ggplot(empirical_glu_summary, 
                                       aes(x = race, y = prop_controlled)) +
  geom_col(fill = "skyblue") +
  ylim(0, 1) +
  labs(title = "Empirical Maximum Glucose Serum Control Rate by Racial Group",
       x = "Racial Group",
       y = "Proportion Controlled (Normal Glucose Serum)") +
  theme_minimal()

print(empirical_max_glu_serum_plot)

# save
ggsave("analysis/empirical_max_glu_serum.png", empirical_max_glu_serum_plot, width = 8, height = 5)

# empirical A1C control rate by race
empirical_a1c_summary <- clean_diabetic_df %>%
  group_by(race) %>%
  summarise(prop_controlled = mean(A1C_controlled), .groups = "drop")

empirical_a1c_plot <- ggplot(empirical_a1c_summary, 
                             aes(x = race, y = prop_controlled)) +
  geom_col(fill = "grey") +
  ylim(0, 1) +
  labs(title = "Empirical A1C Control Rate by Racial Group",
       x = "Racial Group",
       y = "Proportion Controlled (Normal A1C)") +
  theme_minimal()

ggsave("analysis/empirical_a1c_by_race.png", empirical_a1c_plot, width = 8, height = 5)

# simulation graphs
# plot of simulated treatment efficacy across racial groups 
# (comparing treated vs untreated)
# for maximum glucose serum
glu_sim_summary_plot <- sim_data %>%
  group_by(race, diabetes_treatment) %>%
  summarise(prop_controlled = mean(max_glu_serum_controlled), .groups = "drop") %>%
  mutate(treatment_status = if_else(diabetes_treatment == 1, "Treated", "Untreated"))

glu_simulation_efficacy_plot <- ggplot(glu_sim_summary_plot, 
                                       aes(x = race, y = prop_controlled, fill = treatment_status)) +
  geom_col(position = "dodge") +
  labs(title = "Simulated Maximum Glucose Serum Control Rate by Racial Group and Treatment Status",
       x = "Racial Group",
       y = "Proportion Controlled (Normal Maximum Glucose Serum)",
       fill = "Treatment Status") +
  theme_minimal()

# save the ggplot object (not the data frame!)
ggsave("analysis/glu_simulation_efficacy_plot.png", 
       glu_simulation_efficacy_plot, width = 8, height = 5)

# plot of simulated treatment efficacy across racial groups 
# (comparing treated vs untreated)
# for A1C
sim_summary_plot <- sim_data %>%
  group_by(race, diabetes_treatment) %>%
  summarise(prop_controlled = mean(A1C_controlled), .groups = "drop") %>%
  mutate(treatment_status = if_else(diabetes_treatment == 1, "Treated", "Untreated"))

A1C_simulation_efficacy_plot <- ggplot(sim_summary_plot, 
                                   aes(x = race, y = prop_controlled, fill = treatment_status)) +
  geom_col(position = "dodge") +
  labs(title = "Simulated A1C Control Rate by Racial Group and Treatment Status",
       x = "Racial Group",
       y = "Proportion Controlled (Normal A1C)",
       fill = "Treatment Status") +
  theme_minimal()

# save
ggsave("analysis/simulation_efficacy_plot.png", A1C_simulation_efficacy_plot,
       width = 8, height = 5)
