#' @description - this .R script will run statistical tests and analyses from 
#' the cleaned diabetes data frame using pooled and stratified groups.
#' 
#' @param - a simulation data frame based off race, drug status, and efficacy 
#' (maximum glucose serum status and A1C levels) from the diabetic_data.csv.
#'
#' @return - csv file of summary tables of pooled and stratified groups.

# load libraries
library(readr)
library(dplyr)
library(ggplot2)

# load source
source("diabetes_treatment_functions.R") 

# chi-square analysis
glu_serum_chi_sq <- chisq.test(table(clean_diabetic_df$race, 
                              clean_df$max_glu_serum_controlled))

A1C_chi_sq <- chisq.test(table(clean_diabetic_df$race, 
                                    clean_df$A1C_controlled))
  
# fisher's exact test for each drug
glu_serum_met_fisher <- fisher.test(table(clean_diabetic_df$race,
                                      clean_diabetic_df$metformin_treated))

A1C_met_fisher <- fisher.test(table(clean_diabetic_df$race,
                                 clean_diabetic_df$metformin_treated))

glu_serum_gli_fisher <- fisher.test(table(clean_diabetic_df$race,
                                  clean_diabetic_df$glimepiride_treated))

A1C_gli_fisher <- fisher.test(table(clean_diabetic_df$race,
                                  clean_diabetic_df$glimepiride_treated))

glu_serum_glip_fisher <- fisher.test(table(clean_diabetic_df$race,
                                    clean_diabetic_df$glipizide_treated))

A1C_gli_glip_fisher <- fisher.test(table(clean_diabetic_df$race,
                                    clean_diabetic_df$glipizide_treated))
  
# logistic regression for each drug
serum_logistic_met_reg <- glm(max_glu_serum_controlled ~ 
                            metformin_treated * race, data = clean_df, 
                          family = binomial)
  
A1C_logistic_met_reg <- glm(A1C_controlled ~ 
                        metformin_treated * race, data = clean_df, 
                        family = binomial)

serum_logistic_gli_reg <- glm(max_glu_serum_controlled ~ 
                                glimepiride_treated * race, data = clean_df, 
                              family = binomial)

A1C_logistic_gli_reg <- glm(A1C_controlled ~ 
                              glimepiride_treated * race, data = clean_df, 
                            family = binomial)

serum_logistic_glip_reg <- glm(max_glu_serum_controlled ~ 
                                glipizide_treated * race, data = clean_df, 
                              family = binomial)

A1C_logistic_glip_reg <- glm(A1C_controlled ~ 
                              glipizide_treated * race, data = clean_df, 
                            family = binomial)

# synthetic simulation 
simulation_df <- race_efficacy_simulation(n_pool = 500, seed = 1555)

write.csv(simulation_df, 
          "simulation_simulation_data.csv", 
          row.names = FALSE)

# summarize pooled and stratified
simulation_models <- simulation_models_evaluation(simulation_df)

summary(simulation_models$pooled)

summary(simulation_models$stratified)

# export summary tables to CSV
pooled <- as.data.frame(summary(simulation_models$pooled)$coefficients)
stratified <- as.data.frame(summary(simulation_models$pooled)$coefficients)

write.csv(pooled, "simulation/pooled_summary.csv")
write.csv(stratified,"simulation/stratified_summary.csv")
