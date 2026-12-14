#' @description - the first portion of this .R script contains functions to 
#' clean, isolate, and gather key variables of interests (e.g., race, drugs, 
#' maximum glucose serum, and A1C levels) from the diabetes_data.csv file.
#' 
#' @param - a dataframe with raw patient records from diabetic_data.csv.
#' 
#' @return - first portion: a csv file of the table summary from the (cleaned) 
#' diabetes dataframe including categories of race, drug treatment status 
#' (metformin, glimepiride, & glipizide), maximum glucose serum status, and
#' A1C status.

# loading libraries
library(readr)
library(tidyverse)
library(dplyr)
library(gtsummary)

# selecting variables of interest from df
clean_diabetic_df <- diabetic_df %>% 
  select(race, metformin, glimepiride, glipizide, 
         max_glu_serum, A1Cresult) %>% 
  
  # grouping by race
  group_by(race) %>% 
  
  # filtering out NA equivalents
  # filtered out "Down" since it was not accounted for 
  # in the other two drugs (this is also a limitation)
  filter(race != "?",
         metformin != "Down",
         glipizide != "Down",
         max_glu_serum != "None",
         A1Cresult != "None") %>% 
  
  # categorizing provided entries of each selected drug to
  # treated vs untreated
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
    
    # categorizing values of provided maximum glucose serum levels
    # and A1C levels 
    max_glu_serum_cateogries = case_when(
      max_glu_serum == "Norm" ~ "Normal",
      max_glu_serum == ">200" ~ "High",
      max_glu_serum == ">300" ~ "Very High"),
    
    A1C_categories = case_when(
      A1Cresult == "Norm" ~ "Normal",
      A1Cresult == ">7" ~ "High",
      A1Cresult == ">8" ~ "Very High"))

# write table summary as a csv file
clean_diabetic_df %>%
  tbl_summary(
    by = race, 
    include = c(metformin_treated, glimepiride_treated,
                glipizide_treated, max_glu_serum_cateogries,A1C_categories),
    label = list(metformin_treated = "Status of Metformin",
                 glimepiride_treated = "Status of Glimepiride",
                 glipizide_treated = "Status of Glipizide",
                 max_glu_serum_cateogries = "Status of Maximum Glucose Serum",
                 A1C_categories = "Status of A1C Levels"))

#' @description - the second portion of this .R script contains functions to 
#' develop and evaluate a simulation. this simulation aims to show treatment 
#' efficacy varying by race by pooling. this can be masked when analyzing at 
#' the population-level only, hence, the usage of pooling.
#' more specifically, the simulation will verify variation of treatment 
#' efficacy across racial groups by comparing stratified and pooled populations.  
#'
#' @param - a simulation data frame based off race, drug status, and efficacy 
#' (maximum glucose serum status and A1C levels) from the diabetic_data.csv.
#' 
#' @return - 1. dataframe containing (simulated) race, binary drug treatments,
#' random probability successes per racial group, and binary outcome indicators
#' of drug efficacy (maximum glucose serum status and A1C levels)
#' 2. a list (and csv) of pooled and stratified groups.

# simulation functions
# n_pool = n per group
race_efficacy_simulation <- function(n_pool = 500, seed = 1555) {
  set.seed(seed)
  
  # data frame
  simulation_df <- data.frame(
    race = rep(c("Caucasian", "AfricanAmerican",
                 "Hispanic", "Asian", "Other"),
               each = n_pool),
    diabetes_treatment = rbinom(n_pool * 5, size = 1, prob = 0.5))
  
  # defining variation of drug efficacy for all 5 racial groups in the data frame
  # establishing random probability successes for each race
  simulation_df <- simulation_df %>%
    mutate(prob_success = case_when(
      race == "Caucasian" ~ if_else(diabetes_treatment == 1, 0.75, 0.20),
      race == "AfricanAmerican" ~ if_else(diabetes_treatment == 1, 0.55, 0.20),
      race == "Hispanic" ~ if_else(diabetes_treatment == 1, 0.60, 0.20),
      race == "Asian" ~ if_else(diabetes_treatment == 1, 0.30, 0.20),
      race == "Other" ~ if_else(diabetes_treatment == 1, 0.30, 0.20)),
      max_glu_serum_controlled = rbinom(n(), size = 1, prob = prob_success),
      A1C_controlled = rbinom(n(), size = 1, prob = prob_success)
    )
  
  return(simulation_df)
}

# evaluation of simulation
# glm = generalized linear model 
simulation_models_evaluation <- function(simulation_df) {
  pooled_model <- glm(A1C_controlled ~ diabetes_treatment, 
                      data = simulation_df, 
                      family = binomial)
  stratified_model <- glm(A1C_controlled ~ diabetes_treatment * race, 
                          data = simulation_df, 
                          family = binomial)
  
  list(pooled = pooled_model, stratified = stratified_model)
} 

sim_data <- race_efficacy_simulation(n_pool = 500, seed = 1555)
write.csv(sim_data, "~/simulation/simulation_data.csv", row.names = FALSE)

sim_models <- simulation_models_evaluation(sim_data)
write.csv(summary(sim_models$pooled)$coefficients,
          "~/simulation/pooled_summary.csv")
write.csv(summary(sim_models$stratified)$coefficients,
          "~/simulation/stratified_summary.csv")
