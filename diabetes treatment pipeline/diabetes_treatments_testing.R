#' @description - this .R script will test the simulation from 
#' diabetes_treatment_functions.R, which contains functions that develop and 
#' evaluate a simulation that verify variation of treatment efficacy across 
#' racial groups by comparing pooled populations.  
#'
#' @param - a simulation data frame based off race, drug status, and efficacy 
#' (maximum glucose serum status and A1C levels) from the diabetic_data.csv.
#' 
#' @return - testthat pass/fail verification outputs for simulation functions

# load libraries
library(testthat)
library(dplyr)

# load source
source("diabetes_treatments_functions.R") 

# testing the simulation functions using test.that
test_that("race_efficacy_simulation generates and returns 
          reproducible outputs", {
  simulation_1 <- race_efficacy_simulation(n_pool = 150, seed = 1555)
  simulation_2 <- race_efficacy_simulation(n_pool = 150, seed = 1555)
            
# expecting 750 because there are 5 racial groups (from the original df)
# 150 people per group
expect_equal(nrow(simulation_1), 750)
            
# also expecting seed consistently for both simulations
expect_identical(simulation_1$max_glu_serum_controlled,
                 simulation_2$max_glu_serum_controlled)
expect_identical(simulation_1$A1C_controlled,
                 simulation_2$A1C_controlled)

# verification that both efficacy outcomes only contain binary 0/1 values 
# (1 = controlled/normal)
expect_true(all(simulation_1$max_glu_serum_controlled %in% c(0, 1)))
expect_true(all(simulation_1$A1C_controlled %in% c(0, 1)))
          })

# testing the model evaluation function using test.that
test_that("simulation_models_evaluation generates and returns 
          glm outputs", {
simulation_df <- race_efficacy_simulation(n_pool = 50, seed = 44)
simulation_models <- simulation_models_evaluation(simulation_df)

# checking/verifying models and glm
# inherits = checks whether an object belongs to a specific class
# or type
expect_true(inherits(simulation_models$pooled, "glm"))
expect_true(inherits(simulation_models$stratified, "glm"))

# check/verifying that coefficients were estimated and not empty!
expect_true(length(coef(simulation_models$pooled)) > 0)
expect_true(length(coef(simulation_models$stratified)) > 0)
          })
