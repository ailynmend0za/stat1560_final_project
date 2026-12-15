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

test_that("race_efficacy_simulation generates 
          and returns reproducible outputs", {
  if (!exists("race_efficacy_simulation")) {
    source("diabetes_treatments_functions.R")
  }
  
  # simulations 
  simulation_1 <- race_efficacy_simulation(n_pool = 150, seed = 1555)
  simulation_2 <- race_efficacy_simulation(n_pool = 150, seed = 1555)
  
  # expecting 750 because there are 5 racial groups (from the original df)
  # 150 people per group
  expect_equal(nrow(simulation_1), 750)
  
  # also expecting seed consistently for both simulations
  expect_identical(simulation_1$max_glu_serum_controlled, 
                   simulation_2$max_glu_serum_controlled)
  expect_identical(simulation_1$A1C_controlled, simulation_2$A1C_controlled)
  
  # verifying that both efficacy outcomes contain only binary 0/1 values 
  # (1 = controlled/normal)
  expect_true(all(simulation_1$max_glu_serum_controlled %in% c(0, 1)))
  expect_true(all(simulation_1$A1C_controlled %in% c(0, 1)))
})

# testing pooled and stratified from simulation
test_that("simulation_models_evaluation returns pooled 
          and stratified contingency tables", {
  if (!exists("simulation_models_evaluation")) {
    source("diabetes_treatments_functions.R")
  }
  
  simulation_df <- race_efficacy_simulation(n_pool = 50, seed = 44)
  simulation_models <- simulation_models_evaluation(simulation_df)
  
  # checking types
  expect_type(simulation_models, "list")
  expect_named(simulation_models, c("pooled", "stratified"))
  expect_named(simulation_models$pooled, c("A1C_controlled", 
                                           "max_glu_serum_controlled"))
  expect_named(simulation_models$stratified, c("A1C_controlled", 
                                               "max_glu_serum_controlled"))
})
