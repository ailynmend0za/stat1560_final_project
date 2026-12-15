#' @description - this .R script will test the simulation from 
#' diabetes_treatment_functions.R, which contains pooled and 
#' stratified groups, using test_that. 
#' the purpose is to verify that the simulation is functional 
#' before running formal analyses.
#'
#' @param - a data frame of a developed simulation evaluates 
#' variation of treatment efficacy across racial groups 
#  with a binomial distribution and random, implemented 
#' success rates. the simualtion contains categories of:
#' race, drug status, maximum glucose serum status, and A1C levels
#' (from the diabetic_data.csv). 
#' 
#' @return - printed test_that (pass/fail) results.

# load libraries
library(readr)
library(testthat)
library(dplyr)

# testing simulation
test_that("race_efficacy_simulation generates 
          and returns reproducible outputs", {
  if (!exists("race_efficacy_simulation")) {
    source("diabetes_treatments_functions.R")
  }
  
  # simulations; running two simulations to double-check
  # 150 people per group (for each race)
  simulation_1 <- race_efficacy_simulation(n_pool = 150, seed = 1555)
  simulation_2 <- race_efficacy_simulation(n_pool = 150, seed = 1555)
  
  # expecting 750 because there are 5 racial groups (from the original df)
  # 150 people per group
  expect_equal(nrow(simulation_1), 750)
  
  # expecting seed consistently for both simulations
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
