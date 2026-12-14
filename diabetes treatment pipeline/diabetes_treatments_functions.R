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
