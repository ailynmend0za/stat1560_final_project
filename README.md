# STAT1560: Using R for Data Analysis
# Assessment of Treatment Efficacy Across Different Racial Groups of Type 2 Diabetes Patients 

# December 15, 2026

# Project Purpose & Description
The purpose of this project is to develop a well-structured data analysis pipeline with R programming to answer a concise and reproducible research question. Additional criteria of this project include control flow, utilizing R libraries and data structures, and developing statistical analysis of provided data. Regarding the specific focus, this project aims to assess the efficacy of diabetes treatments in patients with type 2 diabetes.

# Motivation & Research Question 
Diabetes mellitus (more commonly known as diabetes) is a chronic human disease that causes dysregulated glucose (blood sugar) levels and can lead to a variety of symptoms (e.g., unintended weight changes, visual disturbances, increased hunger, and increased fatigue). Diabetes is very prevalent, as around 589 million adults are diagnosed with diabetes worldwide, with an estimate that the total number of diabetes diagnoses will increase to around 853 million by 2050.[^1]

Diabetes is complex, with symptoms varying across patients, and this increases the range of known and potential treatments for diabetes patients. Therefore, it is important to assess the efficacy of different treatments (relative to patient demographics) to better interpret treatment specificity and distribution.

Given this information, the corresponding research question goes as follows: 
- In patients diagnosed with type 2 diabetes, how does the efficacy of different, targeted treatments vary across racial groups?

NOTE: The variables regarding this research question are primarily categorical. Therefore, to test the efficacy of different treatments relative to race, statistical tests (e.g., Chi-squared analysis and Fisher’s exact test) will be conducted.

# Data & Data Cleaning Process
The primary data source for this project is the diabetic_data.csv file provided (from the STAT1560 Canvas page). Variables of interest from diabetic_data.csv will be extracted into a clean data frame. After data cleaning, a pipeline will be further developed to tidy the data for effective statistical analysis and visualization of patient distribution. (The layout of this pipeline can be found in the Programming Design Section of this README.)

NOTE: It should be clarified that “treatment efficacy” relative to patient demographics and treatment will be represented through maximum glucose serum levels and hemoglobin A1C (HbA1C) levels (which are provided in the diabetic_data.csv file). 
 
# Programming Design
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/f0e5cb870179decba0353f3e0d06a74d8c0c1b30/programming_design.jpg)

# Libraries
Below are the following R libraries used for each .R script of the pipeline:
- diabetes_treatments_functions.R: readr, tidyverse, dplyr, gtsummary, gt.
- diabetes_treatments_testing.R: readr, dplyr, testthat.
- diabetes_treatments_analysis.R: readr, tidyverse, dplyr, ggplot2, broom.

# Reproducibility (Simulation)
Variation in treatment efficacy can be masked or lost when analyzed solely at the population level. Therefore, it is important to use simulations to better establish and interpret findings. Therefore, developing and using simulations will test and evaluate how statistical models detect racial group variations and treatment efficacy for different sample sizes. 

Components of this simulation include:
- Usage of n_pool = sample size per racial group.
- Usage of random seed for reproducibility and sensitivity testing.
- Usage of rbinom() to generate/simulate binary outcomes (0; 1) from a binomial distribution.
- Usage of race- and treatment-dependent success probabilities to introduce heterogeneity and random sampling.
- Usage of prob = prob_success for maximum glucose serum and A1C levels to properly evaluate drug efficacy (i.e., normal (controlled) levels, where controlled = 1.

# Tests & Checks
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/db55dd227862bdcae0909264719bc92aed3d640e/simulation_test.jpg)

For the simulation in diabetes_functions_testing.R, test_that() was used to verify code and simulation reproducibility. 

# Results & Interpretations

## Raw (Empirical) Data Graph
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/8434c65b8ca8fc5fdac8c07b9c20ac1b7a1f031c/analysis/empirical_max_glu_serum_.png)

![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/8434c65b8ca8fc5fdac8c07b9c20ac1b7a1f031c/analysis/empirical_a1c_by_race.png)

## Raw (Empirical) Data Statistical Analysis Results
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/7e8dfe74e34147568664874971e9b599512cc25f/empirical_stat_results.jpg)

Fisher’s Exact Test:
- Metformin was found to have a statistically significant (p-value < 0.05) association with normal maximum glucose serum and A1C levels (after treatment); however, glimepiride and glipizide showed no statistically significant association.

Chi-Squared: 
- There is a statistically significant association (p-value < 0.05) between race and normal maximum glucose serum and A1C levels (after treatment).
- High statistic indicates observed counts differ very sharply from what is expected from the null hypothesis. 

## Simulated Data Graph
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/8434c65b8ca8fc5fdac8c07b9c20ac1b7a1f031c/analysis/glu_simulation_efficacy_plot.png)
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/8434c65b8ca8fc5fdac8c07b9c20ac1b7a1f031c/analysis/A1C_simulation_efficacy_plot.png)

## Simulated Data Statistical Analysis Results
![image_alt](https://github.com/ailynmend0za/stat1560_final_project/blob/8434c65b8ca8fc5fdac8c07b9c20ac1b7a1f031c/simulation_stat_results.jpg)

Fisher’s Exact Test:
- Stratum 1 from the pooled data (controlled/normal) maximum glucose serum and A1C levels show statistically significant associations (p-value < 0.001). Stratum 0 (not controlled) shows no significant association (pooled data).

Chi-Squared: 
- Stratum 1 (controlled/normal) from the pooled data show strong statistical significance (p-value < 0.001). Stratum 0 shows no significant association. (Similar results to the Fisher's Exact Test.)

# Future Directions
Future directions should focus on additional mathematical testing (e.g., logistic regression) in order to control potential confounding variables, account for covariates, and maximize validity of findings. Moreover, future directions should focus on developing more rigorous simulations for better assessment of data,
conducting studies with more distributed groupings of race/categorical outcomes, and stronger indicators for measuring drug efficacy.

# References 
[^1] International Diabetes Federation. Global. Diabetes Atlas. April 4, 2025. Accessed November 21, 2026. https://diabetesatlas.org/data-by-location/global/
