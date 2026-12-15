# stat1560_final_project

# Project Title
Assessment of Diabetes Treatment Efficacy Across Race in Type 2 Diabetes Patients

# Project Description
This project aims to assess the efficacy of diabetes treatments in patients with type 2 diabetes. 

# Motivation & Research Question 
Diabetes mellitus (more commonly known as diabetes) is a chronic human disease that causes dysregulated glucose (blood sugar) levels and can lead to a variety of symptoms (e.g., unintended weight changes, visual disturbances, increased hunger, and increased fatigue). Diabetes is very prevalent, as around 589 million adults are diagnosed with diabetes worldwide, with an estimate that the total number of diabetes diagnoses will increase to around 853 million by 2050.1 Diabetes is complex because its symptoms vary across patients, which increases the range of known and potential treatments for patients with diabetes. Therefore, it is important to assess the efficacy of different treatments (relative to patient demographics) to better interpret treatment specificity, distribution, and maximize ethicality.

In patients diagnosed with diabetes, how does the efficacy of different treatments vary across race? 
NOTE: The relative variables regarding this research question are primarily categorical. Therefore, to test the efficacy of different treatments relative to race, statistical tests such as Chi-square analysis and Fisher’s exact test will be conducted.

# Data
The primary data source for this project is the diabetic_data.csv file provided in STAT1560 (Using R for Data Analysis) from the STAT1560 Canvas. Variables of interest from diabetic_data.csv will be extracted. A pipeline will be developed to tidy the data for effective visualization, statistical analysis, and interpretation.
NOTE: It should be stated that “treatment efficacy” relative to patient demographics and treatment will be represented through maximum serum glucose levels and hemoglobin A1C (HbA1C) levels (which are all provided in the diabetic_data.csv file). 

# Data Cleaning Process
This process isolated variables of interest and removed any variables not necessary to this project. 

# Programming Design
diabetes_data.csv -> diabetes_treatments_functions.R 
from diabetes_treatments_functions.R –> diabetes_treatments_analysis.R and diabetes_treatments_testing.R

# Tests and Checks


# Reproducibility 


# Results & Interpretation
Fisher’s: Metformin was found to have a statistically significant (p-value < 0.05) association with normal maximum glucose serum and A1C levels (after treatment); however, glimepiride and glipizide showed no statistically significant association.
Chi-squared: There is a statistically significant association (p-value < 0.05) between race and normal maximum glucose serum and A1C levels (after treatment).
Limitations of both statistical analyses include:
Sample imbalances (e.g., uneven distribution of racial groups).
Limited reference data (as I simply extracted the original .csv file from Canvas).
Simulations of data are practical for analysis and reproducibility of data.

# Future Directions
Future directions should focus on additional mathematical testing (e.g., logistic regression) in order to control potential confounding variables, account for covariates, and maximize validity of findings. Moreover, future directions should focus on developing more rigorous simulations for better assessment of data,
conducting studies with more distributed groupings of race/categorical outcomes, and stronger indicators of measuring drug efficacy.
