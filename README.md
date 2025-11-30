# Medicaid Claims Analysis (Synthetic Data)

This project analyzes synthetic Medicaid claims data using R.

## What this project does

- Cleans and summarizes synthetic Medicaid claims data  
- Shows monthly Medicaid spending by state  
- Identifies the top ICD-10 diagnosis codes by number of claims  
- Compares spending on autism-related vs other claims  

## Files in this repository

- `analysis.R` – Main R script that generates the dataset, summaries, and plots  
- `synthetic_medicaid_claims.csv` – Synthetic Medicaid claims dataset used by the script  

## How to run the analysis

1. Open the project in **RStudio**
2. Make sure the required packages are installed:

   ```r
   install.packages(c("tidyverse", "lubridate", "scales"))
