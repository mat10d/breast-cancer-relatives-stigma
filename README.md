# Understanding Breast Cancer through the eyes of kin

## A mixed-methods analysis of knowledge, attitudes, and stigma among patient relatives in Nigeria

**Principal Investigator:** Olalekan Olasehinde
**Journal:** JCO Global Oncology
**Publication Status:** Accepted for publication (link to be added upon online publication)

---

## Overview

This repository contains the reproducible analysis code for a cross-sectional study comparing breast cancer knowledge, attitudes, and stigma between two cohorts in Nigeria:

- **Community cohort:** Women from the general community without known breast cancer exposure
- **Relatives cohort:** Women who are relatives of breast cancer patients

The study examines differences in:
- Breast cancer risk factor knowledge
- Symptom recognition
- Help-seeking behaviors
- Screening practices
- Stigma perceptions
- Information sources

---

## Repository Structure

```
.
├── README.md                           # This file
├── analysis_breast_cancer_relatives.R  # Main analysis script
├── excel_to_csv_converter.R           # Utility script for Excel to CSV conversion
├── Relatives_22_02_2025.csv           # Source data file
├── .gitignore                         # Git ignore rules
└── outputs/                           # Generated outputs (created when running analysis)
    ├── cohort_tables_*.xlsx           # Cohort comparison tables
    ├── section*_tables.xlsx           # Analysis tables by section
    ├── Figure*.pdf                    # Manuscript figures (PDF)
    └── Figure*.png                    # Manuscript figures (PNG)
```

---

## Data

### Source Data

**File:** `Relatives_22_02_2025.csv`

This dataset contains survey responses from participants collected via REDCap. The data includes:

- Sociodemographic characteristics (age, education, wealth indicators)
- Breast cancer awareness and knowledge
- Risk factor recognition (13 evidence-based factors)
- Symptom knowledge (15 recognized symptoms)
- Help-seeking behaviors and screening practices
- Stigma perceptions (27-item stigma scale)
- Family cancer history
- Information sources

**Sample size:**
- Community cohort: N varies after exclusions
- Relatives cohort: N varies after exclusions

**Exclusion criteria:**
1. Male participants (study focused on women)
2. Community women with family history of breast cancer or who knew someone with breast cancer

### Missing Data Codes

The following codes represent missing or non-response data:
- `-666`: Patient does not know
- `-777`: Patient refused to answer
- `-888`: Missing in case notes
- `-999`: Other missing (with comment for reason)

These are automatically converted to `NA` during preprocessing.

---

## Analysis Workflow

### Prerequisites

Install the required R packages:

```r
install.packages(c(
  "Hmisc",      # Statistical functions
  "dplyr",      # Data manipulation
  "tidyr",      # Data tidying
  "data.table", # Fast data operations
  "psych",      # PCA analysis for wealth index
  "ggplot2",    # Data visualization
  "tidyverse",  # Data science toolkit
  "knitr",      # Report generation
  "kableExtra", # Table formatting
  "openxlsx",   # Excel file operations
  "sjlabelled", # Variable labeling
  "patchwork",  # Combining plots
  "scales",     # Scale functions
  "readxl",     # Reading Excel files (for converter)
  "stringr"     # String operations (for converter)
))
```

### Running the Analysis

1. **Set working directory:**

```r
setwd("/path/to/git_repo")
```

2. **Run the main analysis script:**

```r
source("analysis_breast_cancer_relatives.R")
```

The script will:
- Load and preprocess the data
- Calculate wealth quintiles using PCA
- Generate descriptive tables for all analysis sections
- Perform statistical tests (logistic regression, chi-square, Mann-Whitney U)
- Create knowledge scores
- Generate manuscript figures
- Save all outputs to the working directory

### Expected Outputs

**Tables (Excel format):**
- `cohort_tables_collected.xlsx` - Cohort composition before exclusions
- `cohort_tables_analyzed.xlsx` - Cohort composition after exclusions
- `section1_tables.xlsx` - Sociodemographic characteristics
- `section2_tables.xlsx` - Breast cancer awareness
- `section3_tables.xlsx` - Risk factor knowledge
- `section4_tables.xlsx` - Symptom knowledge
- `section5_tables.xlsx` - Help-seeking behaviors
- `section6_tables.xlsx` - Breast self-examination practices
- `section7_screening_tables.xlsx` - Mammography screening
- `section8_stigma_tables.xlsx` - Stigma perceptions
- `section9_breast_history.xlsx` - Family history (relatives only)
- `section10_info_sources.xlsx` - Information sources (relatives only)

**Figures (PDF and PNG):**
- `Figure1_Risk_Factor_Knowledge` - Risk factor knowledge comparison
- `Figure2_Symptom_Knowledge` - Symptom knowledge comparison
- `Figure3_Screening_Practices` - Screening practices comparison
- `Figure4_Stigma_Perceptions` - Stigma perceptions comparison
- `wealth_breakdown_plot.pdf` - Wealth distribution by cohort

---

## Key Findings

### Risk Factor Knowledge
- **Overall knowledge score** (out of 13 evidence-based factors): Relatives scored significantly higher than Community (p = 0.003)
- **Family history recognition:** Higher in Relatives cohort
- **Previous breast cancer:** Better recognized in Relatives cohort
- **Being overweight:** Knowledge varied between cohorts

### Symptom Knowledge
- **Overall symptom score** (out of 15 symptoms): Relatives scored significantly higher than Community (p < 0.001)
- **Breast lump:** Most recognized symptom in both cohorts
- **Puckering/dimpling:** Better recognized in Relatives cohort
- **Armpit lump:** Higher recognition in Relatives cohort

### Screening Practices
- **Breast self-examination:** Practice rates differed between cohorts
- **Professional help-seeking:** Relatives more likely to seek help
- **Mammography awareness:** Relatives had better knowledge of where to access mammography

### Stigma Perceptions
- **Blame attribution:** Higher disagreement with blame in Relatives cohort
- **Care provision:** Strong agreement in both cohorts for providing best care
- **Comfort levels:** Relatives more comfortable around breast cancer patients

---

## Statistical Methods

### Descriptive Statistics
- Categorical variables: Frequencies and percentages
- Continuous variables: Mean, standard deviation, median, IQR

### Inferential Statistics
- **Binary outcomes:** Logistic regression
- **Categorical outcomes:** Chi-square test
- **Ordinal outcomes:** Mann-Whitney U test
- **Continuous outcomes:** Wilcoxon rank-sum test

### Wealth Index
Calculated using Principal Component Analysis (PCA) of asset ownership:
- Electricity/solar panel
- Tap water access
- Toilet facilities
- Radio ownership
- Television ownership
- Internet access

The first principal component was divided into quintiles (1 = poorest, 5 = wealthiest).

### Knowledge Scores
- **Risk factor score:** Sum of correct responses to 13 evidence-based risk factors (range: 0-13)
- **Symptom score:** Sum of correct responses to 15 recognized symptoms (range: 0-15)

---

## Reproducibility

This analysis is fully reproducible. To replicate the results:

1. Clone this repository
2. Ensure you have R (version 4.0 or higher recommended)
3. Install required packages (see Prerequisites)
4. Run `analysis_breast_cancer_relatives.R`

The same random seed is not required as the analysis does not involve random processes (except for PCA, which is deterministic given the data).

---

## Utility Scripts

### Excel to CSV Converter

The `excel_to_csv_converter.R` script converts Excel output files to CSV format for easier sharing and version control.

**Usage:**

```r
source("excel_to_csv_converter.R")

# Convert all Excel files in current directory
convert_excel_to_csv()

# Interactive mode with prompts
run_conversion()

# Verify converted files
verify_csv_exports()
```

---

## Citation

**Please cite this work as:**

Olasehinde O, et al. Understanding Breast Cancer through the eyes of kin: A mixed-methods analysis of knowledge, attitudes, and stigma among patient relatives in Nigeria. JCO Global Oncology. [Year]. [DOI to be added upon publication]

---

## Data Availability

The de-identified dataset used in this analysis is included in this repository (`Relatives_22_02_2025.csv`).

For questions about data access or study methodology, please contact the Principal Investigator.

---

## License

This analysis code is provided for research and educational purposes. If you use or adapt this code, please cite the original publication.

---

## Contact

**Principal Investigator:** Olalekan Olasehinde
**Study:** ARGO (African Research Group in Oncology)

For questions or collaboration inquiries, please contact the study team through the affiliated institution.

---

## Acknowledgments

We thank all study participants for their valuable contributions to this research. This work was conducted as part of the African Research Group in Oncology (ARGO) initiative.

---

**Last updated:** December 2025
