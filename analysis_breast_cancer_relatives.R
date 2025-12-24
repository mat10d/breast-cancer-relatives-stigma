################################################################################
# Understanding Breast Cancer through the eyes of kin:
# A mixed-methods analysis of knowledge, attitudes, and stigma among
# patient relatives in Nigeria
#
# Principal Investigator: Olalekan Olasehinde
# Journal: JCO Global Oncology
#
# This script performs the statistical analysis for comparing breast cancer
# knowledge, attitudes, and stigma between two cohorts:
# - Community: Women from the general community
# - Relative: Women who are relatives of breast cancer patients
#
# Analysis sections:
# 1. Data loading and preprocessing
# 2. Sociodemographic characteristics
# 3. Breast cancer awareness and knowledge
# 4. Risk factor knowledge
# 5. Symptom knowledge
# 6. Help-seeking behaviors
# 7. Screening practices
# 8. Stigma perceptions
# 9. Family history of cancer
# 10. Information sources
# 11. Manuscript figures generation
################################################################################

# Clear environment
rm(list = ls())

# Load required libraries
library(Hmisc)       # Statistical functions
library(dplyr)       # Data manipulation
library(tidyr)       # Data tidying
library(data.table)  # Fast data operations
library(psych)       # PCA analysis
library(ggplot2)     # Data visualization
library(tidyverse)   # Data science toolkit
library(knitr)       # Report generation
library(kableExtra)  # Table formatting
library(openxlsx)    # Excel file operations
library(sjlabelled)  # Variable labeling
library(patchwork)   # Combining plots
library(scales)      # Scale functions for visualization

################################################################################
# 1. DATA LOADING AND PREPROCESSING
################################################################################

# Read the data
# Note: Update this path to point to your data file location
data <- read.csv('Relatives_22_02_2025.csv')

# Function to replace missing value codes with NA
# In this dataset: -666, -777, -888, -999 represent different types of missing data
replace_with_na <- function(x) {
  if(is.numeric(x)) {
    x[x %in% c(-666, -777, -888, -999)] <- NA
  }
  return(x)
}

# Apply missing value replacement to all columns
data <- as.data.frame(lapply(data, replace_with_na))

################################################################################
# 2. FACTOR VARIABLE SETUP
################################################################################

# Set up factor variables with appropriate levels
# This ensures categorical variables are properly coded for analysis

# Study administration variables
data$redcap_data_access_group <- factor(data$redcap_data_access_group, levels = c("oauth", "qualitative"))
data$cohort <- factor(data$cohort, levels = c("1", "2"))
data$ethnicity <- factor(data$ethnicity, levels = c("1", "2", "3", "4"))
data$sex <- factor(data$sex, levels = c("1", "2"))
data$consent_location <- factor(data$consent_location, levels = c("1", "2"))

# Eligibility variables
data$eligibility_relative <- factor(data$eligibility_relative, levels = c("1", "0"))
data$eligibility_age <- factor(data$eligibility_age, levels = c("1", "0"))
data$eligibility <- factor(data$eligibility, levels = c("1", "0"))
data$patient_evaluable <- factor(data$patient_evaluable, levels = c("1", "0"))
data$patient_status <- factor(data$patient_status, levels = c("1", "0"))
data$eligibility_consent_complete <- factor(data$eligibility_consent_complete, levels = c("0", "1", "2"))

# Sociodemographic variables
data$can_socio_relationship <- factor(data$can_socio_relationship, levels = c("1", "2", "3", "4", "5", "99"))
data$can_socio_education <- factor(data$can_socio_education, levels = c("1", "2", "3", "4", "5", "6", "99"))
data$can_socio_job <- factor(data$can_socio_job, levels = c("1", "0", "99"))
data$can_socio_housing <- factor(data$can_socio_housing, levels = c("1", "2", "3", "4", "99"))

# Asset ownership variables (for wealth index calculation)
data$can_socio_elec <- factor(data$can_socio_elec, levels = c("1", "0", "99"))
data$can_socio_tapwater <- factor(data$can_socio_tapwater, levels = c("1", "0", "99"))
data$can_socio_toilet <- factor(data$can_socio_toilet, levels = c("1", "0", "99"))
data$can_socio_radio <- factor(data$can_socio_radio, levels = c("1", "0", "99"))
data$can_socio_tv <- factor(data$can_socio_tv, levels = c("1", "0", "99"))
data$can_socio_internet <- factor(data$can_socio_internet, levels = c("1", "0", "99"))

# Breast cancer awareness
data$heard_breast_cancer <- factor(data$heard_breast_cancer, levels = c("1", "0"))
data$know_breast_cancer <- factor(data$know_breast_cancer, levels = c("1", "0"))

# Risk factor knowledge variables (1 = Yes, 0 = No, 99 = Did not know, 100 = Did not answer)
risk_factors <- c("can_chance_prev_cancer", "can_chance_alcohol", "can_chance_not_breastfeed",
                 "can_chance_hormone", "can_chance_tightbra", "can_chance_family_plan",
                 "can_chance_overweight", "can_chance_nightbra", "can_chance_fam_member",
                 "can_chance_moneybra", "can_chance_late_child", "can_chance_bewitch",
                 "can_chance_early_period", "can_chance_noact", "can_chance_old",
                 "can_chance_mobilebra", "can_chance_nochild", "can_chance_menopause",
                 "can_chance_exposed")

for(var in risk_factors) {
  data[[var]] <- factor(data[[var]], levels = c("1", "0", "99", "100"))
}

# Symptom knowledge variables
symptom_vars <- c("can_sympt_nipple_position", "can_sympt_nipple_pulling", "can_sympt_nipple_size",
                 "can_sympt_nipple_shape", "can_sympt_rash", "can_sympt_discharge",
                 "can_sympt_bleeding", "can_sympt_fever", "can_sympt_pain", "can_sympt_lump",
                 "can_sympt_color", "can_sympt_puckering_dimpling", "can_sympt_size",
                 "can_sympt_shape", "can_sympt_armpit_lump", "can_sympt_armpit_pain")

for(var in symptom_vars) {
  data[[var]] <- factor(data[[var]], levels = c("1", "0", "99", "100"))
}

# Help-seeking behavior variables
data$can_help_ignore <- factor(data$can_help_ignore, levels = c("1", "0", "99", "100"))
data$can_help_self_med <- factor(data$can_help_self_med, levels = c("1", "0", "99", "100"))
data$can_help_tell_close <- factor(data$can_help_tell_close, levels = c("1", "0", "99", "100"))
data$can_help_trad_healer <- factor(data$can_help_trad_healer, levels = c("1", "0", "99", "100"))
data$can_help_trad_healer_time <- factor(data$can_help_trad_healer_time, levels = c("1", "2", "3", "4"))
data$can_help_seek_time <- factor(data$can_help_seek_time, levels = c("1", "2", "3", "4", "5"))

# Screening practice variables
data$can_check_self <- factor(data$can_check_self, levels = c("1", "0", "99", "100"))
data$can_check_notice <- factor(data$can_check_notice, levels = c("1", "0", "99", "100"))
data$can_check_doctor <- factor(data$can_check_doctor, levels = c("1", "0", "99"))
data$can_check_trad_healer <- factor(data$can_check_trad_healer, levels = c("1", "0", "99"))

# Mammography screening variables
data$screening_mammo_heard <- factor(data$screening_mammo_heard, levels = c("1", "0"))
data$screening_mammo_freq <- factor(data$screening_mammo_freq, levels = c("1", "2", "3", "4", "5", "99"))
data$screening_mammo_where <- factor(data$screening_mammo_where, levels = c("1", "0"))
data$screening_mammo_recommended <- factor(data$screening_mammo_recommended, levels = c("1", "0"))
data$screening_mammo_when <- factor(data$screening_mammo_when, levels = c("1", "2", "3", "4", "5"))
data$screening_mammo_why_most <- factor(data$screening_mammo_why_most, levels = c("1", "2", "3", "4", "5", "6", "7", "8", "9", "10"))
data$screening_prac_examine <- factor(data$screening_prac_examine, levels = c("1", "0"))
data$screening_prac_examine_when <- factor(data$screening_prac_examine_when, levels = c("1", "2", "3", "4", "5"))
data$screening_prac_willing <- factor(data$screening_prac_willing, levels = c("1", "0"))
data$screening_prac_examine_who <- factor(data$screening_prac_examine_who, levels = c("1", "2", "3"))

# Stigma variables (1 = Agree, 2 = Indifferent, 3 = Disagree, 4 = Declined to indicate)
stigma_vars <- c("stigma_ease", "stigma_comfortable", "stigma_difficult", "stigma_talk",
                "stigma_embarassed", "stigma_normal", "stigma_career", "stigma_death",
                "stigma_relationship", "stigma_devastate", "stigma_colleague", "stigma_physdistance",
                "stigma_irritate", "stigma_anger", "stigma_avoid", "stigma_funding",
                "stigma_waste", "stigma_priority", "stigma_care", "stigma_liable",
                "stigma_accountable", "stigma_fault", "stigma_blame", "stigma_loans",
                "stigma_mortgage", "stigma_insurance", "stigma_marriage", "stigma_femininity")

for(var in stigma_vars) {
  data[[var]] <- factor(data[[var]], levels = c("1", "2", "3", "4"))
}

# Family history variables (checkbox format: Unchecked/Checked)
family_history_vars <- paste0("hx_breast___", 1:5)
for(var in family_history_vars) {
  data[[var]] <- factor(data[[var]], levels = c("0", "1"))
}

# Information source variables (checkbox format)
info_source_vars <- paste0("info_source___", 1:9)
for(var in info_source_vars) {
  data[[var]] <- factor(data[[var]], levels = c("0", "1"))
}

data$hx_none <- factor(data$hx_none, levels = c("1", "0"))

################################################################################
# 3. APPLY FACTOR LABELS
################################################################################

# Apply descriptive labels to factor levels for better interpretation

# Cohort
levels(data$cohort) <- c("Community", "Relative")

# Sex
levels(data$sex) <- c("Female", "Male")

# Ethnicity
levels(data$ethnicity) <- c("Hausa", "Igbo", "Yoruba", "Other")

# Education
levels(data$can_socio_education) <- c("None", "Primary", "Some secondary",
                                      "Completed secondary", "Some tertiary",
                                      "Completed tertiary", "Did not answer")

# Housing type
levels(data$can_socio_housing) <- c("Flat/apartment", "Detached house",
                                    "Semi-detached house", "Other", "Did not answer")

# Asset ownership variables
for(var in c("can_socio_elec", "can_socio_tapwater", "can_socio_toilet",
            "can_socio_radio", "can_socio_tv", "can_socio_internet")) {
  levels(data[[var]]) <- c("Yes", "No", "Did not answer")
}

# Yes/No variables
for(var in c("heard_breast_cancer", "know_breast_cancer", "screening_mammo_heard",
            "screening_mammo_where", "screening_mammo_recommended",
            "screening_prac_examine", "screening_prac_willing")) {
  levels(data[[var]]) <- c("Yes", "No")
}

# Risk factors and symptoms (Yes/No/Did not know/Did not answer)
for(var in c(risk_factors, symptom_vars, "can_help_ignore", "can_help_self_med",
            "can_help_tell_close", "can_help_trad_healer", "can_check_self", "can_check_notice")) {
  levels(data[[var]]) <- c("Yes", "No", "Did not know", "Did not answer")
}

# Doctor/healer visit variables
levels(data$can_check_doctor) <- c("Yes", "No", "Did not answer")
levels(data$can_check_trad_healer) <- c("Yes", "No", "Did not answer")

# Time to seek help
levels(data$can_help_seek_time) <- c("Never", "< 1 week", "1 week < 1 month",
                                     "1 month < 3 months", "3 months and above")

# Stigma variables
for(var in stigma_vars) {
  levels(data[[var]]) <- c("Agree", "Indifferent", "Disagree", "Declined to indicate")
}

# Checkbox variables (family history and information sources)
for(var in c(family_history_vars, info_source_vars)) {
  levels(data[[var]]) <- c("Unchecked", "Checked")
}

# Family history none
levels(data$hx_none) <- c("Yes", "No")

################################################################################
# 4. VARIABLE LABEL DICTIONARY
################################################################################

# Create a comprehensive dictionary mapping variable names to their descriptions
# This helps with generating tables and interpreting results

label_dict <- list(
  # Core identification
  "record_id" = "Participant research number (RedCap number)",
  "cohort" = "What was the patients cohort?",
  "ethnicity" = "Participants ethnicity",
  "sex" = "Participants sex",

  # Sociodemographic
  "can_socio_age" = "How old are you?",
  "can_socio_relationship" = "What is your current relationship status?",
  "can_socio_education" = "What is your highest level of education?",
  "can_socio_language" = "What is the main language spoken at your home?",
  "can_socio_job" = "Do you have a job for which you get paid or from which you earn money?",
  "can_socio_housing" = "In what type of dwelling or housing do you live?",
  "can_socio_elec" = "Do you have electricity or a solar panel?",
  "can_socio_tapwater" = "Do you have tap water in your house, compound, or property?",
  "can_socio_toilet" = "Do you have any type of toilet in your house, compound, or property?",
  "can_socio_radio" = "Do you or does anyone living with you have a radio?",
  "can_socio_tv" = "Do you or does anyone living with you have a television?",
  "can_socio_internet" = "Do you or does anyone living with you have internet access on a computer, a laptop or a mobile phone?",
  "quintile" = "Wealth quintile (based on PCA of asset ownership)",

  # Breast cancer awareness
  "heard_breast_cancer" = "Have you ever heard of breast cancer?",
  "know_breast_cancer" = "Do you know of any family members, friends or neighbours who have/had breast cancer?",

  # Risk factors (evidence-based)
  "can_chance_prev_cancer" = "Having had breast cancer previously",
  "can_chance_alcohol" = "Drinking more than 1 bottle of beer or 1 glass of other types of alcohol per day",
  "can_chance_not_breastfeed" = "Not breastfeeding",
  "can_chance_hormone" = "Using hormone replacement therapy",
  "can_chance_family_plan" = "Using hormonal family planning methods (e.g. the pill, injectable contraceptives and implants)",
  "can_chance_overweight" = "Being overweight",
  "can_chance_fam_member" = "Having a family member with breast cancer",
  "can_chance_late_child" = "Having the first child after the age of 30 years",
  "can_chance_early_period" = "Starting your periods early, before the age of 11 years",
  "can_chance_noact" = "Doing little physical activity or manual labour",
  "can_chance_old" = "Aging/growing old",
  "can_chance_nochild" = "Having no children at all",
  "can_chance_menopause" = "Having menopause late, after the age of 55 years",
  "can_chance_exposed" = "Being exposed to dirty air or water",

  # Risk factors (misconceptions)
  "can_chance_tightbra" = "Wearing a tight bra",
  "can_chance_nightbra" = "Wearing a bra all the time, including at night when sleeping",
  "can_chance_moneybra" = "Putting money in ones bra",
  "can_chance_bewitch" = "Bewitched/witchcraft/evil spirits",
  "can_chance_mobilebra" = "Putting a mobile phone in ones bra",

  # Symptoms
  "can_sympt_nipple_position" = "A change in the position of the nipple",
  "can_sympt_nipple_pulling" = "Pulling in of the nipple",
  "can_sympt_nipple_size" = "A change in the size of the nipple, not when pregnant or breast feeding",
  "can_sympt_nipple_shape" = "A change in the shape of the nipple, not when pregnant or breast feeding",
  "can_sympt_rash" = "Nipple rash",
  "can_sympt_discharge" = "Discharge from the nipple, not when pregnant or breast feeding",
  "can_sympt_bleeding" = "Bleeding from the nipple",
  "can_sympt_fever" = "Fever",
  "can_sympt_pain" = "Pain in one or both breasts, not when pregnant or menstruating",
  "can_sympt_lump" = "A lump or thickening in the breast",
  "can_sympt_color" = "A change in colour of the breast skin, not when pregnant or breastfeeding",
  "can_sympt_puckering_dimpling" = "Puckering or dimpling of the breast skin",
  "can_sympt_size" = "A change in the size of the breast, not when pregnant or breastfeeding",
  "can_sympt_shape" = "A change in the shape of the breast, not when pregnant or breastfeeding",
  "can_sympt_armpit_lump" = "A lump or thickening under the armpit/under arm",
  "can_sympt_armpit_pain" = "Pain in the armpit/under arm",

  # Knowledge scores
  "section3_score" = "Risk factor knowledge score (out of 13 evidence-based risk factors)",
  "section4_score" = "Symptom knowledge score (out of 15 symptoms)",

  # Help seeking behavior
  "can_help_ignore" = "If you noticed a change in your breast or breasts, would you ignore it?",
  "can_help_self_med" = "If you noticed a change in your breast or breasts, would you try self-medication?",
  "can_help_tell_close" = "If you noticed a change in your breast or breasts, would you tell someone close to you?",
  "can_help_trad_healer" = "If you noticed a change in your breast or breasts, would you visit a traditional healer?",
  "can_help_seek_time" = "If you noticed a change in your breast or breasts, how soon would you visit the pharmacy or clinic or health centre or hospital?",
  "can_check_self" = "Do you ever check your breasts?",
  "can_check_notice" = "Are you confident that you would notice a change in your breasts?",
  "can_check_doctor" = "Have you ever been to see a nurse or clinical officer or doctor about a change you have noticed in your breasts?",
  "can_check_trad_healer" = "Have you ever been to see a traditional healer about a change you have noticed in your breasts?",

  # Screening practices
  "screening_mammo_heard" = "Have you ever heard of mammography?",
  "screening_mammo_what___3" = "What is mammography? (choice=It is a form of X-ray of breast)",
  "screening_mammo_who___4" = "Who should have mammography? (choice=Women forty years and above)",
  "screening_mammo_freq" = "How frequently should mammography be done?",
  "screening_mammo_where" = "Do you know where mammography can be done around you?",
  "screening_mammo_cost" = "How much does mammography cost?",
  "screening_mammo_recommended" = "Has anyone ever recommended mammography to you?",
  "screening_mammo_when" = "When did you last have mammography done?",
  "screening_mammo_why_most" = "Most important reason why you have not had a mammography done before",
  "screening_prac_examine" = "Have you ever had your breast examined by a health practitioner?",
  "screening_prac_examine_when" = "When was the last time you had such examination by a health practitioner?",
  "screening_prac_willing" = "If recommended as a means of early detection and prevention of unnecessary death from breast cancer, will you be willing to have a health practitioner examine your breast once in 6 months?",
  "screening_prac_examine_who" = "Who will you prefer to examine you?",

  # Stigma
  "stigma_ease" = "I would feel at ease around someone with cancer",
  "stigma_comfortable" = "I would feel comfortable around someone with breast cancer",
  "stigma_difficult" = "I would find it difficult being around someone with breast cancer",
  "stigma_talk" = "I would find it hard to talk to someone with breast cancer",
  "stigma_embarassed" = "I would feel embarrassed discussing breast cancer with someone who had it",
  "stigma_normal" = "Once youve had breast cancer youre never normal again",
  "stigma_career" = "Having breast cancer usually ruins a persons career",
  "stigma_death" = "Getting breast cancer means having to mentally prepare oneself for death",
  "stigma_relationship" = "Breast cancer usually ruins close personal relationships",
  "stigma_devastate" = "Breast cancer devastates the lives of those it touches",
  "stigma_colleague" = "If a colleague had breast cancer I would try to avoid them",
  "stigma_physdistance" = "I would distance myself physically from someone with breast cancer",
  "stigma_irritate" = "I would feel irritated by someone with breast cancer",
  "stigma_anger" = "I would feel angered by someone with breast cancer",
  "stigma_avoid" = "I would try to avoid a person with breast cancer",
  "stigma_funding" = "More government funding should be spent on the care and treatment of those with cancer",
  "stigma_waste" = "Increased spending on breast cancer services is a waste of money",
  "stigma_priority" = "The needs of people with breast cancer should be given top priority",
  "stigma_care" = "We have a responsibility to provide the best possible care for people with breast cancer",
  "stigma_liable" = "A person with breast cancer is liable for their condition",
  "stigma_accountable" = "A person with breast cancer is accountable for their condition",
  "stigma_fault" = "If a person has breast cancer its probably their fault",
  "stigma_blame" = "A person with breast cancer is to blame for their condition",
  "stigma_loans" = "It is acceptable for banks to refuse to make loans to people with breast cancer",
  "stigma_mortgage" = "Banks should be allowed to refuse mortgage applications for breast cancer-related reasons",
  "stigma_insurance" = "It is acceptable for insurance companies to reconsider a policy if someone has breast cancer",
  "stigma_marriage" = "Breast cancer can destroy marriages and the prospects of marriage",
  "stigma_femininity" = "Breast cancer can impact ones feeling of femininity",

  # Family history
  "hx_none" = "No family history of cancer",
  "hx_breast___1" = "Breast cancer family history (choice=Mother)",
  "hx_breast___2" = "Breast cancer family history (choice=Father)",
  "hx_breast___3" = "Breast cancer family history (choice=Brother)",
  "hx_breast___4" = "Breast cancer family history (choice=Sister)",
  "hx_breast___5" = "Breast cancer family history (choice=Other (specify))",

  # Information sources
  "info_source___1" = "Main source of information regarding breast cancer (choice=Have never heard of breast cancer)",
  "info_source___2" = "Main source of information regarding breast cancer (choice=Friend/Relative)",
  "info_source___3" = "Main source of information regarding breast cancer (choice=Another family member with breast cancer)",
  "info_source___4" = "Main source of information regarding breast cancer (choice=Radio/TV/Magazine)",
  "info_source___5" = "Main source of information regarding breast cancer (choice=Breast cancer awareness campaigns/NGOs)",
  "info_source___6" = "Main source of information regarding breast cancer (choice=Church/Religious organization)",
  "info_source___7" = "Main source of information regarding breast cancer (choice=Nurse/doctor)",
  "info_source___8" = "Main source of information regarding breast cancer (choice=Traditional healer)",
  "info_source___9" = "Main source of information regarding breast cancer (choice=Others (specify))"
)

################################################################################
# 5. UTILITY FUNCTIONS
################################################################################

# Function to convert factor variables to integers for statistical testing
convert_factor_to_integer <- function(x) {
  if (is.factor(x)) {
    lvls <- levels(x)

    # Handle ordinal time-to-seek-help variable
    if (any(c("Never", "< 1 week", "1 week < 1 month", "1 month < 3 months", "3 months and above") %in% lvls)) {
      return(dplyr::case_when(
        x == "Never" ~ 1L,
        x == "< 1 week" ~ 2L,
        x == "1 week < 1 month" ~ 3L,
        x == "1 month < 3 months" ~ 4L,
        x == "3 months and above" ~ 5L,
        TRUE ~ NA_integer_
      ))
    }
    # Handle Yes/No variables
    else if (all(c("Yes", "No") %in% lvls)) {
      return(dplyr::case_when(
        x == "Yes" ~ 1L,
        x == "No" ~ 0L,
        x == "Did not know" ~ 0L,
        x == "Did not answer" ~ NA_integer_,
        TRUE ~ NA_integer_
      ))
    }
    # Handle Unchecked/Checked variables
    else if (all(c("Unchecked", "Checked") %in% lvls)) {
      return(dplyr::case_when(
        x == "Unchecked" ~ 0L,
        x == "Checked" ~ 1L,
        TRUE ~ NA_integer_
      ))
    }
    # Default: convert to integer directly
    else {
      return(as.integer(x))
    }
  } else if (is.numeric(x)) {
    return(as.integer(x))
  } else {
    return(NA_integer_)
  }
}

# Function to generate summary tables and perform statistical tests
generate_and_save_tables <- function(data, variables, group_var, test_var, output_file, perform_tests = TRUE) {
  wb <- createWorkbook()

  for (var in variables) {
    # Get variable label from dictionary
    var_label <- label_dict[[var]] %||% var

    # Generate summary table
    if (is.factor(data[[var]]) || is.character(data[[var]])) {
      summary_table <- data %>%
        group_by(!!sym(var), !!sym(group_var)) %>%
        summarise(count = n(), .groups = 'drop') %>%
        pivot_wider(names_from = !!sym(group_var), values_from = count, values_fill = 0) %>%
        rename(Category = !!sym(var))

      # Handle missing values
      summary_table <- summary_table %>%
        mutate(Category = as.character(Category)) %>%
        mutate(Category = case_when(
          is.na(Category) ~ "Missing categorical answer",
          Category == "" ~ "Missing open ended answer",
          TRUE ~ Category
        ))

      # Perform statistical tests if requested
      if (perform_tests) {
        # Check if variable is ordinal
        is_ordinal <- any(levels(data[[var]]) %in% c("Never", "< 1 week", "1 week < 1 month",
                                                     "1 month < 3 months", "3 months and above"))

        if (is_ordinal) {
          # Mann-Whitney U test for ordinal data
          test_result <- wilcox.test(as.numeric(data[[var]]) ~ data[[test_var]])
          test_result <- data.frame(
            Coefficient = var,
            Estimate = test_result$statistic,
            P_value = test_result$p.value
          )
          test_name <- "Mann-Whitney U test"
        } else {
          # Test binary variables with logistic regression
          data[[var]] <- convert_factor_to_integer(data[[var]])
          unique_values <- unique(data[[var]])
          is_binary <- all(unique_values %in% c(0, 1, NA))

          if (is_binary) {
            formula <- as.formula(paste(var, "~", test_var))
            model <- glm(formula, data = data, family = binomial)
            coef_summary <- summary(model)$coefficients

            test_result <- data.frame(
              Coefficient = rownames(coef_summary)[2],
              Estimate = coef_summary[2, "Estimate"],
              P_value = coef_summary[2, "Pr(>|z|)"]
            )
            test_name <- "Logistic Regression"
          } else {
            # Chi-square test for categorical variables
            contingency_table <- table(data[[var]], data[[test_var]])
            test_result <- chisq.test(contingency_table)

            test_result <- data.frame(
              Coefficient = var,
              Estimate = test_result$statistic,
              P_value = test_result$p.value
            )
            test_name <- "Chi-square test"
          }
        }
      }
    } else if (is.numeric(data[[var]])) {
      # For numeric variables, calculate descriptive statistics
      summary_table <- data %>%
        group_by(!!sym(group_var)) %>%
        summarise(
          mean = mean(!!sym(var), na.rm = TRUE),
          sd = sd(!!sym(var), na.rm = TRUE),
          median = median(!!sym(var), na.rm = TRUE),
          IQR = IQR(!!sym(var), na.rm = TRUE)
        ) %>%
        pivot_longer(cols = -!!sym(group_var), names_to = "Statistic", values_to = "Value") %>%
        pivot_wider(names_from = !!sym(group_var), values_from = Value)

      if (perform_tests) {
        # Wilcoxon rank-sum test for numeric variables
        test_result <- wilcox.test(as.formula(paste(var, "~", test_var)), data = data)

        test_result <- data.frame(
          Coefficient = test_var,
          Estimate = test_result$statistic,
          P_value = test_result$p.value
        )
        test_name <- "Wilcoxon rank-sum test"
      }
    } else {
      next
    }

    # Write results to Excel worksheet
    addWorksheet(wb, var)
    writeData(wb, var, var_label, startRow = 1, startCol = 1)
    writeData(wb, var, summary_table, startRow = 2, startCol = 1)

    if (perform_tests) {
      writeData(wb, var, test_name, startRow = nrow(summary_table) + 4, startCol = 1)
      writeData(wb, var, test_result, startRow = nrow(summary_table) + 5, startCol = 1)
    }
  }

  # Save workbook
  saveWorkbook(wb, output_file, overwrite = TRUE)
  cat("Saved:", output_file, "\n")
}

################################################################################
# 6. DATA CLEANING AND COHORT SETUP
################################################################################

# Relevel cohort to make Community the reference group for statistical comparisons
data$cohort <- relevel(data$cohort, ref = "Community")

# Generate tables for collected cohort (before exclusions)
cohort_vars <- c("sex", "hx_none", "know_breast_cancer")
generate_and_save_tables(data, cohort_vars, "cohort", "cohort",
                        "cohort_tables_collected.xlsx", perform_tests = FALSE)

# Apply exclusion criteria:
# 1. Remove males (study focused on women)
# 2. Remove community women who knew someone with breast cancer or had family history
#    (to ensure Community cohort represents general population without BC exposure)
data <- data %>%
  dplyr::filter(
    !(sex == "Male"),
    !(cohort == "Community" & (hx_none == "No" | know_breast_cancer == "Yes"))
  )

# Generate tables for analyzed cohort (after exclusions)
generate_and_save_tables(data, cohort_vars, "cohort", "cohort",
                        "cohort_tables_analyzed.xlsx", perform_tests = FALSE)

################################################################################
# 7. WEALTH INDEX CALCULATION USING PRINCIPAL COMPONENT ANALYSIS
################################################################################

# Create wealth index from asset ownership variables using PCA
# This approach is commonly used in health equity research

PCA.data <- data %>%
  select(record_id, cohort, can_socio_elec, can_socio_tapwater, can_socio_toilet,
         can_socio_radio, can_socio_tv, can_socio_internet) %>%
  mutate(across(c(can_socio_elec, can_socio_tapwater, can_socio_toilet,
                 can_socio_radio, can_socio_tv, can_socio_internet),
                convert_factor_to_integer))

# Run PCA analysis (first principal component captures most variation)
prn <- psych::principal(PCA.data[, 3:ncol(PCA.data)])
index <- prn$scores[, 1]

# Split into quintiles (5 equal groups from poorest to wealthiest)
nlab <- c(1, 2, 3, 4, 5)
PCA.data_new <- mutate(PCA.data, quintile = as.factor(cut(index, breaks = 5, labels = nlab)))

# Create wealth distribution plot
wealth_plot <- ggplot(PCA.data_new, aes(cohort)) +
  geom_bar(aes(fill = quintile), position = "fill", width = 0.4) +
  xlab("Cohort") +
  ylab("Percentage") +
  ggtitle("Wealth Breakdown by Cohort")

# Save wealth plot
ggsave("wealth_breakdown_plot.pdf", wealth_plot)
cat("Saved: wealth_breakdown_plot.pdf\n")

# Add quintile back to main dataset
data <- data %>%
  left_join(PCA.data_new %>% select(record_id, quintile), by = "record_id")

################################################################################
# 8. KNOWLEDGE SCORES CALCULATION
################################################################################

# Calculate risk factor knowledge score (13 evidence-based risk factors)
# Correct answers (Yes = 1) are summed
data <- data %>%
  mutate(
    section3_score = rowSums(
      sapply(select(., can_chance_prev_cancer, can_chance_alcohol,
                    can_chance_not_breastfeed, can_chance_hormone,
                    can_chance_family_plan, can_chance_overweight,
                    can_chance_fam_member, can_chance_late_child,
                    can_chance_early_period, can_chance_noact,
                    can_chance_old, can_chance_nochild,
                    can_chance_exposed),
             convert_factor_to_integer),
      na.rm = TRUE
    ),
    # Calculate symptom knowledge score (15 recognized symptoms)
    section4_score = rowSums(
      sapply(select(., can_sympt_nipple_position, can_sympt_nipple_pulling,
                    can_sympt_nipple_size, can_sympt_nipple_shape,
                    can_sympt_rash, can_sympt_discharge,
                    can_sympt_bleeding, can_sympt_pain,
                    can_sympt_lump, can_sympt_color,
                    can_sympt_puckering_dimpling, can_sympt_size,
                    can_sympt_shape, can_sympt_armpit_lump,
                    can_sympt_armpit_pain),
             convert_factor_to_integer),
      na.rm = TRUE
    )
  )

################################################################################
# 9. DESCRIPTIVE TABLES BY SECTION
################################################################################

# Section 1: Sociodemographic Characteristics
section1_vars <- c("ethnicity", "sex", "can_socio_age", "can_socio_education",
                  "can_socio_language", "can_socio_housing", "quintile")
generate_and_save_tables(data, section1_vars, "cohort", "cohort",
                        "section1_tables.xlsx", perform_tests = FALSE)

# Section 2: Breast Cancer Awareness
section2_vars <- c("heard_breast_cancer", "know_breast_cancer")
generate_and_save_tables(data, section2_vars, "cohort", "cohort",
                        "section2_tables.xlsx", perform_tests = TRUE)

# Section 3: Risk Factor Knowledge
section3_vars <- c("can_chance_prev_cancer", "can_chance_alcohol", "can_chance_not_breastfeed",
                  "can_chance_hormone", "can_chance_tightbra", "can_chance_family_plan",
                  "can_chance_overweight", "can_chance_nightbra", "can_chance_fam_member",
                  "can_chance_moneybra", "can_chance_late_child", "can_chance_bewitch",
                  "can_chance_early_period", "can_chance_noact", "can_chance_old",
                  "can_chance_mobilebra", "can_chance_nochild", "can_chance_menopause",
                  "can_chance_exposed", "section3_score")
generate_and_save_tables(data, section3_vars, "cohort", "cohort",
                        "section3_tables.xlsx", perform_tests = TRUE)

# Section 4: Symptom Knowledge
section4_vars <- c("can_sympt_nipple_position", "can_sympt_nipple_pulling", "can_sympt_nipple_size",
                  "can_sympt_nipple_shape", "can_sympt_rash", "can_sympt_discharge",
                  "can_sympt_bleeding", "can_sympt_fever", "can_sympt_pain", "can_sympt_lump",
                  "can_sympt_color", "can_sympt_puckering_dimpling", "can_sympt_size",
                  "can_sympt_shape", "can_sympt_armpit_lump", "can_sympt_armpit_pain",
                  "section4_score")
generate_and_save_tables(data, section4_vars, "cohort", "cohort",
                        "section4_tables.xlsx", perform_tests = TRUE)

# Section 5: Help-Seeking Behaviors
section5_vars <- c("can_help_ignore", "can_help_self_med", "can_help_tell_close",
                  "can_help_trad_healer", "can_help_seek_time")
generate_and_save_tables(data, section5_vars, "cohort", "cohort",
                        "section5_tables.xlsx", perform_tests = TRUE)

# Section 6: Breast Self-Examination Practices
section6_vars <- c("can_check_self", "can_check_notice", "can_check_doctor", "can_check_trad_healer")
generate_and_save_tables(data, section6_vars, "cohort", "cohort",
                        "section6_tables.xlsx", perform_tests = TRUE)

# Section 7: Mammography Screening Knowledge and Practices
screening_vars <- c(
  "screening_mammo_heard",
  "screening_mammo_what___3",
  "screening_mammo_who___4",
  "screening_mammo_freq",
  "screening_mammo_where",
  "screening_mammo_cost",
  "screening_mammo_recommended",
  "screening_mammo_when",
  "screening_mammo_why_most",
  "screening_prac_examine",
  "screening_prac_examine_when",
  "screening_prac_willing",
  "screening_prac_examine_who"
)
generate_and_save_tables(data, screening_vars, "cohort", "cohort",
                        "section7_screening_tables.xlsx", perform_tests = TRUE)

# Section 8: Stigma Perceptions
stigma_vars_analysis <- c(
  "stigma_ease", "stigma_comfortable", "stigma_difficult",
  "stigma_talk", "stigma_embarassed", "stigma_normal",
  "stigma_career", "stigma_death", "stigma_relationship",
  "stigma_devastate", "stigma_colleague", "stigma_physdistance",
  "stigma_irritate", "stigma_anger", "stigma_avoid",
  "stigma_funding", "stigma_waste", "stigma_priority",
  "stigma_care", "stigma_liable", "stigma_accountable",
  "stigma_fault", "stigma_blame", "stigma_loans",
  "stigma_mortgage", "stigma_insurance", "stigma_marriage",
  "stigma_femininity"
)
generate_and_save_tables(data, stigma_vars_analysis, "cohort", "cohort",
                        "section8_stigma_tables.xlsx", perform_tests = TRUE)

################################################################################
# 10. FAMILY HISTORY AND INFORMATION SOURCES (RELATIVES ONLY)
################################################################################

# Function to extract choice labels from label dictionary
extract_choice_label <- function(label) {
  matches <- stringr::str_match(label, "\\(choice=([^()]+(?:\\([^()]*\\)[^()]*)?)")

  if (!is.na(matches[1, 2])) {
    cleaned <- matches[1, 2]
    cleaned <- gsub("\\s*\\(.*\\)$", "", cleaned)
    cleaned <- trimws(cleaned)
    return(cleaned)
  }

  return(label)
}

# Function to generate summary table for checkbox variables
generate_summary <- function(data, variables) {
  summary_table <- data %>%
    select(all_of(variables)) %>%
    summarise(across(everything(), ~ sum(. == "Checked", na.rm = TRUE))) %>%
    pivot_longer(cols = everything(), names_to = "Variable", values_to = "Count") %>%
    mutate(
      Category = sapply(Variable, function(x) {
        full_label <- label_dict[[x]] %||% x
        extract_choice_label(full_label)
      }),
      Percentage = round(Count / nrow(data) * 100, 2)
    ) %>%
    arrange(desc(Count)) %>%
    select(Category, Count, Percentage)

  return(summary_table)
}

# Function to save summary table and generate visualization
save_summary_with_bar_chart <- function(summary_table, sheet_name, file_name, bar_chart_name) {
  # Save to Excel
  wb <- createWorkbook()
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, summary_table)
  saveWorkbook(wb, file_name, overwrite = TRUE)
  cat("Saved:", file_name, "\n")

  # Generate bar chart
  bar_chart <- ggplot(summary_table, aes(x = Category, y = Count, fill = Category)) +
    geom_bar(stat = "identity") +
    theme_minimal() +
    labs(
      title = paste("Distribution of", sheet_name),
      x = "Category",
      y = "Count"
    ) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      legend.position = "none"
    ) +
    scale_fill_brewer(palette = "Set3") +
    geom_text(
      aes(label = Count, y = Count),
      vjust = -0.5,
      size = 3
    )

  # Save chart
  ggsave(bar_chart_name, bar_chart, width = 10, height = 7, dpi = 300)
  cat("Saved:", bar_chart_name, "\n")
}

# Filter dataset for relatives only
relatives_data <- dplyr::filter(data, cohort == "Relative")

# Section 9: Breast Cancer Family History (Relatives only)
breast_history_vars <- c(
  "hx_breast___1",
  "hx_breast___2",
  "hx_breast___3",
  "hx_breast___4",
  "hx_breast___5"
)

breast_history_summary <- generate_summary(relatives_data, breast_history_vars)
save_summary_with_bar_chart(
  breast_history_summary,
  "Breast Cancer Family History",
  "section9_breast_history.xlsx",
  "section9_breast_history.pdf"
)

# Section 10: Information Sources (Relatives only)
info_sources_vars <- c(
  "info_source___1",
  "info_source___2",
  "info_source___3",
  "info_source___4",
  "info_source___5",
  "info_source___6",
  "info_source___7",
  "info_source___8",
  "info_source___9"
)

info_sources_summary <- generate_summary(relatives_data, info_sources_vars)
save_summary_with_bar_chart(
  info_sources_summary,
  "Information Sources",
  "section10_info_sources.xlsx",
  "section10_info_sources.pdf"
)

################################################################################
# 11. MANUSCRIPT FIGURES GENERATION
################################################################################

# Set consistent theme for all figures
theme_manuscript <- theme_minimal() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    strip.text = element_text(size = 10, face = "bold")
  )

# Define consistent colors for cohorts
cohort_colors <- c("Community" = "#E31A1C", "Relative" = "#1F78B4")

# Helper function: Calculate percentages for categorical variables
calc_percentage <- function(data, var, response = "Yes") {
  data %>%
    group_by(cohort) %>%
    summarise(
      total = n(),
      positive = sum(!!sym(var) == response, na.rm = TRUE),
      percentage = (positive / total) * 100,
      .groups = 'drop'
    )
}

# Helper function: Calculate mean scores with standard error
calc_mean_score <- function(data, var) {
  data %>%
    group_by(cohort) %>%
    summarise(
      mean_score = mean(!!sym(var), na.rm = TRUE),
      se = sd(!!sym(var), na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    )
}

# ============================================================================
# FIGURE 1: RISK FACTOR KNOWLEDGE
# ============================================================================

# Panel A: Overall risk factor score
risk_scores <- calc_mean_score(data, "section3_score")

panel1a <- ggplot(risk_scores, aes(x = cohort, y = mean_score, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean_score - se, ymax = mean_score + se),
                width = 0.2, size = 0.5) +
  geom_hline(yintercept = 13, linetype = "dashed", color = "gray50", size = 0.5) +
  scale_fill_manual(values = cohort_colors) +
  scale_y_continuous(limits = c(0, 14), breaks = seq(0, 13, 2)) +
  labs(title = "A. Overall Risk Factor Knowledge Score",
       y = "Mean Score (out of 13)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  annotate("text", x = 2.2, y = 13.3, label = "Maximum = 13",
           size = 3, color = "gray50", fontface = "italic") +
  annotate("text", x = 1.5, y = 11.5,
           label = "p = 0.003", size = 3.5, fontface = "italic")

# Panel B: Family history recognition
family_data <- calc_percentage(data, "can_chance_fam_member", "Yes")

panel1b <- ggplot(family_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "B. Family History Recognition",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel C: Previous breast cancer recognition
prev_cancer_data <- calc_percentage(data, "can_chance_prev_cancer", "Yes")

panel1c <- ggplot(prev_cancer_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "C. Previous Breast Cancer Recognition",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel D: Being overweight recognition
overweight_data <- calc_percentage(data, "can_chance_overweight", "Yes")

panel1d <- ggplot(overweight_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "D. Being Overweight Recognition",
       y = "Percentage (%)",
       x = "Cohort") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Combine panels into Figure 1
figure1 <- (panel1a + panel1b) / (panel1c + panel1d)
figure1 <- figure1 + plot_annotation(
  title = "Figure 1: Risk Factor Knowledge Comparison",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# ============================================================================
# FIGURE 2: SYMPTOM KNOWLEDGE
# ============================================================================

# Panel A: Overall symptom knowledge score
symptom_scores <- calc_mean_score(data, "section4_score")

panel2a <- ggplot(symptom_scores, aes(x = cohort, y = mean_score, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean_score - se, ymax = mean_score + se),
                width = 0.2, size = 0.5) +
  geom_hline(yintercept = 15, linetype = "dashed", color = "gray50", size = 0.5) +
  scale_fill_manual(values = cohort_colors) +
  scale_y_continuous(limits = c(0, 16), breaks = seq(0, 15, 5)) +
  labs(title = "A. Overall Symptom Knowledge Score",
       y = "Mean Score (out of 15)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  annotate("text", x = 2.2, y = 15.3, label = "Maximum = 15",
           size = 3, color = "gray50", fontface = "italic") +
  annotate("text", x = 1.5, y = 13.5,
           label = "p < 0.001", size = 3.5, fontface = "italic")

# Panel B: Breast lump recognition
lump_data <- calc_percentage(data, "can_sympt_lump", "Yes")

panel2b <- ggplot(lump_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "B. Breast Lump Recognition",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel C: Puckering/dimpling recognition
puckering_data <- calc_percentage(data, "can_sympt_puckering_dimpling", "Yes")

panel2c <- ggplot(puckering_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "C. Puckering/Dimpling Recognition",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel D: Armpit lump recognition
armpit_data <- calc_percentage(data, "can_sympt_armpit_lump", "Yes")

panel2d <- ggplot(armpit_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "D. Armpit Lump Recognition",
       y = "Percentage (%)",
       x = "Cohort") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Combine panels into Figure 2
figure2 <- (panel2a + panel2b) / (panel2c + panel2d)
figure2 <- figure2 + plot_annotation(
  title = "Figure 2: Symptom Knowledge Comparison",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# ============================================================================
# FIGURE 3: SCREENING PRACTICES
# ============================================================================

# Panel A: Perform breast self-exam
self_exam_data <- calc_percentage(data, "can_check_self", "Yes")

panel3a <- ggplot(self_exam_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "A. Perform Breast Self-Examination",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel B: Sought professional help for breast changes
help_data <- calc_percentage(data, "can_check_doctor", "Yes")

panel3b <- ggplot(help_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "B. Sought Professional Help for \nBreast Changes",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel C: Know where to get mammography
mammo_where_data <- calc_percentage(data, "screening_mammo_where", "Yes")

panel3c <- ggplot(mammo_where_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "C. Know Where to Get \nMammography",
       y = "Percentage (%)",
       x = "Cohort") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Combine panels into Figure 3
figure3 <- panel3a + panel3b + panel3c
figure3 <- figure3 + plot_annotation(
  title = "Figure 3: Screening Practices",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# ============================================================================
# FIGURE 4: STIGMA PERCEPTIONS
# ============================================================================

# Panel A: "To blame for condition" - % who disagree
blame_data <- calc_percentage(data, "stigma_blame", "Disagree")

panel4a <- ggplot(blame_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "A. Disagree: 'To Blame for Condition'",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel B: "Provide best possible care" - % who agree
care_data <- calc_percentage(data, "stigma_care", "Agree")

panel4b <- ggplot(care_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "B. Agree: 'Provide Best \nPossible Care'",
       y = "Percentage (%)",
       x = "Cohort") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Panel C: "Feel comfortable around BC patients" - % who agree
comfort_data <- calc_percentage(data, "stigma_comfortable", "Agree")

panel4c <- ggplot(comfort_data, aes(x = cohort, y = percentage, fill = cohort)) +
  geom_bar(stat = "identity", width = 0.6) +
  scale_fill_manual(values = cohort_colors) +
  labs(title = "C. Agree: 'Feel Comfortable Around \nBC Patients'",
       y = "Percentage (%)",
       x = "") +
  theme_manuscript +
  theme(legend.position = "none") +
  ylim(0, 100)

# Combine panels into Figure 4
figure4 <- panel4a + panel4b + panel4c
figure4 <- figure4 + plot_annotation(
  title = "Figure 4: Stigma Perceptions",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

################################################################################
# 12. SAVE ALL FIGURES
################################################################################

# Save figures in both PDF (for publications) and PNG (for presentations) formats
ggsave("Figure1_Risk_Factor_Knowledge.pdf", figure1, width = 10, height = 8, dpi = 300)
ggsave("Figure1_Risk_Factor_Knowledge.png", figure1, width = 10, height = 8, dpi = 300)
cat("Saved: Figure1_Risk_Factor_Knowledge (PDF and PNG)\n")

ggsave("Figure2_Symptom_Knowledge.pdf", figure2, width = 10, height = 8, dpi = 300)
ggsave("Figure2_Symptom_Knowledge.png", figure2, width = 10, height = 8, dpi = 300)
cat("Saved: Figure2_Symptom_Knowledge (PDF and PNG)\n")

ggsave("Figure3_Screening_Practices.pdf", figure3, width = 12, height = 4, dpi = 300)
ggsave("Figure3_Screening_Practices.png", figure3, width = 12, height = 4, dpi = 300)
cat("Saved: Figure3_Screening_Practices (PDF and PNG)\n")

ggsave("Figure4_Stigma_Perceptions.pdf", figure4, width = 12, height = 4, dpi = 300)
ggsave("Figure4_Stigma_Perceptions.png", figure4, width = 12, height = 4, dpi = 300)
cat("Saved: Figure4_Stigma_Perceptions (PDF and PNG)\n")

# Display figures
print(figure1)
print(figure2)
print(figure3)
print(figure4)

################################################################################
# END OF ANALYSIS
################################################################################

cat("\nAnalysis complete!\n")
cat("All tables and figures have been saved to the working directory.\n")
