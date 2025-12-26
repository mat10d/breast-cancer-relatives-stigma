# =============================================================================
# Breast Cancer Relatives Study Analysis
# Understanding Breast Cancer through the eyes of kin: Knowledge, attitudes,
# and stigma among patient relatives in Nigeria
# =============================================================================

# Load libraries
library(Hmisc)
library(dplyr)
library(tidyr)
library(data.table)
library(psych)
library(ggplot2)
library(tidyverse)
library(knitr)
library(kableExtra)
library(openxlsx)
library(sjlabelled)
library(patchwork)
library(scales)

# =============================================================================
# DATA LOADING AND PREPROCESSING
# =============================================================================

data <- read.csv('data/Relatives_22_02_2025.csv')

# Function to replace REDCap missing value codes with NA
replace_with_na <- function(x) {
  if(is.numeric(x)) {
    x[x %in% c(-666, -777, -888, -999)] <- NA
  }
  return(x)
}

data <- as.data.frame(lapply(data, replace_with_na))

# =============================================================================
# FACTOR DEFINITIONS
# =============================================================================

data$redcap_data_access_group = factor(data$redcap_data_access_group,levels=c("oauth","qualitative"))
data$cohort = factor(data$cohort,levels=c("1","2"))
data$ethnicity = factor(data$ethnicity,levels=c("1","2","3","4"))
data$sex = factor(data$sex,levels=c("1","2"))
data$consent_location = factor(data$consent_location,levels=c("1","2"))
data$eligibility_relative = factor(data$eligibility_relative,levels=c("1","0"))
data$eligibility_age = factor(data$eligibility_age,levels=c("1","0"))
data$eligibility = factor(data$eligibility,levels=c("1","0"))
data$patient_evaluable = factor(data$patient_evaluable,levels=c("1","0"))
data$patient_status = factor(data$patient_status,levels=c("1","0"))
data$eligibility_consent_complete = factor(data$eligibility_consent_complete,levels=c("0","1","2"))
data$can_socio_relationship = factor(data$can_socio_relationship,levels=c("1","2","3","4","5","99"))
data$can_socio_education = factor(data$can_socio_education,levels=c("1","2","3","4","5","6","99"))
data$can_socio_job = factor(data$can_socio_job,levels=c("1","0","99"))
data$can_socio_housing = factor(data$can_socio_housing,levels=c("1","2","3","4","99"))
data$can_socio_elec = factor(data$can_socio_elec,levels=c("1","0","99"))
data$can_socio_tapwater = factor(data$can_socio_tapwater,levels=c("1","0","99"))
data$can_socio_toilet = factor(data$can_socio_toilet,levels=c("1","0","99"))
data$can_socio_radio = factor(data$can_socio_radio,levels=c("1","0","99"))
data$can_socio_tv = factor(data$can_socio_tv,levels=c("1","0","99"))
data$can_socio_internet = factor(data$can_socio_internet,levels=c("1","0","99"))
data$section_1_awacan_complete = factor(data$section_1_awacan_complete,levels=c("0","1","2"))
data$heard_breast_cancer = factor(data$heard_breast_cancer,levels=c("1","0"))
data$know_breast_cancer = factor(data$know_breast_cancer,levels=c("1","0"))
data$can_chance_prev_cancer = factor(data$can_chance_prev_cancer,levels=c("1","0","99","100"))
data$can_chance_alcohol = factor(data$can_chance_alcohol,levels=c("1","0","99","100"))
data$can_chance_not_breastfeed = factor(data$can_chance_not_breastfeed,levels=c("1","0","99","100"))
data$can_chance_hormone = factor(data$can_chance_hormone,levels=c("1","0","99","100"))
data$can_chance_tightbra = factor(data$can_chance_tightbra,levels=c("1","0","99","100"))
data$can_chance_family_plan = factor(data$can_chance_family_plan,levels=c("1","0","99","100"))
data$can_chance_overweight = factor(data$can_chance_overweight,levels=c("1","0","99","100"))
data$can_chance_nightbra = factor(data$can_chance_nightbra,levels=c("1","0","99","100"))
data$can_chance_fam_member = factor(data$can_chance_fam_member,levels=c("1","0","99","100"))
data$can_chance_moneybra = factor(data$can_chance_moneybra,levels=c("1","0","99","100"))
data$can_chance_late_child = factor(data$can_chance_late_child,levels=c("1","0","99","100"))
data$can_chance_bewitch = factor(data$can_chance_bewitch,levels=c("1","0","99","100"))
data$can_chance_early_period = factor(data$can_chance_early_period,levels=c("1","0","99","100"))
data$can_chance_noact = factor(data$can_chance_noact,levels=c("1","0","99","100"))
data$can_chance_old = factor(data$can_chance_old,levels=c("1","0","99","100"))
data$can_chance_mobilebra = factor(data$can_chance_mobilebra,levels=c("1","0","99","100"))
data$can_chance_nochild = factor(data$can_chance_nochild,levels=c("1","0","99","100"))
data$can_chance_menopause = factor(data$can_chance_menopause,levels=c("1","0","99","100"))
data$can_chance_exposed = factor(data$can_chance_exposed,levels=c("1","0","99","100"))
data$can_sympt_nipple_position = factor(data$can_sympt_nipple_position,levels=c("1","0","99","100"))
data$can_sympt_nipple_pulling = factor(data$can_sympt_nipple_pulling,levels=c("1","0","99","100"))
data$can_sympt_nipple_size = factor(data$can_sympt_nipple_size,levels=c("1","0","99","100"))
data$can_sympt_nipple_shape = factor(data$can_sympt_nipple_shape,levels=c("1","0","99","100"))
data$can_sympt_rash = factor(data$can_sympt_rash,levels=c("1","0","99","100"))
data$can_sympt_discharge = factor(data$can_sympt_discharge,levels=c("1","0","99","100"))
data$can_sympt_bleeding = factor(data$can_sympt_bleeding,levels=c("1","0","99","100"))
data$can_sympt_fever = factor(data$can_sympt_fever,levels=c("1","0","99","100"))
data$can_sympt_pain = factor(data$can_sympt_pain,levels=c("1","0","99","100"))
data$can_sympt_lump = factor(data$can_sympt_lump,levels=c("1","0","99","100"))
data$can_sympt_color = factor(data$can_sympt_color,levels=c("1","0","99","100"))
data$can_sympt_puckering_dimpling = factor(data$can_sympt_puckering_dimpling,levels=c("1","0","99","100"))
data$can_sympt_size = factor(data$can_sympt_size,levels=c("1","0","99","100"))
data$can_sympt_shape = factor(data$can_sympt_shape,levels=c("1","0","99","100"))
data$can_sympt_armpit_lump = factor(data$can_sympt_armpit_lump,levels=c("1","0","99","100"))
data$can_sympt_armpit_pain = factor(data$can_sympt_armpit_pain,levels=c("1","0","99","100"))
data$sections_24_awacan_complete = factor(data$sections_24_awacan_complete,levels=c("0","1","2"))
data$can_help_ignore = factor(data$can_help_ignore,levels=c("1","0","99","100"))
data$can_help_self_med = factor(data$can_help_self_med,levels=c("1","0","99","100"))
data$can_help_tell_close = factor(data$can_help_tell_close,levels=c("1","0","99","100"))
data$can_help_trad_healer = factor(data$can_help_trad_healer,levels=c("1","0","99","100"))
data$can_help_trad_healer_time = factor(data$can_help_trad_healer_time,levels=c("1","2","3","4"))
data$can_help_seek_time = factor(data$can_help_seek_time,levels=c("1","2","3","4","5"))
data$can_check_self = factor(data$can_check_self,levels=c("1","0","99","100"))
data$can_check_notice = factor(data$can_check_notice,levels=c("1","0","99","100"))
data$can_check_doctor = factor(data$can_check_doctor,levels=c("1","0","99"))
data$can_check_trad_healer = factor(data$can_check_trad_healer,levels=c("1","0","99"))
data$sections_56_awacan_complete = factor(data$sections_56_awacan_complete,levels=c("0","1","2"))
data$screening_mammo_heard = factor(data$screening_mammo_heard,levels=c("1","0"))
data$screening_mammo_what___1 = factor(data$screening_mammo_what___1,levels=c("0","1"))
data$screening_mammo_what___2 = factor(data$screening_mammo_what___2,levels=c("0","1"))
data$screening_mammo_what___3 = factor(data$screening_mammo_what___3,levels=c("0","1"))
data$screening_mammo_what___4 = factor(data$screening_mammo_what___4,levels=c("0","1"))
data$screening_mammo_what____666 = factor(data$screening_mammo_what____666,levels=c("0","1"))
data$screening_mammo_what____777 = factor(data$screening_mammo_what____777,levels=c("0","1"))
data$screening_mammo_what____888 = factor(data$screening_mammo_what____888,levels=c("0","1"))
data$screening_mammo_what____999 = factor(data$screening_mammo_what____999,levels=c("0","1"))
data$screening_mammo_who___1 = factor(data$screening_mammo_who___1,levels=c("0","1"))
data$screening_mammo_who___2 = factor(data$screening_mammo_who___2,levels=c("0","1"))
data$screening_mammo_who___3 = factor(data$screening_mammo_who___3,levels=c("0","1"))
data$screening_mammo_who___4 = factor(data$screening_mammo_who___4,levels=c("0","1"))
data$screening_mammo_who___5 = factor(data$screening_mammo_who___5,levels=c("0","1"))
data$screening_mammo_who___6 = factor(data$screening_mammo_who___6,levels=c("0","1"))
data$screening_mammo_who____666 = factor(data$screening_mammo_who____666,levels=c("0","1"))
data$screening_mammo_who____777 = factor(data$screening_mammo_who____777,levels=c("0","1"))
data$screening_mammo_who____888 = factor(data$screening_mammo_who____888,levels=c("0","1"))
data$screening_mammo_who____999 = factor(data$screening_mammo_who____999,levels=c("0","1"))
data$screening_mammo_freq = factor(data$screening_mammo_freq,levels=c("1","2","3","4","5"))
data$screening_mammo_where = factor(data$screening_mammo_where,levels=c("1","0","99"))
data$screening_mammo_cost = factor(data$screening_mammo_cost,levels=c("1","2","3","99"))
data$screening_mammo_recommended = factor(data$screening_mammo_recommended,levels=c("1","0","99"))
data$screening_mammo_when = factor(data$screening_mammo_when,levels=c("1","2","3","4"))
data$screening_mammo_why___1 = factor(data$screening_mammo_why___1,levels=c("0","1"))
data$screening_mammo_why___2 = factor(data$screening_mammo_why___2,levels=c("0","1"))
data$screening_mammo_why___3 = factor(data$screening_mammo_why___3,levels=c("0","1"))
data$screening_mammo_why___4 = factor(data$screening_mammo_why___4,levels=c("0","1"))
data$screening_mammo_why___5 = factor(data$screening_mammo_why___5,levels=c("0","1"))
data$screening_mammo_why___6 = factor(data$screening_mammo_why___6,levels=c("0","1"))
data$screening_mammo_why___7 = factor(data$screening_mammo_why___7,levels=c("0","1"))
data$screening_mammo_why___8 = factor(data$screening_mammo_why___8,levels=c("0","1"))
data$screening_mammo_why___9 = factor(data$screening_mammo_why___9,levels=c("0","1"))
data$screening_mammo_why___10 = factor(data$screening_mammo_why___10,levels=c("0","1"))
data$screening_mammo_why____666 = factor(data$screening_mammo_why____666,levels=c("0","1"))
data$screening_mammo_why____777 = factor(data$screening_mammo_why____777,levels=c("0","1"))
data$screening_mammo_why____888 = factor(data$screening_mammo_why____888,levels=c("0","1"))
data$screening_mammo_why____999 = factor(data$screening_mammo_why____999,levels=c("0","1"))
data$screening_mammo_why_most = factor(data$screening_mammo_why_most,levels=c("1","2","3","4","5","6","7","8","9","10"))
data$screening_prac_examine = factor(data$screening_prac_examine,levels=c("1","0","99"))
data$screening_prac_examine_when = factor(data$screening_prac_examine_when,levels=c("1","2","3","4","5"))
data$screening_prac_willing = factor(data$screening_prac_willing,levels=c("1","0"))
data$screening_prac_examine_who = factor(data$screening_prac_examine_who,levels=c("1","2","99"))
data$breast_screening_practices_complete = factor(data$breast_screening_practices_complete,levels=c("0","1","2"))
data$stigma_ease = factor(data$stigma_ease,levels=c("1","2","3","99"))
data$stigma_comfortable = factor(data$stigma_comfortable,levels=c("1","2","3","99"))
data$stigma_difficult = factor(data$stigma_difficult,levels=c("1","2","3","99"))
data$stigma_talk = factor(data$stigma_talk,levels=c("1","2","3","99"))
data$stigma_embarassed = factor(data$stigma_embarassed,levels=c("1","2","3","99"))
data$stigma_normal = factor(data$stigma_normal,levels=c("1","2","3","99"))
data$stigma_career = factor(data$stigma_career,levels=c("1","2","3","99"))
data$stigma_death = factor(data$stigma_death,levels=c("1","2","3","99"))
data$stigma_relationship = factor(data$stigma_relationship,levels=c("1","2","3","99"))
data$stigma_devastate = factor(data$stigma_devastate,levels=c("1","2","3","99"))
data$stigma_colleague = factor(data$stigma_colleague,levels=c("1","2","3","99"))
data$stigma_physdistance = factor(data$stigma_physdistance,levels=c("1","2","3","99"))
data$stigma_irritate = factor(data$stigma_irritate,levels=c("1","2","3","99"))
data$stigma_anger = factor(data$stigma_anger,levels=c("1","2","3","99"))
data$stigma_avoid = factor(data$stigma_avoid,levels=c("1","2","3","99"))
data$stigma_funding = factor(data$stigma_funding,levels=c("1","2","3","99"))
data$stigma_waste = factor(data$stigma_waste,levels=c("1","2","3","99"))
data$stigma_priority = factor(data$stigma_priority,levels=c("1","2","3","99"))
data$stigma_care = factor(data$stigma_care,levels=c("1","2","3","99"))
data$stigma_liable = factor(data$stigma_liable,levels=c("1","2","3","99"))
data$stigma_accountable = factor(data$stigma_accountable,levels=c("1","2","3","99"))
data$stigma_fault = factor(data$stigma_fault,levels=c("1","2","3","99"))
data$stigma_blame = factor(data$stigma_blame,levels=c("1","2","3","99"))
data$stigma_loans = factor(data$stigma_loans,levels=c("1","2","3","99"))
data$stigma_mortgage = factor(data$stigma_mortgage,levels=c("1","2","3","99"))
data$stigma_insurance = factor(data$stigma_insurance,levels=c("1","2","3","99"))
data$stigma_marriage = factor(data$stigma_marriage,levels=c("1","2","3","99"))
data$stigma_femininity = factor(data$stigma_femininity,levels=c("1","2","3","99"))
data$stigma_related_to_breast_cancer_complete = factor(data$stigma_related_to_breast_cancer_complete,levels=c("0","1","2"))
data$hx_none = factor(data$hx_none,levels=c("1","0"))
data$hx_lung___1 = factor(data$hx_lung___1,levels=c("0","1"))
data$hx_lung___2 = factor(data$hx_lung___2,levels=c("0","1"))
data$hx_lung___3 = factor(data$hx_lung___3,levels=c("0","1"))
data$hx_lung___4 = factor(data$hx_lung___4,levels=c("0","1"))
data$hx_lung___5 = factor(data$hx_lung___5,levels=c("0","1"))
data$hx_lung____666 = factor(data$hx_lung____666,levels=c("0","1"))
data$hx_lung____777 = factor(data$hx_lung____777,levels=c("0","1"))
data$hx_lung____888 = factor(data$hx_lung____888,levels=c("0","1"))
data$hx_lung____999 = factor(data$hx_lung____999,levels=c("0","1"))
data$hx_breast___1 = factor(data$hx_breast___1,levels=c("0","1"))
data$hx_breast___2 = factor(data$hx_breast___2,levels=c("0","1"))
data$hx_breast___3 = factor(data$hx_breast___3,levels=c("0","1"))
data$hx_breast___4 = factor(data$hx_breast___4,levels=c("0","1"))
data$hx_breast___5 = factor(data$hx_breast___5,levels=c("0","1"))
data$hx_breast____666 = factor(data$hx_breast____666,levels=c("0","1"))
data$hx_breast____777 = factor(data$hx_breast____777,levels=c("0","1"))
data$hx_breast____888 = factor(data$hx_breast____888,levels=c("0","1"))
data$hx_breast____999 = factor(data$hx_breast____999,levels=c("0","1"))
data$hx_colon___1 = factor(data$hx_colon___1,levels=c("0","1"))
data$hx_colon___2 = factor(data$hx_colon___2,levels=c("0","1"))
data$hx_colon___3 = factor(data$hx_colon___3,levels=c("0","1"))
data$hx_colon___4 = factor(data$hx_colon___4,levels=c("0","1"))
data$hx_colon___5 = factor(data$hx_colon___5,levels=c("0","1"))
data$hx_colon____666 = factor(data$hx_colon____666,levels=c("0","1"))
data$hx_colon____777 = factor(data$hx_colon____777,levels=c("0","1"))
data$hx_colon____888 = factor(data$hx_colon____888,levels=c("0","1"))
data$hx_colon____999 = factor(data$hx_colon____999,levels=c("0","1"))
data$hx_prostate___1 = factor(data$hx_prostate___1,levels=c("0","1"))
data$hx_prostate___2 = factor(data$hx_prostate___2,levels=c("0","1"))
data$hx_prostate___3 = factor(data$hx_prostate___3,levels=c("0","1"))
data$hx_prostate___4 = factor(data$hx_prostate___4,levels=c("0","1"))
data$hx_prostate___5 = factor(data$hx_prostate___5,levels=c("0","1"))
data$hx_prostate____666 = factor(data$hx_prostate____666,levels=c("0","1"))
data$hx_prostate____777 = factor(data$hx_prostate____777,levels=c("0","1"))
data$hx_prostate____888 = factor(data$hx_prostate____888,levels=c("0","1"))
data$hx_prostate____999 = factor(data$hx_prostate____999,levels=c("0","1"))
data$hx_cervical___1 = factor(data$hx_cervical___1,levels=c("0","1"))
data$hx_cervical___2 = factor(data$hx_cervical___2,levels=c("0","1"))
data$hx_cervical___3 = factor(data$hx_cervical___3,levels=c("0","1"))
data$hx_cervical___4 = factor(data$hx_cervical___4,levels=c("0","1"))
data$hx_cervical___5 = factor(data$hx_cervical___5,levels=c("0","1"))
data$hx_cervical____666 = factor(data$hx_cervical____666,levels=c("0","1"))
data$hx_cervical____777 = factor(data$hx_cervical____777,levels=c("0","1"))
data$hx_cervical____888 = factor(data$hx_cervical____888,levels=c("0","1"))
data$hx_cervical____999 = factor(data$hx_cervical____999,levels=c("0","1"))
data$hx_uterine___1 = factor(data$hx_uterine___1,levels=c("0","1"))
data$hx_uterine___2 = factor(data$hx_uterine___2,levels=c("0","1"))
data$hx_uterine___3 = factor(data$hx_uterine___3,levels=c("0","1"))
data$hx_uterine___4 = factor(data$hx_uterine___4,levels=c("0","1"))
data$hx_uterine___5 = factor(data$hx_uterine___5,levels=c("0","1"))
data$hx_uterine____666 = factor(data$hx_uterine____666,levels=c("0","1"))
data$hx_uterine____777 = factor(data$hx_uterine____777,levels=c("0","1"))
data$hx_uterine____888 = factor(data$hx_uterine____888,levels=c("0","1"))
data$hx_uterine____999 = factor(data$hx_uterine____999,levels=c("0","1"))
data$hx_overian___1 = factor(data$hx_overian___1,levels=c("0","1"))
data$hx_overian___2 = factor(data$hx_overian___2,levels=c("0","1"))
data$hx_overian___3 = factor(data$hx_overian___3,levels=c("0","1"))
data$hx_overian___4 = factor(data$hx_overian___4,levels=c("0","1"))
data$hx_overian___5 = factor(data$hx_overian___5,levels=c("0","1"))
data$hx_overian____666 = factor(data$hx_overian____666,levels=c("0","1"))
data$hx_overian____777 = factor(data$hx_overian____777,levels=c("0","1"))
data$hx_overian____888 = factor(data$hx_overian____888,levels=c("0","1"))
data$hx_overian____999 = factor(data$hx_overian____999,levels=c("0","1"))
data$hx_pancreas___1 = factor(data$hx_pancreas___1,levels=c("0","1"))
data$hx_pancreas___2 = factor(data$hx_pancreas___2,levels=c("0","1"))
data$hx_pancreas___3 = factor(data$hx_pancreas___3,levels=c("0","1"))
data$hx_pancreas___4 = factor(data$hx_pancreas___4,levels=c("0","1"))
data$hx_pancreas___5 = factor(data$hx_pancreas___5,levels=c("0","1"))
data$hx_pancreas____666 = factor(data$hx_pancreas____666,levels=c("0","1"))
data$hx_pancreas____777 = factor(data$hx_pancreas____777,levels=c("0","1"))
data$hx_pancreas____888 = factor(data$hx_pancreas____888,levels=c("0","1"))
data$hx_pancreas____999 = factor(data$hx_pancreas____999,levels=c("0","1"))
data$hx_other___1 = factor(data$hx_other___1,levels=c("0","1"))
data$hx_other___2 = factor(data$hx_other___2,levels=c("0","1"))
data$hx_other___3 = factor(data$hx_other___3,levels=c("0","1"))
data$hx_other___4 = factor(data$hx_other___4,levels=c("0","1"))
data$hx_other___5 = factor(data$hx_other___5,levels=c("0","1"))
data$hx_other____666 = factor(data$hx_other____666,levels=c("0","1"))
data$hx_other____777 = factor(data$hx_other____777,levels=c("0","1"))
data$hx_other____888 = factor(data$hx_other____888,levels=c("0","1"))
data$hx_other____999 = factor(data$hx_other____999,levels=c("0","1"))
data$info_source___1 = factor(data$info_source___1,levels=c("0","1"))
data$info_source___2 = factor(data$info_source___2,levels=c("0","1"))
data$info_source___3 = factor(data$info_source___3,levels=c("0","1"))
data$info_source___4 = factor(data$info_source___4,levels=c("0","1"))
data$info_source___5 = factor(data$info_source___5,levels=c("0","1"))
data$info_source___6 = factor(data$info_source___6,levels=c("0","1"))
data$info_source___7 = factor(data$info_source___7,levels=c("0","1"))
data$info_source___8 = factor(data$info_source___8,levels=c("0","1"))
data$info_source___9 = factor(data$info_source___9,levels=c("0","1"))
data$info_source____666 = factor(data$info_source____666,levels=c("0","1"))
data$info_source____777 = factor(data$info_source____777,levels=c("0","1"))
data$info_source____888 = factor(data$info_source____888,levels=c("0","1"))
data$info_source____999 = factor(data$info_source____999,levels=c("0","1"))
data$family_history_of_breast_cancer_complete = factor(data$family_history_of_breast_cancer_complete,levels=c("0","1","2"))
data$qualitative_eligibility_consent_complete = factor(data$qualitative_eligibility_consent_complete,levels=c("0","1","2"))

# =============================================================================
# FACTOR LABELS
# =============================================================================

levels(data$redcap_data_access_group)=c("oauth","qualitative")
levels(data$cohort)=c("Relative","Community")
levels(data$ethnicity)=c("Yoruba","Igbo","Hausa","Other")
levels(data$sex)=c("Male","Female")
levels(data$consent_location)=c("Ile-Ife","Ilesa")
levels(data$eligibility_relative)=c("Yes","No")
levels(data$eligibility_age)=c("Yes","No")
levels(data$eligibility)=c("Yes","No")
levels(data$patient_evaluable)=c("Yes","No")
levels(data$patient_status)=c("On Study","Off Study")
levels(data$eligibility_consent_complete)=c("Incomplete","Unverified","Complete")
levels(data$can_socio_relationship)=c("Married","Living together with a partner","Single","Separated/Divorced","Widowed","Did not answer")
levels(data$can_socio_education)=c("No schooling","Primary incomplete","Primary complete","Secondary incomplete","Secondary complete","More than secondary","Did not answer")
levels(data$can_socio_job)=c("Yes","No","Did not answer")
levels(data$can_socio_housing)=c("Brick house/apartment","Informal dwelling/shack (.eg. in an informal or squatter settlement)","Traditional dwelling/hut/structure made of traditional materials","Other (please specify)","Did not answer")
levels(data$can_socio_elec)=c("Yes","No","Did not answer")
levels(data$can_socio_tapwater)=c("Yes","No","Did not answer")
levels(data$can_socio_toilet)=c("Yes","No","Did not answer")
levels(data$can_socio_radio)=c("Yes","No","Did not answer")
levels(data$can_socio_tv)=c("Yes","No","Did not answer")
levels(data$can_socio_internet)=c("Yes","No","Did not answer")
levels(data$section_1_awacan_complete)=c("Incomplete","Unverified","Complete")
levels(data$heard_breast_cancer)=c("Yes","No")
levels(data$know_breast_cancer)=c("Yes","No")
levels(data$can_chance_prev_cancer)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_alcohol)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_not_breastfeed)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_hormone)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_tightbra)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_family_plan)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_overweight)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_nightbra)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_fam_member)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_moneybra)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_late_child)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_bewitch)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_early_period)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_noact)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_old)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_mobilebra)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_nochild)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_menopause)=c("Yes","No","Did not know","Did not answer")
levels(data$can_chance_exposed)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_nipple_position)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_nipple_pulling)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_nipple_size)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_nipple_shape)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_rash)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_discharge)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_bleeding)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_fever)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_pain)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_lump)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_color)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_puckering_dimpling)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_size)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_shape)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_armpit_lump)=c("Yes","No","Did not know","Did not answer")
levels(data$can_sympt_armpit_pain)=c("Yes","No","Did not know","Did not answer")
levels(data$sections_24_awacan_complete)=c("Incomplete","Unverified","Complete")
levels(data$can_help_ignore)=c("Yes","No","Did not know","Did not answer")
levels(data$can_help_self_med)=c("Yes","No","Did not know","Did not answer")
levels(data$can_help_tell_close)=c("Yes","No","Did not know","Did not answer")
levels(data$can_help_trad_healer)=c("Yes","No","Did not know","Did not answer")
levels(data$can_help_trad_healer_time)=c("< 1 week","1 week < 1 month","1 month < 3 months","3 months and above")
levels(data$can_help_seek_time)=c("Never","< 1 week","1 week < 1 month","1 month < 3 months","3 months and above")
levels(data$can_check_self)=c("Yes","No","Did not know","Did not answer")
levels(data$can_check_notice)=c("Yes","No","Did not know","Did not answer")
levels(data$can_check_doctor)=c("Yes","No","Never noticed a change in my breasts")
levels(data$can_check_trad_healer)=c("Yes","No","Never noticed a change in my breasts")
levels(data$sections_56_awacan_complete)=c("Incomplete","Unverified","Complete")
levels(data$screening_mammo_heard)=c("Yes","No")
levels(data$screening_mammo_what___1)=c("Unchecked","Checked")
levels(data$screening_mammo_what___2)=c("Unchecked","Checked")
levels(data$screening_mammo_what___3)=c("Unchecked","Checked")
levels(data$screening_mammo_what___4)=c("Unchecked","Checked")
levels(data$screening_mammo_what____666)=c("Unchecked","Checked")
levels(data$screening_mammo_what____777)=c("Unchecked","Checked")
levels(data$screening_mammo_what____888)=c("Unchecked","Checked")
levels(data$screening_mammo_what____999)=c("Unchecked","Checked")
levels(data$screening_mammo_who___1)=c("Unchecked","Checked")
levels(data$screening_mammo_who___2)=c("Unchecked","Checked")
levels(data$screening_mammo_who___3)=c("Unchecked","Checked")
levels(data$screening_mammo_who___4)=c("Unchecked","Checked")
levels(data$screening_mammo_who___5)=c("Unchecked","Checked")
levels(data$screening_mammo_who___6)=c("Unchecked","Checked")
levels(data$screening_mammo_who____666)=c("Unchecked","Checked")
levels(data$screening_mammo_who____777)=c("Unchecked","Checked")
levels(data$screening_mammo_who____888)=c("Unchecked","Checked")
levels(data$screening_mammo_who____999)=c("Unchecked","Checked")
levels(data$screening_mammo_freq)=c("Once in a life time","Every 1 to 2 years","Once in 5 years","Every 10 years","Dont know")
levels(data$screening_mammo_where)=c("Yes","No","Dont know")
levels(data$screening_mammo_cost)=c("< 5,000","5000-10,000",">10,000 Naira","Dont know")
levels(data$screening_mammo_recommended)=c("Yes","No","Not applicable")
levels(data$screening_mammo_when)=c("< 1 year","1-2 years",">2 years","Never")
levels(data$screening_mammo_why___1)=c("Unchecked","Checked")
levels(data$screening_mammo_why___2)=c("Unchecked","Checked")
levels(data$screening_mammo_why___3)=c("Unchecked","Checked")
levels(data$screening_mammo_why___4)=c("Unchecked","Checked")
levels(data$screening_mammo_why___5)=c("Unchecked","Checked")
levels(data$screening_mammo_why___6)=c("Unchecked","Checked")
levels(data$screening_mammo_why___7)=c("Unchecked","Checked")
levels(data$screening_mammo_why___8)=c("Unchecked","Checked")
levels(data$screening_mammo_why___9)=c("Unchecked","Checked")
levels(data$screening_mammo_why___10)=c("Unchecked","Checked")
levels(data$screening_mammo_why____666)=c("Unchecked","Checked")
levels(data$screening_mammo_why____777)=c("Unchecked","Checked")
levels(data$screening_mammo_why____888)=c("Unchecked","Checked")
levels(data$screening_mammo_why____999)=c("Unchecked","Checked")
levels(data$screening_mammo_why_most)=c("Dont know about the test","Dont know where to do the test","Nobody has told me the importance of the test","Difficult to get an appointment","I dont have the money to do the test","Too busy to do the test","Feel embarrassed to do the test","Worried about what the test might show","Dont think I need the test","Others (please specify)")
levels(data$screening_prac_examine)=c("Yes","No","Dont know")
levels(data$screening_prac_examine_when)=c("< 6 months","6-12 months","1-2 years",">2 years","Never")
levels(data$screening_prac_willing)=c("Yes","No")
levels(data$screening_prac_examine_who)=c("Male practicioner","Female practicioner","Dont care about the gender")
levels(data$breast_screening_practices_complete)=c("Incomplete","Unverified","Complete")
levels(data$stigma_ease)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_comfortable)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_difficult)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_talk)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_embarassed)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_normal)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_career)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_death)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_relationship)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_devastate)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_colleague)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_physdistance)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_irritate)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_anger)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_avoid)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_funding)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_waste)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_priority)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_care)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_liable)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_accountable)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_fault)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_blame)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_loans)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_mortgage)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_insurance)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_marriage)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_femininity)=c("Agree","Indifferent","Disagree","Declined to indicate")
levels(data$stigma_related_to_breast_cancer_complete)=c("Incomplete","Unverified","Complete")
levels(data$hx_none)=c("Yes","No")
levels(data$hx_lung___1)=c("Unchecked","Checked")
levels(data$hx_lung___2)=c("Unchecked","Checked")
levels(data$hx_lung___3)=c("Unchecked","Checked")
levels(data$hx_lung___4)=c("Unchecked","Checked")
levels(data$hx_lung___5)=c("Unchecked","Checked")
levels(data$hx_lung____666)=c("Unchecked","Checked")
levels(data$hx_lung____777)=c("Unchecked","Checked")
levels(data$hx_lung____888)=c("Unchecked","Checked")
levels(data$hx_lung____999)=c("Unchecked","Checked")
levels(data$hx_breast___1)=c("Unchecked","Checked")
levels(data$hx_breast___2)=c("Unchecked","Checked")
levels(data$hx_breast___3)=c("Unchecked","Checked")
levels(data$hx_breast___4)=c("Unchecked","Checked")
levels(data$hx_breast___5)=c("Unchecked","Checked")
levels(data$hx_breast____666)=c("Unchecked","Checked")
levels(data$hx_breast____777)=c("Unchecked","Checked")
levels(data$hx_breast____888)=c("Unchecked","Checked")
levels(data$hx_breast____999)=c("Unchecked","Checked")
levels(data$hx_colon___1)=c("Unchecked","Checked")
levels(data$hx_colon___2)=c("Unchecked","Checked")
levels(data$hx_colon___3)=c("Unchecked","Checked")
levels(data$hx_colon___4)=c("Unchecked","Checked")
levels(data$hx_colon___5)=c("Unchecked","Checked")
levels(data$hx_colon____666)=c("Unchecked","Checked")
levels(data$hx_colon____777)=c("Unchecked","Checked")
levels(data$hx_colon____888)=c("Unchecked","Checked")
levels(data$hx_colon____999)=c("Unchecked","Checked")
levels(data$hx_prostate___1)=c("Unchecked","Checked")
levels(data$hx_prostate___2)=c("Unchecked","Checked")
levels(data$hx_prostate___3)=c("Unchecked","Checked")
levels(data$hx_prostate___4)=c("Unchecked","Checked")
levels(data$hx_prostate___5)=c("Unchecked","Checked")
levels(data$hx_prostate____666)=c("Unchecked","Checked")
levels(data$hx_prostate____777)=c("Unchecked","Checked")
levels(data$hx_prostate____888)=c("Unchecked","Checked")
levels(data$hx_prostate____999)=c("Unchecked","Checked")
levels(data$hx_cervical___1)=c("Unchecked","Checked")
levels(data$hx_cervical___2)=c("Unchecked","Checked")
levels(data$hx_cervical___3)=c("Unchecked","Checked")
levels(data$hx_cervical___4)=c("Unchecked","Checked")
levels(data$hx_cervical___5)=c("Unchecked","Checked")
levels(data$hx_cervical____666)=c("Unchecked","Checked")
levels(data$hx_cervical____777)=c("Unchecked","Checked")
levels(data$hx_cervical____888)=c("Unchecked","Checked")
levels(data$hx_cervical____999)=c("Unchecked","Checked")
levels(data$hx_uterine___1)=c("Unchecked","Checked")
levels(data$hx_uterine___2)=c("Unchecked","Checked")
levels(data$hx_uterine___3)=c("Unchecked","Checked")
levels(data$hx_uterine___4)=c("Unchecked","Checked")
levels(data$hx_uterine___5)=c("Unchecked","Checked")
levels(data$hx_uterine____666)=c("Unchecked","Checked")
levels(data$hx_uterine____777)=c("Unchecked","Checked")
levels(data$hx_uterine____888)=c("Unchecked","Checked")
levels(data$hx_uterine____999)=c("Unchecked","Checked")
levels(data$hx_overian___1)=c("Unchecked","Checked")
levels(data$hx_overian___2)=c("Unchecked","Checked")
levels(data$hx_overian___3)=c("Unchecked","Checked")
levels(data$hx_overian___4)=c("Unchecked","Checked")
levels(data$hx_overian___5)=c("Unchecked","Checked")
levels(data$hx_overian____666)=c("Unchecked","Checked")
levels(data$hx_overian____777)=c("Unchecked","Checked")
levels(data$hx_overian____888)=c("Unchecked","Checked")
levels(data$hx_overian____999)=c("Unchecked","Checked")
levels(data$hx_pancreas___1)=c("Unchecked","Checked")
levels(data$hx_pancreas___2)=c("Unchecked","Checked")
levels(data$hx_pancreas___3)=c("Unchecked","Checked")
levels(data$hx_pancreas___4)=c("Unchecked","Checked")
levels(data$hx_pancreas___5)=c("Unchecked","Checked")
levels(data$hx_pancreas____666)=c("Unchecked","Checked")
levels(data$hx_pancreas____777)=c("Unchecked","Checked")
levels(data$hx_pancreas____888)=c("Unchecked","Checked")
levels(data$hx_pancreas____999)=c("Unchecked","Checked")
levels(data$hx_other___1)=c("Unchecked","Checked")
levels(data$hx_other___2)=c("Unchecked","Checked")
levels(data$hx_other___3)=c("Unchecked","Checked")
levels(data$hx_other___4)=c("Unchecked","Checked")
levels(data$hx_other___5)=c("Unchecked","Checked")
levels(data$hx_other____666)=c("Unchecked","Checked")
levels(data$hx_other____777)=c("Unchecked","Checked")
levels(data$hx_other____888)=c("Unchecked","Checked")
levels(data$hx_other____999)=c("Unchecked","Checked")
levels(data$info_source___1)=c("Unchecked","Checked")
levels(data$info_source___2)=c("Unchecked","Checked")
levels(data$info_source___3)=c("Unchecked","Checked")
levels(data$info_source___4)=c("Unchecked","Checked")
levels(data$info_source___5)=c("Unchecked","Checked")
levels(data$info_source___6)=c("Unchecked","Checked")
levels(data$info_source___7)=c("Unchecked","Checked")
levels(data$info_source___8)=c("Unchecked","Checked")
levels(data$info_source___9)=c("Unchecked","Checked")
levels(data$info_source____666)=c("Unchecked","Checked")
levels(data$info_source____777)=c("Unchecked","Checked")
levels(data$info_source____888)=c("Unchecked","Checked")
levels(data$info_source____999)=c("Unchecked","Checked")
levels(data$family_history_of_breast_cancer_complete)=c("Incomplete","Unverified","Complete")
levels(data$qualitative_eligibility_consent_complete)=c("Incomplete","Unverified","Complete")

# =============================================================================
# LABEL DICTIONARY
# =============================================================================

label_dict <- list(
  "record_id" = "Participant research number (RedCap number)",
  "redcap_data_access_group" = "Data Access Group",
  "cohort" = "What was the patients cohort?",
  "study_id" = "Study ID (from community study)",
  "name" = "Participant name (initials)",
  "date_of_birth" = "Participants date of birth",
  "date_of_consent" = "Date of consent",
  "ethnicity" = "Participants ethnicity",
  "sex" = "Participants sex",
  "person_obtaining_consent" = "Research assistant name",
  "consent_location" = "Consent location",
  "consent_location_ward" = "Consent ward (Locality)",
  "eligibility_relative" = "Is the subject a relative of a breast cancer patient?",
  "eligibility_age" = "Is the subject above the age of 18?",
  "eligibility" = "Is the participant eligible for the study?",
  "patient_evaluable" = "Is the patient evaluable?",
  "patient_status" = "What is the patients status?",
  "patient_questionnaire" = "Patient consent/questionnaire",
  "eligibility_consent_complete" = "Complete?",
  "can_socio_age" = "How old are you?",
  "can_socio_relationship" = "What is your current relationship status?",
  "can_socio_education" = "What is your highest level of education?",
  "can_socio_language" = "What is the main language spoken at your home?",
  "can_socio_job" = "Do you have a job for which you get paid or from which you earn money?",
  "can_socio_housing" = "In what type of dwelling or housing do you live?",
  "housing_other" = "Other (please specify)",
  "can_socio_elec" = "Do you have electricity or a solar panel?",
  "can_socio_tapwater" = "Do you have tap water in your house, compound, or property?",
  "can_socio_toilet" = "Do you have any type of toilet in your house, compound, or property?",
  "can_socio_radio" = "Do you or does anyone living with you have a radio?",
  "can_socio_tv" = "Do you or does anyone living with you have a television?",
  "can_socio_internet" = "Do you or does anyone living with you have internet access on a computer, a laptop or a mobile phone?",
  "section_1_awacan_complete" = "Complete?",
  "heard_breast_cancer" = "Have you ever heard of breast cancer?",
  "know_breast_cancer" = "Do you know of any family members, friends or neighbours who have/had breast cancer?",
  "can_chances_open" = "Please could you name as many things as you can think of that could increase any womans chances of getting breast cancer?",
  "can_chance_prev_cancer" = "Having had breast cancer previously",
  "can_chance_alcohol" = "Drinking more than I bottle of beer or 1 glass of other types of alcohol per day",
  "can_chance_not_breastfeed" = "Not breastfeeding",
  "can_chance_hormone" = "Using hormone replacement therapy",
  "can_chance_tightbra" = "Wearing a tight bra",
  "can_chance_family_plan" = "Using hormonal family planning methods (e.g. the pill, injectable contraceptives and implants)",
  "can_chance_overweight" = "Being overweight",
  "can_chance_nightbra" = "Wearing a bra all the time, including at night when sleeping",
  "can_chance_fam_member" = "Having a family member with breast cancer",
  "can_chance_moneybra" = "Putting money in ones bra",
  "can_chance_late_child" = "Having the first child after the age of 30 years",
  "can_chance_bewitch" = "Bewitched/witchcraft/evil spirits",
  "can_chance_early_period" = "Starting your periods early, before the age of 11 years",
  "can_chance_noact" = "Doing little physical activity or manual labour",
  "can_chance_old" = "Aging/growing old",
  "can_chance_mobilebra" = "Putting a mobile phone in ones bra",
  "can_chance_nochild" = "Having no children at all",
  "can_chance_menopause" = "Having menopause late, after the age of 55 years",
  "can_chance_exposed" = "Being exposed to dirty air or water",
  "can_sympt_open" = "Please would you name as many symptoms or signs of breast cancer as you can think of?",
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
  "can_sympt_armpit_pain" = "Pain ln the armplt/under arm",
  "sections_24_awacan_complete" = "Complete?",
  "can_help_ignore" = "If you noticed a change in your breast or breasts, would you ignore it?",
  "can_help_self_med" = "If you noticed a change in your breast or breasts, would you try self-medication, for example get some ointment to apply from the local supermarket?",
  "can_help_tell_close" = "If you noticed a change in your breast or breasts, would you tell someone close to you?",
  "can_help_trad_healer" = "If you noticed a change in your breast or breasts, would you visit a traditional healer?",
  "can_help_open" = "If you noticed a change in your breast or breasts, is there anything else you would do? (please specify):",
  "can_help_trad_healer_time" = "If you noticed a change in your breast or breasts, how soon would you visit a traditional healer?",
  "can_help_seek_time" = "If you noticed a change in your breast or breasts, how soon would you visit the pharmacy or clinic or health centre or hospital?",
  "can_check_self" = "Do you ever check your breasts?",
  "can_check_notice" = "Are you confident that you would notice a change in your breasts?",
  "can_check_doctor" = "Have you ever been to see a nurse or clinical officer or doctor about a change you have noticed in your breasts?",
  "can_check_trad_healer" = "Have you ever been to see a traditional healer about a change you have noticed in your breasts?",
  "sections_56_awacan_complete" = "Complete?",
  "screening_mammo_heard" = "Have you ever heard of mammography?",
  "screening_mammo_what___1" = "What is mammography? (choice=It is a blood test)",
  "screening_mammo_what___2" = "What is mammography? (choice=It is a urine test)",
  "screening_mammo_what___3" = "What is mammography? (choice=It is a form of X-ray of breast)",
  "screening_mammo_what___4" = "What is mammography? (choice=Dont know)",
  "screening_mammo_who___1" = "Who should have mammography? (choice=Teenage girls)",
  "screening_mammo_who___2" = "Who should have mammography? (choice=Women in their twenties)",
  "screening_mammo_who___3" = "Who should have mammography? (choice=Women in their thirties)",
  "screening_mammo_who___4" = "Who should have mammography? (choice=Women forty years and above)",
  "screening_mammo_who___5" = "Who should have mammography? (choice=Only elderly women)",
  "screening_mammo_who___6" = "Who should have mammography? (choice=Dont know)",
  "screening_mammo_freq" = "How frequently should mammography be done?",
  "screening_mammo_where" = "Do you know where mammography can be done around you?",
  "screening_mammo_cost" = "How much does mammography cost?",
  "screening_mammo_recommended" = "Has anyone ever recommended mammography to you?",
  "screening_mammo_recommended_who" = "Who?",
  "screening_mammo_pay" = "If the test were recommended for you as a means of preventing death from breast cancer, what is the maximum amount you can afford once a year to do the test?",
  "screening_mammo_when" = "When did you last have mammography done?",
  "screening_mammo_why___1" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Dont know about the test)",
  "screening_mammo_why___2" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Dont know where to do the test)",
  "screening_mammo_why___3" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Nobody has told me the importance of the test)",
  "screening_mammo_why___4" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Difficult to get an appointment)",
  "screening_mammo_why___5" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=I dont have the money to do the test)",
  "screening_mammo_why___6" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Too busy to do the test)",
  "screening_mammo_why___7" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Feel embarrassed to do the test)",
  "screening_mammo_why___8" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Worried about what the test might show)",
  "screening_mammo_why___9" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Dont think I need the test)",
  "screening_mammo_why___10" = "What would you say is/are the reason(s) why you have not had a mammography done before? (choice=Others (please specify))",
  "screening_mammo_why_other" = "Others",
  "screening_prac_examine" = "Have you ever had your breast examined by a health practitioner?",
  "screening_prac_examine_when" = "When was the last time you had such examination by a health practitioner?",
  "screening_prac_willing" = "If recommended as a means of early detection and prevention of unnecessary death from breast cancer, will you be willing to have a health practitioner examine your breast once in 6 months?",
  "screening_prac_willing_why" = "Why?",
  "screening_prac_examine_who" = "Who will you prefer to examine you?",
  "breast_screening_practices_complete" = "Complete?",
  "stigma_ease" = "I would feel at ease around someone with cancer (R)",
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
  "stigma_waste" = "Increased spending on breast cancer services is a waste of money*",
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
  "stigma_related_to_breast_cancer_complete" = "Complete?",
  "hx_none" = "No family history of cancer",
  "hx_lung___1" = "Lung (choice=Mother)",
  "hx_lung___2" = "Lung (choice=Father)",
  "hx_lung___3" = "Lung (choice=Brother)",
  "hx_lung___4" = "Lung (choice=Sister)",
  "hx_lung___5" = "Lung (choice=Other (specify))",
  "hx_breast___1" = "Breast (choice=Mother)",
  "hx_breast___2" = "Breast (choice=Father)",
  "hx_breast___3" = "Breast (choice=Brother)",
  "hx_breast___4" = "Breast (choice=Sister)",
  "hx_breast___5" = "Breast (choice=Other (specify))",
  "hx_colon___1" = "Colon or rectal (choice=Mother)",
  "hx_colon___2" = "Colon or rectal (choice=Father)",
  "hx_colon___3" = "Colon or rectal (choice=Brother)",
  "hx_colon___4" = "Colon or rectal (choice=Sister)",
  "hx_colon___5" = "Colon or rectal (choice=Other (specify))",
  "hx_prostate___1" = "Prostate (choice=Mother)",
  "hx_prostate___2" = "Prostate (choice=Father)",
  "hx_prostate___3" = "Prostate (choice=Brother)",
  "hx_prostate___4" = "Prostate (choice=Sister)",
  "hx_prostate___5" = "Prostate (choice=Other (specify))",
  "hx_cervical___1" = "Cervical (choice=Mother)",
  "hx_cervical___2" = "Cervical (choice=Father)",
  "hx_cervical___3" = "Cervical (choice=Brother)",
  "hx_cervical___4" = "Cervical (choice=Sister)",
  "hx_cervical___5" = "Cervical (choice=Other (specify))",
  "hx_uterine___1" = "Uterine (choice=Mother)",
  "hx_uterine___2" = "Uterine (choice=Father)",
  "hx_uterine___3" = "Uterine (choice=Brother)",
  "hx_uterine___4" = "Uterine (choice=Sister)",
  "hx_uterine___5" = "Uterine (choice=Other (specify))",
  "hx_overian___1" = "Ovarian (choice=Mother)",
  "hx_overian___2" = "Ovarian (choice=Father)",
  "hx_overian___3" = "Ovarian (choice=Brother)",
  "hx_overian___4" = "Ovarian (choice=Sister)",
  "hx_overian___5" = "Ovarian (choice=Other (specify))",
  "hx_pancreas___1" = "Pancreas (choice=Mother)",
  "hx_pancreas___2" = "Pancreas (choice=Father)",
  "hx_pancreas___3" = "Pancreas (choice=Brother)",
  "hx_pancreas___4" = "Pancreas (choice=Sister)",
  "hx_pancreas___5" = "Pancreas (choice=Other (specify))",
  "hx_other___1" = "Other (specify) (choice=Mother)",
  "hx_other___2" = "Other (specify) (choice=Father)",
  "hx_other___3" = "Other (specify) (choice=Brother)",
  "hx_other___4" = "Other (specify) (choice=Sister)",
  "hx_other___5" = "Other (specify) (choice=Other (specify))",
  "hx_relative_other" = "Other family member",
  "hx_cancer_other" = "Other cancer type",
  "name_relative" = "What is the name of the relative you are accompanying for cancer care today?",
  "relative_treatment_stage" = "What is the stage of treatment (note round of chemotherapy if relevant) of the relative you are accompanying for cancer care today? (e.g. initial presentation; diagnosis; neoadjuvant chemo, round 3; check-up following surgery; adjuvant chemo, round 1; etc.)",
  "info_source___1" = "What is your main source of information regarding breast cancer? (choice=Have never heard of breast cancer)",
  "info_source___2" = "What is your main source of information regarding breast cancer? (choice=Friend/Relative)",
  "info_source___3" = "What is your main source of information regarding breast cancer? (choice=Another family member with breast cancer)",
  "info_source___4" = "What is your main source of information regarding breast cancer? (choice=Radio/TV/Magazine)",
  "info_source___5" = "What is your main source of information regarding breast cancer? (choice=Breast cancer awareness campaigns/NGOs)",
  "info_source___6" = "What is your main source of information regarding breast cancer? (choice=Church/Religious organization)",
  "info_source___7" = "What is your main source of information regarding breast cancer? (choice=Nurse/doctor)",
  "info_source___8" = "What is your main source of information regarding breast cancer? (choice=Traditional healer)",
  "info_source___9" = "What is your main source of information regarding breast cancer? (choice=Others (specify))",
  "info_source_other" = "Other",
  "family_history_of_breast_cancer_complete" = "Complete?",
  "patient_qualitative_consent_ecl" = "Qualitative consent forms & eligibility checklist",
  "patient_qualitative_transcript" = "Qualitative transcript",
  "qualitative_eligibility_consent_complete" = "Complete?"
)

# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

convert_factor_to_integer <- function(x) {
  if (is.factor(x)) {
    lvls <- levels(x)

    if (any(c("Never", "< 1 week", "1 week < 1 month", "1 month < 3 months", "3 months and above") %in% lvls)) {
      return(dplyr::case_when(
        x == "Never" ~ 1L,
        x == "< 1 week" ~ 2L,
        x == "1 week < 1 month" ~ 3L,
        x == "1 month < 3 months" ~ 4L,
        x == "3 months and above" ~ 5L,
        TRUE ~ NA_integer_
      ))
    } else if (all(c("Yes", "No") %in% lvls)) {
      return(dplyr::case_when(
        x == "Yes" ~ 1L,
        x == "No" ~ 0L,
        x == "99" ~ 0L,
        x == "100" ~ NA_integer_,
        TRUE ~ NA_integer_
      ))
    } else if (all(c("Yes", "No", "Did not answer") %in% lvls)) {
      return(dplyr::case_when(
        x == "Yes" ~ 1L,
        x == "No" ~ 0L,
        x == "Did not answer" ~ NA_integer_,
        x == "99" ~ 0L,
        x == "100" ~ NA_integer_,
        TRUE ~ NA_integer_
      ))
    } else if (all(c("Yes", "No", "Did not know") %in% lvls)) {
      return(dplyr::case_when(
        x == "Yes" ~ 1L,
        x == "No" ~ 0L,
        x == "Did not know" ~ 0L,
        x == "99" ~ 0L,
        x == "100" ~ NA_integer_,
        TRUE ~ NA_integer_
      ))
    } else if (all(c("Unchecked", "Checked") %in% lvls)) {
      return(dplyr::case_when(
        x == "Unchecked" ~ 0L,
        x == "Checked" ~ 1L,
        x == "99" ~ 0L,
        x == "100" ~ NA_integer_,
        TRUE ~ NA_integer_
      ))
    } else {
      return(as.integer(x))
    }
  } else if (is.numeric(x)) {
    return(as.integer(x))
  } else {
    return(NA_integer_)
  }
}

generate_and_save_tables <- function(data, variables, group_var, test_var, output_file, perform_tests = TRUE) {
  wb <- createWorkbook()

  for (var in variables) {
    var_label <- label_dict[[var]] %||% var

    if (is.factor(data[[var]]) || is.character(data[[var]])) {
      summary_table <- data %>%
        group_by(!!sym(var), !!sym(group_var)) %>%
        summarise(count = n(), .groups = 'drop') %>%
        pivot_wider(names_from = !!sym(group_var), values_from = count, values_fill = 0) %>%
        rename(Category = !!sym(var))

      summary_table <- summary_table %>%
        mutate(Category = as.character(Category)) %>%
        mutate(Category = case_when(
          is.na(Category) ~ "Missing categorical answer",
          Category == "" ~ "Missing open ended answer",
          TRUE ~ Category
        ))

      if (perform_tests) {
        is_ordinal <- any(levels(data[[var]]) %in% c("Never", "< 1 week", "1 week < 1 month",
                                                     "1 month < 3 months", "3 months and above"))

        if (is_ordinal) {
          test_result <- wilcox.test(as.numeric(data[[var]]) ~ data[[test_var]])
          test_result <- data.frame(
            Coefficient = var,
            Estimate = test_result$statistic,
            P_value = test_result$p.value
          )
          test_name <- "Mann-Whitney U test"
        } else {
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

    addWorksheet(wb, var)
    writeData(wb, var, var_label, startRow = 1, startCol = 1)
    writeData(wb, var, summary_table, startRow = 2, startCol = 1)

    if (perform_tests) {
      writeData(wb, var, test_name, startRow = nrow(summary_table) + 4, startCol = 1)
      writeData(wb, var, test_result, startRow = nrow(summary_table) + 5, startCol = 1)
    }
  }

  saveWorkbook(wb, output_file, overwrite = TRUE)
}

extract_choice_label <- function(label) {
  matches <- stringr::str_match(label, "\\(choice=([^()]+(?:\\([^()]*\\)[^()]*)?)")
  if (!is.na(matches[1,2])) {
    cleaned <- matches[1,2]
    cleaned <- gsub("\\s*\\(.*\\)$", "", cleaned)
    cleaned <- trimws(cleaned)
    return(cleaned)
  }
  return(label)
}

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

save_summary_with_bar_chart <- function(summary_table, sheet_name, file_name, bar_chart_name) {
  wb <- createWorkbook()
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, summary_table)
  saveWorkbook(wb, file_name, overwrite = TRUE)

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

  ggsave(bar_chart_name, bar_chart, width = 10, height = 7, dpi = 300)
}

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

calc_mean_score <- function(data, var) {
  data %>%
    group_by(cohort) %>%
    summarise(
      mean_score = mean(!!sym(var), na.rm = TRUE),
      se = sd(!!sym(var), na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    )
}

# =============================================================================
# COHORT TABLES (COLLECTED vs ANALYZED)
# =============================================================================

data$cohort <- relevel(data$cohort, ref = "Community")

cohort_vars <- c("sex", "hx_none", "know_breast_cancer")
generate_and_save_tables(data, cohort_vars, "cohort", "cohort", "results/cohort_tables_collected.xlsx", perform_tests = FALSE)

# Apply exclusion criteria
data <- data %>%
  dplyr::filter(
    !(sex == "Male"),
    !(cohort == "Community" & (hx_none == "No" | know_breast_cancer == "Yes"))
  )

generate_and_save_tables(data, cohort_vars, "cohort", "cohort", "results/cohort_tables_analyzed.xlsx", perform_tests = FALSE)

# =============================================================================
# PCA WEALTH INDEX
# =============================================================================

PCA.data <- data %>%
  select(record_id, cohort, can_socio_elec, can_socio_tapwater, can_socio_toilet, can_socio_radio, can_socio_tv, can_socio_internet) %>%
  mutate(across(c(can_socio_elec, can_socio_tapwater, can_socio_toilet, can_socio_radio, can_socio_tv, can_socio_internet),
                convert_factor_to_integer))

prn <- psych::principal(PCA.data[,3:ncol(PCA.data)])
index <- prn$scores[,1]

nlab <- c(1,2,3,4,5)
PCA.data_new <- mutate(PCA.data, quintile = as.factor(cut(index, breaks = 5, labels = nlab)))

wealth_plot <- ggplot(PCA.data_new, aes(cohort)) +
  geom_bar(aes(fill = quintile), position = "fill", width = 0.4) +
  xlab("Cohort") +
  ylab("Percentage") +
  ggtitle("Wealth Breakdown")

ggsave("results/wealth_breakdown_plot.pdf", wealth_plot)

data <- data %>%
  left_join(PCA.data_new %>% select(record_id, quintile), by = "record_id")

# =============================================================================
# KNOWLEDGE SCORES
# =============================================================================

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

# =============================================================================
# SECTION ANALYSES
# =============================================================================

# Section 1: Demographics
section1_vars <- c("ethnicity", "sex", "can_socio_age", "can_socio_education", "can_socio_language", "can_socio_housing", "quintile")
generate_and_save_tables(data, section1_vars, "cohort", "cohort", "results/section1_tables.xlsx", perform_tests = FALSE)

# Section 2: Awareness
section2_vars <- c("heard_breast_cancer", "know_breast_cancer")
generate_and_save_tables(data, section2_vars, "cohort", "cohort", "results/section2_tables.xlsx", perform_tests = TRUE)

# Section 3: Risk Factors
section3_vars <- c("can_chance_prev_cancer", "can_chance_alcohol", "can_chance_not_breastfeed",
                   "can_chance_hormone", "can_chance_tightbra", "can_chance_family_plan",
                   "can_chance_overweight", "can_chance_nightbra", "can_chance_fam_member",
                   "can_chance_moneybra", "can_chance_late_child", "can_chance_bewitch",
                   "can_chance_early_period", "can_chance_noact", "can_chance_old",
                   "can_chance_mobilebra", "can_chance_nochild", "can_chance_menopause",
                   "can_chance_exposed", "section3_score")
generate_and_save_tables(data, section3_vars, "cohort", "cohort", "results/section3_tables.xlsx", perform_tests = TRUE)

# Section 4: Symptoms
section4_vars <- c("can_sympt_nipple_position", "can_sympt_nipple_pulling", "can_sympt_nipple_size",
                   "can_sympt_nipple_shape", "can_sympt_rash", "can_sympt_discharge",
                   "can_sympt_bleeding", "can_sympt_fever", "can_sympt_pain", "can_sympt_lump",
                   "can_sympt_color", "can_sympt_puckering_dimpling", "can_sympt_size",
                   "can_sympt_shape", "can_sympt_armpit_lump", "can_sympt_armpit_pain",
                   "section4_score")
generate_and_save_tables(data, section4_vars, "cohort", "cohort", "results/section4_tables.xlsx", perform_tests = TRUE)

# Section 5: Help-seeking
section5_vars <- c("can_help_ignore", "can_help_self_med", "can_help_tell_close",
                   "can_help_trad_healer", "can_help_seek_time")
generate_and_save_tables(data, section5_vars, "cohort", "cohort", "results/section5_tables.xlsx", perform_tests = TRUE)

# Section 6: Self-examination
section6_vars <- c("can_check_self", "can_check_notice", "can_check_doctor", "can_check_trad_healer")
generate_and_save_tables(data, section6_vars, "cohort", "cohort", "results/section6_tables.xlsx", perform_tests = TRUE)

# Section 7: Mammography Screening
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
generate_and_save_tables(data, screening_vars, "cohort", "cohort", "results/section7_screening_tables.xlsx", perform_tests = TRUE)

# Section 8: Stigma
stigma_vars <- c(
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
generate_and_save_tables(data, stigma_vars, "cohort", "cohort", "results/section8_stigma_tables.xlsx", perform_tests = TRUE)

# =============================================================================
# FAMILY HISTORY AND INFO SOURCES (RELATIVES ONLY)
# =============================================================================

relatives_data <- dplyr::filter(data, cohort == "Relative")

breast_history_vars <- c(
  "hx_breast___1",
  "hx_breast___2",
  "hx_breast___3",
  "hx_breast___4",
  "hx_breast___5"
)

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

breast_history_summary <- generate_summary(relatives_data, breast_history_vars)
save_summary_with_bar_chart(
  breast_history_summary,
  "Breast Cancer Family History",
  "results/section9_breast_history.xlsx",
  "results/section9_breast_history.pdf"
)

info_sources_summary <- generate_summary(relatives_data, info_sources_vars)
save_summary_with_bar_chart(
  info_sources_summary,
  "Information Sources",
  "results/section10_info_sources.xlsx",
  "results/section10_info_sources.pdf"
)

# =============================================================================
# MANUSCRIPT FIGURES
# =============================================================================

theme_manuscript <- theme_minimal() +
  theme(
    plot.title = element_text(size = 15, face = "bold"),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    strip.text = element_text(size = 10, face = "bold")
  )

cohort_colors <- c("Community" = "#E31A1C", "Relative" = "#1F78B4")

# FIGURE 1: RISK FACTOR KNOWLEDGE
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

figure1 <- (panel1a + panel1b) / (panel1c + panel1d)
figure1 <- figure1 + plot_annotation(
  title = "Figure 1: Risk Factor Knowledge Comparison",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# FIGURE 2: SYMPTOM KNOWLEDGE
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

figure2 <- (panel2a + panel2b) / (panel2c + panel2d)
figure2 <- figure2 + plot_annotation(
  title = "Figure 2: Symptom Knowledge Comparison",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# FIGURE 3: SCREENING PRACTICES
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

figure3 <- panel3a + panel3b + panel3c
figure3 <- figure3 + plot_annotation(
  title = "Figure 3: Screening Practices",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# FIGURE 4: STIGMA PERCEPTIONS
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

figure4 <- panel4a + panel4b + panel4c
figure4 <- figure4 + plot_annotation(
  title = "Figure 4: Stigma Perceptions",
  theme = theme(plot.title = element_text(size = 18, hjust = 0.5))
)

# Save figures
ggsave("results/Figure1_Risk_Factor_Knowledge.pdf", figure1, width = 10, height = 8, dpi = 300)
ggsave("results/Figure1_Risk_Factor_Knowledge.png", figure1, width = 10, height = 8, dpi = 300)
ggsave("results/Figure2_Symptom_Knowledge.pdf", figure2, width = 10, height = 8, dpi = 300)
ggsave("results/Figure2_Symptom_Knowledge.png", figure2, width = 10, height = 8, dpi = 300)
ggsave("results/Figure3_Screening_Practices.pdf", figure3, width = 12, height = 4, dpi = 300)
ggsave("results/Figure3_Screening_Practices.png", figure3, width = 12, height = 4, dpi = 300)
ggsave("results/Figure4_Stigma_Perceptions.pdf", figure4, width = 12, height = 4, dpi = 300)
ggsave("results/Figure4_Stigma_Perceptions.png", figure4, width = 12, height = 4, dpi = 300)

message("Analysis complete. Results saved to results/ folder.")
