# Author: Alonso Quijano Ruiz
# Date: September 2025

library(tidyverse)
library(survey)
library(openxlsx)

#===============================================
# ENDI
#===============================================
ENDI_persons <- readRDS("data/BDD_ENDI_R2_f1_personas.rds")

# Explore variables
ENDI_persons %>% 
  select(id_upm, f1_s1_2, f1_s1_3_1, dcronica_2, dcronica2_5, dcronica) %>% 
  filter(f1_s1_3_1 < 4) %>%
  glimpse()

# Check consistency between dcronica_2, dcronica2_5 and dcronica
ENDI_persons %>% select(dcronica_2, dcronica2_5, dcronica) %>% 
  mutate(dcronica2 = coalesce(dcronica_2, dcronica2_5),
         equal = dcronica2==dcronica) %>% 
  pull(equal) %>% table()

# Variables
ENDI_persons <- ENDI_persons %>%
  mutate(
    psm = id_upm, # Primary sampling unit 
    weight = fexp, # Sample weight
    stratum = estrato, # Stratum
    canton = substr(id_upm, 1, 4), # Canton code
    sex = f1_s1_2, # 1. Male, 2. Female
    age = f1_s1_3_1, # Age in years
    stunted = dcronica, # 1. Yes, 0. No
    wasted = daguda, # 1. Yes, 0. No
    underweight = dglobal # 1. Yes, 0. No
  )

# Population subgroups: children under 5 & children under 2
ENDI_persons <- ENDI_persons %>%
  mutate(
    age_group = case_when(
      age < 2 ~ "under2",
      between(age, 2, 5) ~ "under5",
      TRUE ~ NA_character_
    )
  )

#===============================================
# Education districs
#===============================================
MINEDU_districts <- read_csv("data/MINEDU_Distritos_2024.csv")
MINEDU_districts <- select(MINEDU_districts, -prov)

# Merge with education districts
ENDI_persons <- ENDI_persons %>%
  left_join(MINEDU_districts, by = "canton")

#===============================================
# Survey design
#===============================================
ENDI_svy <- svydesign(
  ids = ~psm,
  weights = ~weight,
  strata = ~stratum,
  data = ENDI_persons,
  nest = TRUE
)
options(survey.lonely.psu = "adjust")

#===============================================
# Undernutrition prevalence
#===============================================

# National
svyby(~stunted, ~age_group, ENDI_svy, svymean, na.rm=TRUE)
svyby(~wasted, ~age_group, ENDI_svy, svymean, na.rm=TRUE)
svyby(~underweight, ~age_group, ENDI_svy, svymean, na.rm=TRUE)

# Province
stunted_province <- svyby(~stunted, ~age_group + prov + prov_name, ENDI_svy, svymean, na.rm=TRUE)
wasted_province <- svyby(~wasted, ~age_group + prov + prov_name, ENDI_svy, svymean, na.rm=TRUE)
underweight_province <- svyby(~underweight, ~age_group + prov + prov_name, ENDI_svy, svymean, na.rm=TRUE)
write.xlsx(list(stunted=stunted_province, wasted=wasted_province, underweight=underweight_province), 
           "outputs/Undernutrition_Prevalence_Province.xlsx")

# Canton
stunted_canton <- svyby(~stunted, ~age_group + canton + canton_name, ENDI_svy, svymean, na.rm=TRUE)
wasted_canton <- svyby(~wasted, ~age_group + canton + canton_name, ENDI_svy, svymean, na.rm=TRUE)
underweight_canton <- svyby(~underweight, ~age_group + canton + canton_name, ENDI_svy, svymean, na.rm=TRUE)
write.xlsx(list(stunted=stunted_canton, wasted=wasted_canton, underweight=underweight_canton), 
           "outputs/Undernutrition_Prevalence_Canton.xlsx")

# District
stunted_district <- svyby(~stunted, ~age_group + distrito, ENDI_svy, svymean, na.rm=TRUE)
wasted_district <- svyby(~wasted, ~age_group + distrito, ENDI_svy, svymean, na.rm=TRUE)
underweight_district <- svyby(~underweight, ~age_group + distrito, ENDI_svy, svymean, na.rm=TRUE)
write.xlsx(list(stunted=stunted_district, wasted=wasted_district, underweight=underweight_district), 
           "outputs/Undernutrition_Prevalence_District.xlsx")

# Coordinacion zonal
stunted_zone <- svyby(~stunted, ~age_group + zona, ENDI_svy, svymean, na.rm=TRUE)
wasted_zone <- svyby(~wasted, ~age_group + zona, ENDI_svy, svymean, na.rm=TRUE)
underweight_zone <- svyby(~underweight, ~age_group + zona, ENDI_svy, svymean, na.rm=TRUE)
write.xlsx(list(stunted=stunted_zone, wasted=wasted_zone, underweight=underweight_zone), 
           "outputs/Undernutrition_Prevalence_Zone.xlsx")
