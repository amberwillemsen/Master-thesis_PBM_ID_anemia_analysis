#############################################
#MASTERTHESIS - IMPACT OF PBM IMPLEMENTATION#
#############################################
#######################################
#COHORT 1 - PRE-AWARENESS-PBM ANALYSIS#
#######################################
#Packages installeren
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(janitor)
library(ggplot2)
library(gtsummary)
library(flextable)
library(officer)

#Set working directory
setwd("/Users/amberwillemsen/Library/CloudStorage/OneDrive-Persoonlijk/School van Amber/Thesis & stage/Master thesis/Data")
getwd()
list.files()

#Make outputmap
output_dir <- "Cohort1_analysis_output"

if (!dir.exists(output_dir)) {
  dir.create(output_dir)}

#Excel file importeren
cohort1_raw <- read_excel("PreVSpost_unique.xlsx",
          sheet = "20261215_patientBMP_preVSpost_u")

#Kolomnamen opschonen
cohort1 <- cohort1_raw %>%
  clean_names()

#Controleren van de dataset
dim(cohort1)
names(cohort1)
glimpse(cohort1)

#Studieperiodes
cohort1 <- cohort1 %>%
  mutate(maand_nummer = match(str_to_lower(maand),
      c("januari", "februari", "maart", "april","mei", "juni", "juli",
        "augustus","september", "oktober", "november", "december")))

#Assign study periods
cohort1 <- cohort1 %>%
  mutate(study_period = case_when(
      jaar >= 2021 & jaar <= 2025 &
        (jaar > 2021 | maand_nummer >= 6) &
        (jaar < 2025 | maand_nummer <= 10) ~ "Baseline",
      (jaar == 2025 & maand_nummer >= 11) |
        (jaar == 2026 & maand_nummer <= 5) ~ "Awareness",
      jaar == 2026 & maand_nummer >= 6 &
        maand_nummer <= 11 ~ "PBM",
      TRUE ~ NA_character_),
    study_period = factor(study_period,
      levels = c("Baseline", "Awareness", "PBM")))

#Studieperiodes checken
cohort1 %>%
  count(study_period, jaar)

#Check missing study periods
sum(is.na(cohort1$study_period))

##########################################
#RQ1 - PROPORTION OF PATIENTS WITH ANEMIA#
#Hb < 11 g/dl#
##########################################
RQ1_results <- cohort1 %>%
  filter(!is.na(study_period), !(jaar == 2026 & maand_nummer == 12)) %>%
  group_by(study_period) %>%
  summarise(months = n_distinct(paste(jaar, maand_nummer)),
    patients_anemia = sum(count_anemia, na.rm = TRUE),
    total_patients = sum(count_hb, na.rm = TRUE),.groups = "drop") %>%
  mutate(
    #Normalize per month
    patients_anemia_monthly = patients_anemia / months,
    #Percentage
    percentage_anemia = patients_anemia / total_patients * 100,
    #Combine monthly average and percentage
    result = sprintf("%.0f (%.1f%%)",patients_anemia_monthly,
      percentage_anemia)) %>%
  select(study_period,result)

print(RQ1_results)

#Column names
RQ1_table <- RQ1_results %>%
  rename(`Study period` = study_period,
         `Patients with anemia, n/month (%)` = result)

#Make flextable
RQ1_flextable <- flextable(RQ1_table) %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "all") %>%
  font(fontname = "Arial", part = "all") %>%
  align(align = "left", part = "all") %>%
  align(j = 2, align = "center", part = "all") %>%
  bold(part = "header") %>%
  autofit()

#Make Word-document
doc <- read_docx() %>%
  body_add_par("Table. Proportion of patients with anaemia per study period",
    style = "Normal") %>%
  body_add_flextable(RQ1_flextable)

#Safe Word-document
print(doc,target = file.path(output_dir, "RQ1_table.docx"))

##################################################
#RQ2 - PROPORTION WITH AVAILABLE TSAT MEASUREMENT#
#Hb < 11 g/dl and TSAT#
##################################################
#Calculations
RQ2_results <- cohort1 %>%
  filter(!is.na(study_period), !(jaar == 2026 & maand_nummer == 12)) %>%
  group_by(study_period) %>%
  summarise(months = n_distinct(paste(jaar, maand_nummer)),
    patients_anemia_tsat = sum(count_anemia_tsat, na.rm = TRUE),
    total_patients_anemia = sum(count_anemia, na.rm = TRUE),.groups = "drop") %>%
  mutate(
    #Normalize per month
    patients_anemia_tsat_monthly = patients_anemia_tsat / months,
    #Percentage
    percentage_tsat = patients_anemia_tsat /
      total_patients_anemia * 100,
    #Combine monthly average and percentage
    result = sprintf("%.0f (%.1f%%)",patients_anemia_tsat_monthly,
      percentage_tsat)) %>%
  select(study_period, result)

print(RQ2_results)

#Column names
RQ2_table <- RQ2_results %>%
  rename(`Study period` = study_period,
    `Patients with anemia and available TSAT, n/month (%)` = result)

#Make flextable
RQ2_flextable <- flextable(RQ2_table) %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "all") %>%
  font(fontname = "Arial", part = "all") %>%
  align(align = "left", part = "all") %>%
  align(j = 2, align = "center", part = "all") %>%
  bold(part = "header") %>%
  autofit()

#Make Word document
doc <- read_docx() %>%
  body_add_par(
    "Table. Proportion of patients with anaemia and an available TSAT measurement per study period",
    style = "Normal") %>%
  body_add_flextable(RQ2_flextable)

#Safe Word
print(doc,target = file.path(output_dir, "RQ2_table.docx"))

#################################################
#RQ3 - PROPORTION DIAGNOSED WITH IRON DEFICIENCY#
#Hb < 11 g/dl and TSAT < 20%#
#################################################
#Calculations
RQ3_results <- cohort1 %>%
  filter(!is.na(study_period), !(jaar == 2026 & maand_nummer == 12)) %>%
  group_by(study_period) %>%
  summarise(months = n_distinct(paste(jaar, maand_nummer)),
    patients_anemia_id = sum(count_anemia_id, na.rm = TRUE),
    total_patients_anemia_tsat = sum(count_anemia_tsat, na.rm = TRUE),
    .groups = "drop") %>%
  mutate(
    #Normalize per month
    patients_anemia_id_monthly = patients_anemia_id / months,
    #Percentage
    percentage_id = patients_anemia_id /
      total_patients_anemia_tsat * 100,
    #Combine monthly average and percentage
    result = sprintf("%.0f (%.1f%%)",patients_anemia_id_monthly,
      percentage_id)) %>%
  select(study_period, result)

print(RQ3_results)

#Column names
RQ3_table <- RQ3_results %>%
  rename(`Study period` = study_period,
    `Patients with anemia and ID (TSAT <20%), n/month (%)` = result)

#Make Flextable
RQ3_flextable <- flextable(RQ3_table) %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "all") %>%
  font(fontname = "Arial", part = "all") %>%
  align(align = "left", part = "all") %>%
  align(j = 2, align = "center", part = "all") %>%
  bold(part = "header") %>%
  autofit()

#Make Word-document
doc <- read_docx() %>%
  body_add_par(
    "Table. Proportion of patients with anemia and iron deficiency per study period",
    style = "Normal") %>%
  body_add_flextable(RQ3_flextable)

#Safe Word-document
print(doc,target = file.path(output_dir, "RQ3_table.docx"))

#############################################
# RQ4 - PROPORTION RECEIVING IV IRON THERAPY#
#############################################
#Calculations
RQ4_results <- cohort1 %>%
  filter(!is.na(study_period), !(jaar == 2026 & maand_nummer == 12)) %>%
  group_by(study_period) %>%
  summarise(months = n_distinct(paste(jaar, maand_nummer)),
    patients_iv_iron = sum(count_fe, na.rm = TRUE),
    total_patients_anemia_id = sum(count_anemia_id, na.rm = TRUE),
    .groups = "drop") %>%
  mutate(
    #Normalize per month
    patients_iv_iron_monthly = patients_iv_iron / months,
    #Percentage
    percentage_iv_iron = patients_iv_iron /
      total_patients_anemia_id * 100,
    #Combine monthly average and percentage
    result = sprintf("%.0f (%.1f%%)",patients_iv_iron_monthly,
      percentage_iv_iron)) %>%
  select(study_period, result)

print(RQ4_results)

#Column names
RQ4_table <- RQ4_results %>%
  rename(`Study period` = study_period,
    `Patients receiving IV iron, n/month (%)` = result)

#Make Flextable
RQ4_flextable <- flextable(RQ4_table) %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "all") %>%
  font(fontname = "Arial", part = "all") %>%
  align(align = "left", part = "all") %>%
  align(j = 2, align = "center", part = "all") %>%
  bold(part = "header") %>%
  autofit()

#Make Word-document
doc <- read_docx() %>%
  body_add_par(
    "Table. Proportion of patients with anemia and iron deficiency receiving IV iron per study period",
    style = "Normal") %>%
  body_add_flextable(RQ4_flextable)

#Safe Word-document
print(doc,target = file.path(output_dir, "RQ4_table.docx"))

#############################
#OVERVIEW TABLE - RQ1 to RQ4#
#############################
#Results of the 4 RQ
overview_results <- bind_rows(
  RQ1_results %>%
    mutate(RQ = "Hb < 11 g/dl"),
  RQ2_results %>%
    mutate(RQ = "Hb < 11 g/dl and available TSAT"),
  RQ3_results %>%
    mutate(RQ = "Hb < 11 g/dl and TSAT < 20%"),
  RQ4_results %>%
    mutate(RQ = "IV-iron administration")) %>%
  select(RQ, study_period, result) %>%
  #RQ in the right order
  mutate(RQ = factor(RQ,
      levels = c(
        "Hb < 11 g/dl",
        "Hb < 11 g/dl and available TSAT",
        "Hb < 11 g/dl and TSAT < 20%",
        "IV-iron administration"))) %>%
  #Studieperiods in columns
  pivot_wider(names_from = study_period,values_from = result) %>%
  #Column order
  select(RQ, Baseline, Awareness, PBM) %>%
  mutate(RQ = as.character(RQ))

print(overview_results)

#Overview table
#Column names
overview_table <- overview_results %>%
  rename(`Outcome` = RQ)

#Make Flextable
overview_flextable <- flextable(overview_table) %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "all") %>%
  font(fontname = "Arial", part = "all") %>%
  align(align = "left", part = "all") %>%
  align(j = 2:4, align = "center", part = "all") %>%
  bold(part = "header") %>%
  autofit()

#Make Word-document
doc <- read_docx() %>%
  body_add_par(
    "Table. Overview of anemia, iron deficiency and IV-iron administration across study periods",
    style = "Normal") %>%
  body_add_flextable(overview_flextable)

#Safe Word-document
print(doc,target = file.path(output_dir, "Overview_RQ1-RQ4.docx"))
