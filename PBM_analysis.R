##############################################
# MASTERTHESIS - IMPACT OF PBM IMPLEMENTATION#
##############################################
#Install packages
packages <- c(
  "readxl", "dplyr", "tidyr", "stringr", "lubridate", "janitor",
  "gtsummary", "flextable", "officer", "ggplot2", "ggalluvial",
  "binom", "writexl", "purrr", "forcats")

packages_to_install <- setdiff(packages, rownames(installed.packages()))
if (length(packages_to_install) > 0) {
  install.packages(packages_to_install, dependencies = TRUE)}

invisible(lapply(packages, library, character.only = TRUE))

#Set working directory
setwd("/Users/amberwillemsen/Library/CloudStorage/OneDrive-Persoonlijk/School van Amber/Thesis & stage/Master thesis/Data")
getwd()
list.files()

#Bestandpad and outputmap
file_path <- "PBM_data collection.xlsx"

output_dir <- "PBM_analysis_output"
if (!dir.exists(output_dir)) dir.create(output_dir)

#Import Excel file
cohort2_raw <- read_excel(
  file_path, sheet = "Cohort 2", na = c("", "NA", "N/A", "Na", "N A"))

labs_raw <- read_excel(
  file_path, sheet = "Labs", na = c("", "NA", "N/A", "Na", "N A"))

#Column names
cohort2 <- cohort2_raw %>% clean_names()
labs <- labs_raw %>% clean_names()

rename_alias <- function(data, new_name, candidates) {
  existing <- intersect(candidates, names(data))
  if (length(existing) > 0 && !(new_name %in% names(data))) {
    names(data)[names(data) == existing[1]] <- new_name}
  data}

cohort2 <- cohort2 %>%
  { rename_alias(., "hb_start_mailing", c("hb_start_mailing_g_dl", 
                                          "hb_start_mailing")) } %>%
  { rename_alias(., "tsat_start_mailing", c("tsat_start_mailing_percent", 
                                            "tsat_start_mailing")) }

labs <- labs %>%
  { rename_alias(., "hb", c("hb_g_dl", "hb")) } %>%
  { rename_alias(., "tsat", c("tsat_percent", "tsat")) }

#Erase empty columns
cohort2 <- cohort2 %>% select(where(~ !all(is.na(.x))))
labs <- labs %>% select(where(~ !all(is.na(.x))))

#Data cleaning
clean_text <- function(x) {
  x <- as.character(x)
  x <- stringr::str_trim(x)
  x[x %in% c("", "NA", "N/A", "Na", "N a", "N A", "NULL", "null")] <- NA_character_
  x}

clean_character_columns <- function(data) {
  data %>% mutate(across(where(is.character), clean_text))}

cohort2 <- clean_character_columns(cohort2)
labs <- clean_character_columns(labs)

#Numeric values
parse_number_eu <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- clean_text(x)
  x <- stringr::str_replace_all(x, "\\s", "")
  # In de dataset worden komma's als decimaalteken gebruikt.
  x <- stringr::str_replace_all(x, ",", ".")
  suppressWarnings(as.numeric(x))}

numeric_cols_cohort2 <- c(
  "weight_kg", "weight_pickup_kg", "age_diagnosis", "age_pickup_hb",
  "regimen_weeks", "tsat_start_mailing", "hb_start_mailing",
  "dose_first_administration_mg", "dose_second_administration_mg",
  "dose_rbc_after_injectafer", "hb_at_transfusion_after_g_dl",
  "times_rbc_after", "dose_rbc_before_injectafer",
  "hb_at_transfusion_before_g_dl", "times_rbc_before",
  "times_hypophoshatemia", "phosphate_before_injectafer",
  "lowest_phosphate_before_injectafer", "phosphate_after_injectafer",
  "lowest_phosphate_after_injectafer", "hb_after_6w_injectafer_g_dl",
  "times_esa_received", "aantal_dagen_tussen_2_metingen")

numeric_cols_labs <- c(
  "ferritin", "hb", "tsat", "crp", "vit_b12", "serum_folate",
  "leukocyten", "absolute_neutrofielen", "thrombocyten",
  "ferritin_after_injectafer", "hb_after_injectafer_g_dl",
  "tsat_after_injectafer", "crp_after_injectafer",
  "vit_b12_after_injectafer", "serum_folate_after_injectafer",
  "leukocyten_after_injectafer", "neutrofielen_after_injectafer",
  "thrombocyten_after_injectafer")

cohort2 <- cohort2 %>% mutate(across(any_of(numeric_cols_cohort2), 
                                parse_number_eu))
labs <- labs %>% mutate(across(any_of(numeric_cols_labs), parse_number_eu))

#Dates
parse_date_flexible <- function(x) {if (inherits(x, "Date")) return(as.Date(x))
  if (inherits(x, c("POSIXct", "POSIXt")))
    return(as.Date(x))

  #Excel-serienummers omzetten.
  if (is.numeric(x)) {out <- as.Date(x, origin = "1899-12-30")
  return(out)}

  x <- clean_text(x)
  out <- suppressWarnings(lubridate::parse_date_time(
    x,orders = c("dmy", "ymd", "mdy", "dmy HMS", "ymd HMS", "mdy HMS"),
    exact = FALSE,quiet = TRUE))
  as.Date(out)}

date_cols_cohort2 <- c(
  "date_alert", "date_mail", "birth_date", "date_diagnosis", "start_date",
  "stop_date", "date_of_death", "date_first_administration",
  "date_second_administration", "date_of_rbc_after_injectafer",
  "date_rbc_before_injectafer", "date_phosphate_before",
  "date_lowest_phosphate_before", "date_phosphate_after",
  "date_lowest_phosphate_after", "date_hb_increase",
  "date_first_esa_administration", "date_last_esa_administration",
  "date_surgery")

cohort2 <- cohort2 %>% mutate(across(any_of(date_cols_cohort2), parse_date_flexible))
labs <- labs %>% mutate(across(any_of(c("date_mail", "date_no_email", "date",
          "measurement_date")), parse_date_flexible))

#Yes/no-variables
yes_no_cols <- c(
  "injectafer", "esa", "rbc_after_injectafer", "rbc_before_injectafer",
  "hypophosphatemia", "treatmandt_hypophosphatemia", "death", "hb_increase",
  "metastasis", "radiation", "surgery")

standardise_yes_no <- function(x) {x <- str_to_lower(clean_text(x))
  case_when(x %in% c("yes", "ja") ~ "Yes",x %in% c("no", "nee") ~ "No",
            TRUE ~ NA_character_)}

cohort2 <- cohort2 %>% mutate(across(any_of(yes_no_cols), standardise_yes_no))

#Calculate age
calculate_age <- function(birth_date, reference_date) {
  as.integer(floor(time_length(interval(birth_date, reference_date), "years")))}

cohort2 <- cohort2 %>% mutate(
  age_pickup_hb_calculated = calculate_age(birth_date, date_alert),
  age_pickup_hb = coalesce(age_pickup_hb_calculated, age_pickup_hb))

#Study_ID
cohort2 <- cohort2 %>% mutate(study_id = as.character(study_id))
labs <- labs %>% mutate(study_id = as.character(study_id))

#Datacheck: identify alerts and select study period
cohort2 <- cohort2 %>% mutate(alert_id = row_number())

cohort2 <- cohort2 %>% filter(
  !is.na(date_alert),date_alert >= as.Date("2026-06-23"),
  date_alert <= as.Date("2026-11-23"))

#Age categories
cohort2 <- cohort2 %>% mutate(age_group = case_when(
    age_pickup_hb >= 18 & age_pickup_hb < 65 ~ "18–64 years",
    age_pickup_hb >= 65 ~ "≥ 65 years",TRUE ~ NA_character_),
  age_group = factor(age_group, levels = c("18–64 years", "≥ 65 years")))

#Cancer type and clinical setting
cancer_levels <- c("Gastrointestinal", "Lung", "Mammacarcinoma", 
  "Gynecological","Genitourinary", "Sarcoma", "Skin", "Head & neck", "CNS",
  "Other solid tumors")
cohort2 <- cohort2 %>% mutate(cancer_type = str_trim(as.character(cancer_type)),
  cancer_type = factor(cancer_type, levels = cancer_levels),
  setting_at_id_testing = factor(str_to_title(as.character(setting_at_id_testing)),
    levels = c("Inpatient", "Outpatient")))

#Cohort 3: minimal one IV-iron administration after alert
cohort2 <- cohort2 %>% mutate(
  first_iron_after_alert = !is.na(date_first_administration) &
    date_first_administration >= date_alert,
  second_iron_after_alert = !is.na(date_second_administration) &
    date_second_administration >= date_alert)

cohort3 <- cohort2 %>% filter(first_iron_after_alert | second_iron_after_alert)

#Controle-overview cohorts
cohort_counts <- tibble(
  dataset = c("Cohort 2 alert observations", "Cohort 2 unique patients",
              "Cohort 3 alert observations", "Cohort 3 unique patients"),
  n = c(nrow(cohort2), n_distinct(cohort2$study_id),
        nrow(cohort3), n_distinct(cohort3$study_id)))

print(cohort_counts)
write.csv(cohort_counts, file.path(output_dir, "00_cohort_counts.csv"),
          row.names = FALSE)

#Data-quality checks
missingness <- tibble(
  variable = names(cohort2),
  n_missing = sapply(cohort2, function(x) sum(is.na(x))),
  percent_missing = round(100 * n_missing / nrow(cohort2), 1))

write.csv(missingness, file.path(output_dir, "00_missing_data_by_variable.csv"),
          row.names = FALSE)

#Check duplicate alerts
duplicate_alerts <- cohort2 %>%
  count(study_id, date_alert, name = "n_rows") %>%
  filter(n_rows > 1) %>%
  mutate(duplicate_type = case_when(n_rows == 2 ~ "Duplicate",
      n_rows == 3 ~ "Triplicate",n_rows > 3 ~ "More than 3 registrations")) %>%
  arrange(desc(n_rows), study_id, date_alert)

write.csv(
  duplicate_alerts,file.path(output_dir, "00_possible_duplicate_alerts.csv"),
  row.names = FALSE)

print(names(cohort2))
print(summary(cohort2$date_alert))
print(table(cohort2$setting_at_id_testing, useNA = "ifany"))

#Multiple alerts per patients
multiple_alert_patients <- cohort2 %>%
  group_by(study_id) %>%
  summarise(n_alerts = n(),n_different_alert_dates = n_distinct(date_alert),
    alert_dates = paste(sort(unique(date_alert)),collapse = "; "),
    .groups = "drop") %>%
  filter(n_different_alert_dates > 1) %>%
  arrange(desc(n_different_alert_dates), study_id)

write.csv(multiple_alert_patients,
  file.path(output_dir, "00_patients_multiple_alert_dates.csv"),
  row.names = FALSE)

#Min. 6 weeks within alerts
multiple_alert_intervals <- cohort2 %>%
  distinct(study_id, date_alert) %>%
  arrange(study_id, date_alert) %>%
  group_by(study_id) %>%
  mutate(
    previous_alert_date = lag(date_alert),days_between_alerts = as.numeric(
      date_alert - previous_alert_date),
    at_least_6_weeks = case_when(is.na(days_between_alerts) ~ NA,
      days_between_alerts >= 42 ~ TRUE,TRUE ~ FALSE)) %>%
  filter(n() > 1) %>%
  ungroup()

write.csv(multiple_alert_intervals,
  file.path(output_dir, "00_alert_intervals_by_patient.csv"),row.names = FALSE)

#HELPFUNCTIONS
#Variables en percentages - n (%)
count_percent <- function(data, variable) {
  data %>%
    filter(!is.na({{ variable }})) %>%
    count({{ variable }}, name = "n") %>%
    mutate(denominator = sum(n), percent = 100 * n / denominator)}

#Median and IQR
median_iqr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) 
    return(tibble(n = 0, median = NA_real_, q1 = NA_real_, q3 = NA_real_))
  tibble(n = length(x),median = median(x),q1 = as.numeric(quantile(x, 0.25)),
    q3 = as.numeric(quantile(x, 0.75)))}

#Summary logical values
logical_summary <- function(x) {
  denom <- sum(!is.na(x))
  n_yes <- sum(x %in% TRUE, na.rm = TRUE)
  tibble(n = n_yes, denominator = denom,
         percent = ifelse(denom > 0, 100 * n_yes / denom, NA_real_))}

#Export table to Word
export_gtsummary <- function(tbl, filename) {
  ft <- as_flex_table(tbl) %>% autofit()
  save_as_docx("Table" = ft, path = file.path(output_dir, filename))}

#Event within timewindow
in_window <- function(event_date, start_date, days = 42) {
  !is.na(event_date) & !is.na(start_date) &
    event_date >= start_date & event_date <= (start_date + days)}

##################################
#COHORT 2 - ID ANEMIA & PBM ALERT#
##################################
######################################
#RQ1 - DISTRIBUTION CLINICAL SETTING#
######################################
table_rq2_1 <- tryCatch({
  cohort2 %>%
    select(setting_at_id_testing,age_pickup_hb,age_group,gender,cancer_type,
      treatment_intent) %>%
    gtsummary::tbl_summary(by = setting_at_id_testing,
      statistic = list(all_continuous() ~ "{median} ({p25}–{p75})",
        all_categorical() ~ "{n} ({p}%)"),
      digits = all_continuous() ~ 1,missing = "ifany",
      label = list(age_pickup_hb ~ "Age, median (Q1–Q3)",age_group ~ "Age group",
        gender ~ "Gender",cancer_type ~ "Cancer type",
        treatment_intent ~ "Treatment intent")) %>%
    gtsummary::add_overall(last = FALSE) %>%
    gtsummary::modify_header(label = "**Characteristic**",
      all_stat_cols() ~ "**{level}** (n = {n})") %>%
    gtsummary::bold_labels()
  }, error = function(e) {
  message("FOUT BIJ AANMAKEN TABEL: ", conditionMessage(e))
    NULL})

print(table_rq2_1)
export_gtsummary(table_rq2_1, "Cohort2_RQ1_patient_characteristics.docx")

#Where did the Inpatient diagnosed ID their IV-iron
#Alert pick up
alert_pickup <- cohort2 %>%
  distinct(alert_id, .keep_all = TRUE) %>%
  mutate(alert_setting = stringr::str_to_title(
      stringr::str_trim(as.character(setting_at_id_testing)))) %>%
  filter(alert_setting %in% c("Inpatient", "Outpatient")) %>%
  count(alert_setting) %>%
  mutate(percentage = n / sum(n) * 100)

#IV iron administration with inpatient
iron_setting <- cohort2 %>%
  filter(setting_at_id_testing == "Inpatient",
    first_iron_after_alert | second_iron_after_alert) %>%
  mutate(date_first_iron_after_alert = case_when(
      first_iron_after_alert ~ date_first_administration,
      second_iron_after_alert ~ date_second_administration,TRUE ~ as.Date(NA)),
    iron_setting = stringr::str_to_title(
      stringr::str_trim(as.character(setting_receiving_injectafer)))) %>%
  group_by(study_id) %>%
  arrange(date_first_iron_after_alert,.by_group = TRUE) %>%
  slice(1) %>%
  ungroup() %>%
  filter(iron_setting %in% c("Inpatient", "Outpatient")) %>%
  count(iron_setting) %>%
  mutate(percentage = n / sum(n) * 100)

#Results
#Alert pick-up
inpatient_alerts <- alert_pickup %>%filter(alert_setting == "Inpatient")

outpatient_alerts <- alert_pickup %>%filter(alert_setting == "Outpatient")

#IV iron administration
inpatient_iron <- iron_setting %>%filter(iron_setting == "Inpatient")

outpatient_iron <- iron_setting %>%filter(iron_setting == "Outpatient")

#Make table
#Helper function to format n (%)
format_result <- function(data) {
  if (nrow(data) == 0) 
    {return("0 (0.0%)")}
  sprintf("%d (%.1f%%)",data$n[1],data$percentage[1])}

table_rq1_setting_final <- tibble::tibble(
  Characteristic = c("Alert pick-up, n (%)",
    "IV iron administration among inpatient alerts (n = 83), n (%)"),
  Inpatient = c(format_result(inpatient_alerts),format_result(inpatient_iron)),
  Outpatient = c(format_result(outpatient_alerts),format_result(outpatient_iron)))

print(table_rq1_setting_final)

table_rq1_setting_word <- flextable::flextable(
  table_rq1_setting_final) %>%
  flextable::set_header_labels(
    Characteristic = "",Inpatient = "Inpatient",Outpatient = "Outpatient") %>%
  flextable::autofit() %>%
  flextable::bold(part = "all",bold = FALSE)

#Word document
flextable::save_as_docx("Table" = table_rq1_setting_word,path = file.path(
    output_dir,"RQ1_alert_pickup_and_IV_iron_setting.docx"))

##Bar chart per cancer type & inpatient vs outpatient
##Data preparation
cancer_setting_data <- cohort2 %>%
  filter(!is.na(cancer_type),!is.na(setting_at_id_testing)) %>%
  mutate(setting_at_id_testing = stringr::str_to_title(
      stringr::str_trim(as.character(setting_at_id_testing)))) %>%
  filter(setting_at_id_testing %in% c("Inpatient", "Outpatient")) %>%
  count(cancer_type,setting_at_id_testing,name = "n") %>%
  tidyr::complete(cancer_type,
    setting_at_id_testing = c("Inpatient", "Outpatient"),fill = list(n = 0)) %>%
  group_by(setting_at_id_testing) %>%
  mutate(total = sum(n),percentage = 100 * n / total) %>%
  ungroup() %>%
  mutate(cancer_type = factor(cancer_type,levels = cancer_levels),
    setting_at_id_testing = factor(setting_at_id_testing,
      levels = c("Inpatient", "Outpatient")))

##Check numbers and percentages
cancer_setting_data %>%
  select(cancer_type, setting_at_id_testing, n, percentage) %>%
  tidyr::pivot_wider(names_from = setting_at_id_testing,
    values_from = c(n, percentage),values_fill = 0) %>%
  print(n = Inf)

##Vertical grouped bar chart
figure_rq1_cancer_type <- ggplot(
  cancer_setting_data,
  aes(x = cancer_type,y = percentage,fill = setting_at_id_testing)) +
  geom_col(position = position_dodge(width = 0.8),width = 0.7) +
  scale_y_continuous(limits = c(0, 50),breaks = seq(0, 100, 10),
    expand = c(0, 0)) +
  scale_fill_manual(values = c("Inpatient" = "lightblue",
      "Outpatient" = "#D9534F"),
    breaks = c("Inpatient", "Outpatient")) +
  labs(title = "Distribution of cancer types by clinical setting",
    x = "Cancer type",y = "Percentage of alerts (%)") +
  theme_minimal() +
  theme(plot.title = element_text(size = 13,face = "plain",
    margin = margin(b = 20)),
    plot.margin = margin(t = 30, r = 10, b = 30, l = 10),
    axis.text.x = element_text(size = 9,colour = "black",angle = 45,
      hjust = 1),
    axis.text.y = element_text(size = 10,colour = "black"),
    axis.title = element_text(size = 11,face = "plain"),
    legend.title = element_blank(),legend.position = "bottom",
    legend.direction = "horizontal",
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank())

##Display graph
print(figure_rq1_cancer_type)

#Safe graph as PNG
ggsave(file.path(output_dir,"Figure_RQ1_cancer_type_clinical_setting.png"),
  plot = figure_rq1_cancer_type,width = 11,height = 7,dpi = 300)

#Save results as CSV
write.csv(cancer_setting_data,file.path(output_dir,
    "Figure_RQ1_cancer_type_clinical_setting_data.csv"),row.names = FALSE)

#######################################
#RQ2 - IV IRON, ESA OR RBC TRANSFUSION#
#######################################
#Date within study period
in_window <- function(event_date, start_date, days = 42) {
  !is.na(event_date) &!is.na(start_date) &event_date >= start_date &
    event_date <= start_date + days}

cohort2 <- cohort2 %>%
  mutate(
    #IV iron within 42 days after alert
    iv_iron_within42 =in_window(date_first_administration, date_alert, 42) |
      in_window(date_second_administration, date_alert, 42),
    #ESA according to original definition
    esa_within_period =!is.na(date_first_esa_administration) &
      !is.na(date_last_esa_administration) &
      date_alert >= date_first_esa_administration &
      date_alert <= date_last_esa_administration,
    #RBC transfusion within 42 days after alert
    rbc_before_alert_window =
      in_window(date_rbc_before_injectafer, date_alert, 42),
    rbc_after_alert_window =
      in_window(date_of_rbc_after_injectafer, date_alert, 42),
    rbc_within42 =
      rbc_before_alert_window | rbc_after_alert_window)

#Hb category and treatment classification
cohort2_rq2 <- cohort2 %>%
  mutate(
    #Hb category
    hb_category = case_when(
      !is.na(hb_start_mailing) & hb_start_mailing <= 8 ~ "Hb ≤ 8 g/dl",
      !is.na(hb_start_mailing) & hb_start_mailing > 8 &
        hb_start_mailing <= 10 ~ "Hb 8–10 g/dl",
      !is.na(hb_start_mailing) & hb_start_mailing > 10 &
        hb_start_mailing <= 11 ~ "Hb 10–11 g/dl",
      TRUE ~ NA_character_),
    hb_category = factor(hb_category,levels = c(
        "Hb ≤ 8 g/dl",
        "Hb 8–10 g/dl",
        "Hb 10–11 g/dl")),
    #Replace missing treatment indicators with FALSE
    iv_iron_within42 = tidyr::replace_na(iv_iron_within42, FALSE),
    esa_within_period = tidyr::replace_na(esa_within_period, FALSE),
    rbc_within42 = tidyr::replace_na(rbc_within42, FALSE),
    #Classification of all treatment categories
    treatment_combination = case_when(
      #All three treatments
      iv_iron_within42 & esa_within_period & rbc_within42 ~
        "IV iron + ESA + RBC transfusion",
      #Two treatments
      iv_iron_within42 & esa_within_period ~ "IV iron + ESA",
      iv_iron_within42 & rbc_within42 ~ "IV iron + RBC transfusion",
      esa_within_period & rbc_within42 ~ "ESA + RBC transfusion",
      #Monotherapy
      iv_iron_within42 ~ "IV iron monotherapy",
      esa_within_period ~ "ESA monotherapy",
      rbc_within42 ~"RBC transfusion monotherapy",
      #No treatment
      TRUE ~ "No therapy"),
    #Order of treatment categories
    treatment_combination = factor(treatment_combination,
      levels = c("IV iron monotherapy","ESA monotherapy",
        "RBC transfusion monotherapy","IV iron + ESA",
        "IV iron + RBC transfusion","ESA + RBC transfusion",
        "IV iron + ESA + RBC transfusion","No therapy"))) %>%
  filter(!is.na(hb_category))

#Calculate numbers and percentages per Hb category
therapy_hb_summary <- cohort2_rq2 %>%
  count(hb_category,treatment_combination,name = "n") %>%
  tidyr::complete(hb_category,treatment_combination,fill = list(n = 0)) %>%
  group_by(hb_category) %>%
  mutate(N = sum(n),percentage = 100 * n / N,
    result = sprintf("%d (%.1f%%)", n, percentage)) %>%
  ungroup()

#Check total number of alerts per Hb category
check_rq2 <- therapy_hb_summary %>%
  group_by(hb_category) %>%
  summarise(total_categories = sum(n),total_alerts = first(N),
    total_percentage = sum(percentage),
    correct = total_categories == total_alerts,.groups = "drop")

print(check_rq2)

#Prepare table for Word
therapy_hb_table <- therapy_hb_summary %>%
  select(treatment_combination,hb_category,result) %>%
  tidyr::pivot_wider(names_from = hb_category,values_from = result) %>%
  rename(Therapy = treatment_combination)

#Create Word table
therapy_hb_word <- flextable::flextable(
  therapy_hb_table) %>%
  flextable::set_caption("Antianemic treatment by Hb level") %>%
  flextable::autofit() %>%
  flextable::bold(part = "header",bold = TRUE) %>%
  flextable::align(align = "center",part = "all") %>%
  flextable::align(j = 1,align = "left",part = "all")

#Save Word document
flextable::save_as_docx("Antianemic treatment by Hb level" = therapy_hb_word,
  path = file.path(output_dir,
    "RQ2_antianemic_treatment_by_Hb_level.docx"))

#Display results
print(therapy_hb_summary)
print(therapy_hb_table)

#############################################
#RQ3 - RBC TRANSFUSION WITHOUT PRIOR IV IRON#
#############################################
cohort2 <- cohort2 %>% mutate(first_iron_date_num = pmin(
    as.numeric(date_first_administration),
    as.numeric(date_second_administration),na.rm = TRUE),
  first_iron_date_num = if_else(is.infinite(first_iron_date_num),
    NA_real_,first_iron_date_num),
  first_iron_date_any = as.Date(first_iron_date_num,origin = "1970-01-01"),
  iv_iron_before_rbc = !is.na(first_iron_date_any) &
    !is.na(rbc_candidate_date) &first_iron_date_any <= rbc_candidate_date,
  rbc_without_prior_iron = rbc_within42 & !iv_iron_before_rbc)

#Hb at the moment of transfusion
cohort2 <- cohort2 %>% mutate(
  hb_at_rbc_candidate = case_when(!is.na(date_rbc_before_injectafer) &
      rbc_candidate_date == date_rbc_before_injectafer ~
      hb_at_transfusion_before_g_dl,
    !is.na(date_of_rbc_after_injectafer) &
      rbc_candidate_date == date_of_rbc_after_injectafer ~
      hb_at_transfusion_after_g_dl,TRUE ~ NA_real_))

#Table in word
#Total amount of alerts
total_alerts <- nrow(cohort2)

#Alerts with RBC-transfusion without previous IV-iron
n_rbc_without_iron <- sum(cohort2$rbc_without_prior_iron,na.rm = TRUE)

#Percentage (all alerts)
pct_rbc_without_iron <- 100 * n_rbc_without_iron / total_alerts

#Hb-values at the moment of transfusion
hb_values <- cohort2 %>%
  filter(rbc_without_prior_iron == TRUE) %>%
  pull(hb_at_rbc_candidate) %>%
  na.omit()

#Hb-values
n_hb_available <- length(hb_values)

#Median and IQR
hb_median <- if (n_hb_available > 0) median(hb_values) else NA_real_
hb_q1 <- if (n_hb_available > 0) quantile(hb_values, 0.25) else NA_real_
hb_q3 <- if (n_hb_available > 0) quantile(hb_values, 0.75) else NA_real_

#Hb-results
hb_result <- if (n_hb_available > 0) {
  sprintf("%.1f (%.1f–%.1f)", hb_median, hb_q1, hb_q3)} else {
  "Not available"}

#Overview table
rq3_table <- tibble(Characteristic = c(
    "RBC transfusion, n (%)","Hb at time of transfusion, median (Q1–Q3), g/dL"),
  Result = c(sprintf("%d (%.1f%%)", n_rbc_without_iron, pct_rbc_without_iron),
    hb_result))

#Make Word table
rq3_word <- flextable(rq3_table) %>%
  set_caption(
    "Table: RBC transfusion within 42 days after alert without prior IV iron") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "left", part = "all") %>%
  valign(valign = "center", part = "all")

#Safe Word document
save_as_docx("Cohort 2 - RQ3" = rq3_word,path = file.path(output_dir,
    "RQ3_RBC_without_prior_iron.docx"))

#Table in R
print(rq3_word)

#################################
#RQ4 - NO IV IRON ADMINISTRATION#
#################################
#Alerts without IV iron within 42 days
cohort2 <- cohort2 %>%
  mutate(received_any_iv_iron_after_alert =
      first_iron_after_alert | second_iron_after_alert,
    not_received_iv_iron_after_alert =!received_any_iv_iron_after_alert)

#Alerts without IV iron within 42 days
rq4_cohort <- cohort2 %>%
  filter(not_received_iv_iron_after_alert)

cat("Total alerts in Cohort 2:", nrow(cohort2), "\n")
cat("Alerts without IV iron within 42 days:", nrow(rq4_cohort), "\n")

#Automatic identification of reason
rq4_cohort <- rq4_cohort %>%
  mutate(
    #DEATH WITHIN 3 MONTHS
    death_assessable = date_alert <= as.Date("2026-08-31"),
    death_within3months = death_assessable &!is.na(date_of_death) &
      date_of_death > date_alert &date_of_death <= (date_alert %m+% months(3)),
    #INPATIENT
    inpatient = !is.na(setting_at_id_testing) &
      setting_at_id_testing == "Inpatient",
    #Hb <8 OR Hb <10 IN CRT
    hb_below8 = !is.na(hb_start_mailing) &hb_start_mailing < 8,
    hb_below10_crt = !is.na(hb_start_mailing) &hb_start_mailing < 10 &
      !is.na(radiation) &radiation == "CRT",
    hb_criteria = hb_below8 | hb_below10_crt,
    #Hypophosphatemia before first IV-iron amdinistration
    lowest_phosphate_before_injectafer =
      !is.na(lowest_phosphate_before_injectafer) &
      lowest_phosphate_before_injectafer < 0.63 &
      !is.na(date_lowest_phosphate_before) &
      !is.na(date_first_administration) &
      date_lowest_phosphate_before < date_first_administration,
    #IV iron within 6 weeks
    previous_iv_date_1 = if_else(!is.na(date_first_administration) &
        date_first_administration < date_alert,
        as.numeric(date_first_administration),NA_real_),
    previous_iv_date_2 = if_else(!is.na(date_second_administration) &
        date_second_administration < date_alert,
        as.numeric(date_second_administration),NA_real_),
    last_previous_iv_num = 
      pmax(previous_iv_date_1,previous_iv_date_2,na.rm = TRUE),
    last_previous_iv_num = if_else(is.infinite(last_previous_iv_num),NA_real_,
      last_previous_iv_num),
    last_previous_iv_date = as.Date(last_previous_iv_num,origin = "1970-01-01"),
    recent_iv_iron = !is.na(last_previous_iv_date) &
      as.numeric(date_alert - last_previous_iv_date) >= 0 &
      as.numeric(date_alert - last_previous_iv_date) < 42)

#Reason per alert
rq4_cohort <- rq4_cohort %>%
  mutate(reason_no_iv_iron = case_when(
    death_within3months ~ "Death within 3 months",
      inpatient ~ "Inpatient",hb_criteria ~ "Hb < 8 or Hb < 10 in CRT",
      lowest_phosphate_before_injectafer ~ "Hypophosphatemia before IV iron",
      recent_iv_iron ~ "Previous IV iron < 6 weeks ago",
      TRUE ~ "Non-adherence"),
    reason_no_iv_iron = factor(reason_no_iv_iron,
        levels = c("Death within 3 months","Inpatient",
            "Hb < 8 or Hb < 10 in CRT","Hypophosphatemia before IV iron",
            "Previous IV iron < 6 weeks ago","Non-adherence")))

#Summary table with %
rq4_summary <- rq4_cohort %>%
  count(reason_no_iv_iron, .drop = FALSE) %>%
  mutate(total_alerts_without_iron = nrow(rq4_cohort),
    percentage = if_else(total_alerts_without_iron > 0,
      100 * n / total_alerts_without_iron,0),
    result = sprintf("%d (%.1f%%)",n,percentage)) %>%
  select(Reason = reason_no_iv_iron,n,percentage,result)

print(rq4_summary)

cat("Total percentage:",sum(rq4_summary$percentage),"%\n")

#Prepare Word document
rq4_table <- rq4_summary %>%
  select(Reason,Result = result)

rq4_word_table <- flextable(rq4_table) %>%
  set_caption("Reasons for not receiving IV iron within 42 days after alert") %>%
  autofit() %>%
  bold(part = "header") %>%
  align(align = "left", part = "all") %>%
  valign(valign = "center", part = "all")

#PIE CHART
#Prepare data pie chart
rq4_plot_data <- rq4_summary %>%
  filter(n > 0) %>%
  mutate(label = sprintf("%.1f%%", percentage))
rq4_pie <- ggplot(rq4_plot_data,aes(x = "",y = percentage,fill = Reason)) +
  scale_fill_manual(values = c("Death within 3 months" = "#D9534F",
      "Inpatient" = "#B7D9B5","Hb < 8 or Hb < 10 in CRT" = "lightblue",
      "Hypophosphatemia before IV iron" = "orange",
      "Previous IV iron < 6 weeks ago" = "lightyellow",
      "Non-adherence" = "#E8B4C8")) +
  geom_col(width = 1,colour = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = label),
            position = position_stack(vjust = 0.5),size = 4) +
  labs(title = "Reasons for not receiving IV iron within 42 days",
    fill = "Reason") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5,face = "bold",size = 13),
    legend.position = "right")

print(rq4_pie)

#Safe word document
rq4_doc <- read_docx()

rq4_doc <- body_add_par(rq4_doc,"Cohort 2 - Research Question 4",
  style = "heading 1")

rq4_doc <- body_add_par(rq4_doc,
  paste0("Reasons for not receiving IV iron within 42 days after alert. ",
    "Total number of alerts without IV iron: ",nrow(rq4_cohort),"."))

rq4_doc <- body_add_flextable(rq4_doc,value = rq4_word_table)

rq4_doc <- body_add_par(rq4_doc,"Distribution of reasons",style = "heading 2")

rq4_doc <- body_add_gg(rq4_doc,value = rq4_pie,width = 6.5,height = 5)

print(rq4_doc,target = 
        file.path(output_dir,"RQ4_reasons_no_IV_iron.docx"))

################################################
#COHORT 3 - ID ANEMIA & ALERT & IV IRON THERAPY#
################################################
################################
#RQ5 - IV IRON RECOMMENDED DOSE#
################################
#Prepare data
cohort3 <- cohort2 %>%
  mutate(weight_kg = as.numeric(as.character(weight_pickup_kg)),
    hb_at_alert = as.numeric(as.character(hb_start_mailing)),
    dose_first_mg = as.numeric(as.character(dose_first_administration_mg)),
    dose_second_mg = as.numeric(as.character(dose_second_administration_mg)))

#IV iron administration within 42 days
cohort3 <- cohort3 %>%
  mutate(first_iron_within42 =!is.na(date_first_administration) &
      date_first_administration > date_alert &
      date_first_administration <= date_alert + 42,
    second_iron_within42 =!is.na(date_second_administration) &
      date_second_administration > date_alert &
      date_second_administration <= date_alert + 42)

#Select cohort 3
cohort3 <- cohort3 %>%
  filter(first_iron_within42 | second_iron_within42)

##OR date cut-off 2026-10-12
##Prepare data
cohort3 <- cohort2 %>%
  mutate(
    weight_kg = as.numeric(as.character(weight_pickup_kg)),
    hb_at_alert = as.numeric(as.character(hb_start_mailing)),
    dose_first_mg = as.numeric(as.character(dose_first_administration_mg)),
    dose_second_mg = as.numeric(as.character(dose_second_administration_mg)))

##Restrict study population to alerts with complete 42-day follow-up
##Last available study date: 23 November 2026
##Last eligible alert date: 12 October 2026
study_end_date <- as.Date("2026-11-23")
last_eligible_alert_date <- study_end_date - 42

cohort3 <- cohort3 %>%
  filter(!is.na(date_alert),date_alert <= last_eligible_alert_date)

##IV iron administration within 42 days
cohort3 <- cohort3 %>%
  mutate(first_iron_within42 = !is.na(date_first_administration) &
      date_first_administration > date_alert &
      date_first_administration <= date_alert + 42,
    second_iron_within42 = !is.na(date_second_administration) &
      date_second_administration > date_alert &
      date_second_administration <= date_alert + 42)

##Select Cohort 3
##Only alerts with at least one IV iron administration within 42 days
cohort3 <- cohort3 %>%
  filter(first_iron_within42 | second_iron_within42)

#Calculate total administered IV iron dose
cohort3 <- cohort3 %>%
  mutate(total_iv_iron_dose_mg = case_when(
      #Beide toedieningen binnen 42 dagen en beide dosissen gekend
      first_iron_within42 & second_iron_within42 &
        !is.na(dose_first_mg) & !is.na(dose_second_mg) ~
        dose_first_mg + dose_second_mg,
      #Beide toedieningen binnen 42 dagen, maar minstens één dosis ontbreekt
      first_iron_within42 & second_iron_within42 ~ NA_real_,
      #Alleen de eerste toediening binnen 42 dagen
      first_iron_within42 & !second_iron_within42 ~ dose_first_mg,
      #Alleen de tweede toediening binnen 42 dagen
      !first_iron_within42 & second_iron_within42 ~ dose_second_mg,
      TRUE ~ NA_real_))

#Hb- and weight
cohort3 <- cohort3 %>%
  mutate(hb_weight_group = case_when(hb_at_alert < 10 & weight_kg < 70 ~
        "Hb < 10 g/dL\nWeight < 70 kg",hb_at_alert < 10 & weight_kg >= 70 ~
        "Hb < 10 g/dL\nWeight ≥ 70 kg",hb_at_alert >= 10 & weight_kg < 70 ~
        "Hb ≥ 10 g/dL\nWeight < 70 kg",hb_at_alert >= 10 & weight_kg >= 70 ~
        "Hb ≥ 10 g/dL\nWeight ≥ 70 kg",TRUE ~ NA_character_),
    hb_weight_group = factor(hb_weight_group,levels = c(
        "Hb < 10 g/dL\nWeight < 70 kg","Hb < 10 g/dL\nWeight ≥ 70 kg",
        "Hb ≥ 10 g/dL\nWeight < 70 kg","Hb ≥ 10 g/dL\nWeight ≥ 70 kg")))

#Recommended ESMO dosages
cohort3 <- cohort3 %>%
  mutate(recommended_dose_mg = case_when(
      hb_at_alert < 10 & weight_kg < 70 ~ 1500,
      hb_at_alert < 10 & weight_kg >= 70 ~ 2000,
      hb_at_alert >= 10 & weight_kg < 70 ~ 1000,
      hb_at_alert >= 10 & weight_kg >= 70 ~ 1500,
      TRUE ~ NA_real_))

#Compare dose with ESMO guidelines
cohort3 <- cohort3 %>%
  mutate(dose_category = case_when(
      is.na(total_iv_iron_dose_mg) |is.na(recommended_dose_mg) ~ NA_character_,
      total_iv_iron_dose_mg < recommended_dose_mg ~ 
        "Below recommended dose",
      total_iv_iron_dose_mg == recommended_dose_mg ~ 
        "Recommended dose received",
      total_iv_iron_dose_mg > recommended_dose_mg ~ 
        "Above recommended dose"),
    dose_category = factor(dose_category,levels = c("Below recommended dose",
        "Recommended dose received","Above recommended dose")))

#Analysis population for RQ5
cohort3_rq5 <- cohort3 %>%
  filter(!is.na(hb_weight_group),!is.na(total_iv_iron_dose_mg),
    !is.na(recommended_dose_mg),!is.na(dose_category))

#Alerts
n_cohort3 <- nrow(cohort3)

n_rq5 <- nrow(cohort3_rq5)

n_excluded <- n_cohort3 - n_rq5

cat("Total alert records in Cohort 3:",n_cohort3,"\n")

cat("Alerts included in dose comparison:",n_rq5,"\n")

cat("Alerts excluded due to missing data:",n_excluded,"\n")

#Calculate percentages per Hb- and weight
rq5_dose_summary <- cohort3_rq5 %>%
  count(hb_weight_group,dose_category) %>%
  complete(hb_weight_group,dose_category,fill = list(n = 0)) %>%
  group_by(hb_weight_group) %>%
  mutate(group_total = sum(n),percentage = ifelse(group_total > 0,
      n / group_total * 100,NA_real_),
    percentage_label = ifelse(n > 0,paste0(round(percentage, 1), "%"),"")) %>%
  ungroup()

print(rq5_dose_summary)

#Asign colors
rq5_colours <- c("Below recommended dose" = "#D9534F",
  "Recommended dose received" = "lightblue",
  "Above recommended dose" = "#E8B4C8")

#Vertical bar chart
rq5_plot <- ggplot(rq5_dose_summary,aes(x = hb_weight_group,
    y = percentage,fill = dose_category)) +
  geom_col(position = position_dodge(width = 0.8),width = 0.7,na.rm = TRUE) +
  scale_fill_manual(values = rq5_colours,drop = FALSE) +
  scale_y_continuous(breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = c(0, 110),clip = "off") +
  labs(title = "Adequacy of IV iron dose according to Hb and weight",
    x = NULL,y = "Percentage of alerts (%)",fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",plot.title = element_text(size = 14,
      face = "plain",hjust = 0.5,margin = margin(b = 20)),
    axis.title.y = element_text(size = 11,margin = margin(r = 12)),
    axis.text.x = element_text(size = 9.5,colour = "black",lineheight = 1.1),
    axis.text.y = element_text(size = 10,colour = "black"),
    legend.text = element_text(size = 9),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    plot.margin = margin(t = 20,r = 15,b = 15,l = 15))

print(rq5_plot)

#Safe graph
ggsave(filename = file.path(output_dir,"RQ5_dose_adequacy_12-10.png"),
  plot = rq5_plot,width = 10,height = 6,dpi = 300,bg = "white")

#Table
rq5_table <- rq5_dose_summary %>%
  select(hb_weight_group,dose_category,n,percentage,group_total) %>%
  mutate(result = paste0(n," (",round(percentage, 1),"%)")) %>%
  select(hb_weight_group,dose_category,result,group_total) %>%
  pivot_wider(names_from = dose_category,values_from = result) %>%
  rename(`Hb and weight group` = hb_weight_group,
    `Below recommended dose n (%)` =`Below recommended dose`,
    `Recommended dose n (%)` =`Recommended dose received`,
    `Above recommended dose n (%)` =`Above recommended dose`,
    `Total alerts (N)` = group_total)

print(rq5_table)

#Make table in Word
ft_rq5_table <- flextable(rq5_table) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  align(align = "center",part = "all") %>%
  align(j = 1,align = "left",part = "all") %>%
  autofit()

#Make Word-document
rq5_doc <- read_docx() %>%
  body_add_par("RQ5 – Recommended IV iron dose",style = "heading 1") %>%
  body_add_par(paste0("Cohort 3 included ",n_cohort3,
      " alert records with at least one IV iron administration ",
      "within 42 days after the alert. ",
      n_rq5," alert records had complete data for the dose comparison."),
    style = "Normal") %>%
  body_add_par("Adequacy of IV iron dose according to Hb and weight",
    style = "heading 2") %>%
  body_add_img(src = file.path(output_dir,
      "RQ5_dose_adequacy_by_Hb_weight.png"),width = 6.5,height = 4) %>%
  body_add_par("Distribution of dose adequacy by Hb and weight group",
    style = "heading 2") %>%
  body_add_flextable(ft_rq5_table)

#Safe Word document
print(rq5_doc,
  target = file.path(output_dir,"RQ5_recommended_dose_12-10.docx"))

##RQ5A: Time interval between first & second IV iron administration
##Selection of Cohort 3 with two administrations
rq5a_two_administrations <- cohort2 %>%
  mutate(date_first_administration = as.Date(date_first_administration),
    date_second_administration = as.Date(date_second_administration),
    interval_days = as.numeric(
      date_second_administration - date_first_administration)) %>%
  filter(!is.na(date_first_administration),
    !is.na(date_second_administration),interval_days >= 0)

##Control proportion
n_two_administrations <- nrow(rq5a_two_administrations)

##Calculate median time and IQR
rq5a_median_time <- rq5a_two_administrations %>%
  summarise(median_days = median(interval_days, na.rm = TRUE),
    Q1 = quantile(interval_days, 0.25, na.rm = TRUE),
    Q3 = quantile(interval_days, 0.75, na.rm = TRUE),
    min_days = min(interval_days, na.rm = TRUE),
    max_days = max(interval_days, na.rm = TRUE))

print(rq5a_median_time)

cat("Median time between administrations:",rq5a_median_time$median_days,
  "days (IQR:",rq5a_median_time$Q1, "-",rq5a_median_time$Q3, ")\n")

##Weekcategories
week_levels <- c(
  "1 week (0-7 days)",
  "2 weeks (8-14 days)",
  "3 weeks (15-21 days)",
  "4 weeks (22-28 days)",
  "5 weeks (29-35 days)",
  "6 weeks (36-42 days)",
  "> 6 weeks (> 42 days)")

rq5a_two_administrations <- rq5a_two_administrations %>%
  mutate(interval_category = case_when(
      interval_days <= 7  ~ "1 week (0-7 days)",
      interval_days <= 14 ~ "2 weeks (8-14 days)",
      interval_days <= 21 ~ "3 weeks (15-21 days)",
      interval_days <= 28 ~ "4 weeks (22-28 days)",
      interval_days <= 35 ~ "5 weeks (29-35 days)",
      interval_days <= 42 ~ "6 weeks (36-42 days)",
      interval_days > 42  ~ "> 6 weeks (> 42 days)"),
    interval_category = factor(interval_category,levels = week_levels))

##Calculate proportion and percentage per week
rq5a_summary <- rq5a_two_administrations %>%
  count(interval_category, .drop = FALSE) %>%
  mutate(percentage = n / n_two_administrations * 100,result = paste0(
      n, " (", sprintf("%.1f", percentage), "%)"))

print(rq5a_summary)

##Table
rq5a_table <- rq5a_summary %>%
  transmute(`Interval between 2 IV iron administrations` = 
      as.character(interval_category),`Alert records, n (%)` = result)

print(rq5a_table)

##Make table
rq5a_flextable <- flextable(rq5a_table) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  align(j = 2, align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  autofit()

##Export to Word
rq5a_doc <- read_docx() %>%
  body_add_par(
    "Table 15: Time interval between the first and second IV iron administrations in Cohort 3",
    style = "heading 2") %>%
  body_add_par(paste0("Alert records with two administrations: N = ",
      n_two_administrations, "."),style = "Normal") %>%
  body_add_par(
    paste0(
      "The median time between the first and second IV iron administrations was ",
      rq5a_median_time$median_days," days (IQR ",
      rq5a_median_time$Q1,"-",
      rq5a_median_time$Q3," days)."),style = "Normal") %>%
  body_add_flextable(rq5a_flextable)

print(rq5a_doc,target = file.path(output_dir,
    "RQ5A_time_interval_between_administrations.docx"))

############################################
#RQ6 - HEMATOLOGICAL RESPONSE AFTER IV-IRON#
############################################
#Read in original Cohort 2
original_data <- read_excel(
  "PBM_data collection.xlsx",sheet = "Cohort 2") %>%
  clean_names() %>%
  mutate(original_row = row_number(),
    hb_date_raw = trimws(as.character(date_hb_increase)),
    hb_date_numeric = suppressWarnings(as.numeric(hb_date_raw)),
    hb_date_text = suppressWarnings(dmy(hb_date_raw, quiet = TRUE)),
    hb_date_corrected = case_when(!is.na(hb_date_numeric) ~
        as.Date(hb_date_numeric, origin = "1899-12-30"),
      !is.na(hb_date_text) ~ hb_date_text,TRUE ~ as.Date(NA)))

#Control if alert_id corresponds to original_row
if (any(cohort2$alert_id != seq_len(nrow(cohort2)))) {
  stop(
    "De alert_id's komen niet overeen met de oorspronkelijke rijvolgorde.")}

if (anyDuplicated(original_data$original_row)) {
  stop("Er zijn dubbele oorspronkelijke rijnummers.")}

#Prepare data
rq6_data <- cohort3 %>%
  mutate(hb_increase_clean = tolower(trimws(as.character(hb_increase))),
    hb_start = suppressWarnings(as.numeric(
        gsub(",", ".", as.character(hb_start_mailing)))),
    hb_followup = suppressWarnings(as.numeric(
        gsub(",",".",as.character(hb_after_6w_injectafer_g_dl)))),
    last_iron_administration = case_when(is.na(date_first_administration) &
        is.na(date_second_administration) ~ as.Date(NA),
      is.na(date_second_administration) ~ date_first_administration,
      is.na(date_first_administration) ~ date_second_administration,
      TRUE ~ pmax(date_first_administration,date_second_administration))) %>%
  left_join(
    original_data %>%
      select(original_row,hb_date_corrected),
    by = c("alert_id" = "original_row")) %>%
  mutate(date_hb_increase = hb_date_corrected) %>%
  select(-hb_date_corrected)

#Hb increase in Cohort 3
rq6a_table <- rq6_data %>%
  mutate(hb_increase_category = case_when(
      hb_increase_clean == "yes" ~ "Yes",
      hb_increase_clean == "no" ~ "No")) %>%
  count(hb_increase_category) %>%
  complete(hb_increase_category = c("Yes", "No"),
    fill = list(n = 0)) %>%
  mutate(percentage = n / nrow(rq6_data) * 100,result = paste0(n," (",
      sprintf("%.1f", percentage),"%)")) %>%
  select(`Hb increase` = hb_increase_category,`N (%)` = result)

print(rq6a_table)

#Time between IV iron and Hb increase
rq6_data <- rq6_data %>%
  mutate(days_until_hb_increase = as.numeric(
      date_hb_increase - last_iron_administration),
    hb_increase_period = case_when(hb_increase_clean != "yes" ~ NA_character_,
      is.na(days_until_hb_increase) ~ "Missing date",
      days_until_hb_increase <= 42 ~ "< 6 weeks",
      days_until_hb_increase <= 49 ~ "43-49 days",
      days_until_hb_increase > 49 ~ "> 49 days"))

#Table 6b
rq6b_table <- rq6_data %>%
  filter(hb_increase_clean == "yes") %>%
  count(hb_increase_period) %>%
  mutate(hb_increase_period = factor(hb_increase_period,
      levels = c("< 6 weeks","43-49 days","> 49 days","Missing date"))) %>%
  arrange(hb_increase_period) %>%
  mutate(percentage = n / sum(n) * 100,result = paste0(n," (",
      sprintf("%.1f", percentage),"%)")) %>%
  select(`Time between last IV iron and Hb increase` =
      hb_increase_period,`N (%)` = result)

print(rq6b_table)

#Clinical relevance of Hb increase
rq6c_data <- rq6_data %>%
  filter(hb_increase_clean == "yes") %>%
  mutate(hb_change = hb_followup - hb_start,
    clinical_relevance = case_when(
      is.na(hb_start) | is.na(hb_followup) ~ "Missing Hb value",
      hb_change >= 2 ~ "Hb increase ≥ 2 g/dl",
      hb_change < 2 ~ "Hb increase < 2 g/dl"))

#Table 6c
rq6c_table <- rq6c_data %>%
  count(clinical_relevance) %>%
  mutate(clinical_relevance = factor(clinical_relevance,
      levels = c("Hb increase ≥ 2 g/dl","Hb increase < 2 g/dl",
        "Missing Hb value"))) %>%
  arrange(clinical_relevance) %>%
  mutate(percentage = n / nrow(rq6c_data) * 100,result = paste0(n, " (",
      sprintf("%.1f", percentage), "%)")) %>%
  select(`Clinical relevance of Hb increase` = clinical_relevance,
    `N (%)` = result)

print(rq6c_table)

#Everything in 1 table
rq6_combined_table <- bind_rows(
  tibble(Characteristic = "Total alerts receiving IV iron within 42 days",
    `N (%)` = as.character(nrow(rq6_data))),
  tibble(Characteristic = "Hb increase",`N (%)` = ""),
  rq6a_table %>%
    rename(Characteristic = `Hb increase`) %>%
    mutate(Characteristic = paste0("   ", Characteristic)),
  tibble(
    Characteristic = "Time between last IV iron administration and Hb increase",
    `N (%)` = ""),
  rq6b_table %>%
    rename(Characteristic =`Time between last IV iron and Hb increase`) %>%
    mutate(Characteristic = paste0("   ", Characteristic)),
  tibble(Characteristic = "Clinical relevance of Hb increase",`N (%)` = ""),
  rq6c_table %>%
    rename(Characteristic =`Clinical relevance of Hb increase`) %>%
    mutate(Characteristic = paste0("   ", Characteristic)))

#Combine format tables
ft_rq6 <- flextable(rq6_combined_table) %>%
  set_header_labels(Characteristic = "",`N (%)` = "N (%)") %>%
  autofit() %>%
  bold(part = "all", bold = FALSE)

save_as_docx(ft_rq6,path = file.path(output_dir, "RQ6_results.docx"))

#Export Word
output_dir <- "PBM_analysis_output"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)}

doc <- read_docx()
doc <- doc %>%
  body_add_par("RQ6 - Haemoglobin increase after IV iron administration",
    style = "heading 1") %>%
  body_add_flextable(ft_rq6)

print(doc,target = file.path(output_dir,"RQ6_results.docx"))

cat("\nRQ6 combined table successfully exported to Word.\n")

##RQ6A - therapy/surgery during Hb follow-up
##Check systemic treatment types
rq6_data %>%
  count(systemic_treatment_type_most_recent, sort = TRUE)

##Check surgery information
rq6_data %>%
  count(surgery, sort = TRUE)

##Check surgery types
rq6_data %>%
  count(type_surgery, sort = TRUE)

##Function to convert dates
convert_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, c("POSIXct", "POSIXlt"))) return(as.Date(x))
  x <- trimws(as.character(x))
  x_numeric <- suppressWarnings(as.numeric(x))
  result <- as.Date(rep(NA_character_, length(x)))
  numeric_dates <- !is.na(x_numeric) & x != ""
  result[numeric_dates] <- as.Date(x_numeric[numeric_dates],
    origin = "1899-12-30")
  text_dates <- !numeric_dates & !is.na(x) & x != ""
  result[text_dates] <- suppressWarnings(dmy(x[text_dates], quiet = TRUE))
  missing_dates <- text_dates & is.na(result)
  result[missing_dates] <- suppressWarnings(ymd(x[missing_dates], quiet = TRUE))
  result}

##Prepare additional RQ6A dataset
rq6a_data <- rq6_data %>%
  filter(hb_increase_clean == "yes") %>%
  mutate(
    ##Convert dates
    treatment_start_date = convert_date(start_date),
    treatment_stop_date = convert_date(stop_date),
    surgery_date_clean = convert_date(date_surgery),
    period_start = convert_date(last_iron_administration),
    period_end = convert_date(date_hb_increase),
    ##Identify chemotherapy
    chemotherapy_recorded = case_when(
      is.na(systemic_treatment_type_most_recent) ~ NA,
      str_detect(systemic_treatment_type_most_recent,
        regex("chemotherapy|chemoradiotherapy", ignore_case = TRUE)
      ) ~ TRUE,
      TRUE ~ FALSE),
    ##Chemotherapy during period
    chemotherapy_during_period = case_when(
      chemotherapy_recorded == FALSE ~ FALSE,
      chemotherapy_recorded == TRUE & (is.na(treatment_start_date) |
           is.na(period_start) | is.na(period_end)) ~ NA,
      treatment_start_date > period_end ~ FALSE,
      treatment_start_date >= period_start &
        treatment_start_date <= period_end ~ TRUE,
      treatment_start_date < period_start &
        is.na(treatment_stop_date) ~ NA,
      treatment_start_date < period_start &
        treatment_stop_date >= period_start ~ TRUE,
      treatment_stop_date < period_start ~ FALSE,
      TRUE ~ NA),
    ##Surgery during period
    surgery_during_period = case_when(
      surgery == "No" ~ FALSE,
      surgery == "Yes" & (is.na(surgery_date_clean) | is.na(period_start) |
           is.na(period_end)) ~ NA,
      surgery == "Yes" & surgery_date_clean >= period_start &
        surgery_date_clean <= period_end ~ TRUE, surgery == "Yes" ~ FALSE,
      TRUE ~ NA),
    ##Calculate Hb change
    hb_change = hb_followup - hb_start,
    ##Clinical relevance of Hb increase
    hb_response_category = case_when(is.na(hb_change) ~ "Missing Hb values",
      hb_change >= 2 ~ "Hb increase ≥ 2 g/dl",
      hb_change < 2 ~ "Hb increase < 2 g/dl"))

##Combine chemotherapy & surgery
rq6a_data <- rq6a_data %>%
  mutate(treatment_category = case_when(chemotherapy_during_period == TRUE &
        surgery_during_period == TRUE ~ "Chemotherapy and surgery",
      chemotherapy_during_period == TRUE &
        surgery_during_period == FALSE ~ "Chemotherapy only",
      chemotherapy_during_period == FALSE &
        surgery_during_period == TRUE ~ "Surgery only",
      chemotherapy_during_period == FALSE &
        surgery_during_period == FALSE ~ "Neither chemotherapy nor surgery",
      TRUE ~ "Unknown"))

##Control results
##Chemotherapy during period
rq6a_data %>%
  count(chemotherapy_during_period)

##Surgery during period
rq6a_data %>%
  count(surgery_during_period)

##Combined treatment category
rq6a_data %>%
  count(treatment_category, sort = TRUE)

##Hb per treatmentcategory
rq6a_table <- rq6a_data %>%
  count(treatment_category,hb_response_category) %>%
  group_by(treatment_category) %>%
  complete(hb_response_category = c("Hb increase ≥ 2 g/dl",
      "Hb increase < 2 g/dl"),
    fill = list(n = 0)) %>%
  mutate(total = sum(n),percentage = n / total * 100,
    result = sprintf("%d (%.1f%%)", n, percentage)) %>%
  ungroup() %>%
  select(treatment_category,hb_response_category,result) %>%
  pivot_wider(names_from = hb_response_category,values_from = result)

rq6a_table

##Create flextable
rq6a_flex <- flextable(rq6a_table) %>%
  set_header_labels(treatment_category = "Treatment category",
    `Hb increase >=2 g/dl` = "Hb increase >=2 g/dl, n (%)",
    `Hb increase <2 g/dl` = "Hb increase <2 g/dl, n (%)",
    `Missing Hb values` = "Missing Hb values, n (%)") %>%
  theme_booktabs() %>%
  autofit() %>%
  align(align = "center", part = "all") %>%
  align(j = "treatment_category", align = "left", part = "all") %>%
  fontsize(size = 10, part = "all")

##Export to Word
doc_rq6a <- read_docx() %>%
  body_add_par(
    "Table. Haematological response according to chemotherapy and surgery",
    style = "heading 2") %>%
  body_add_flextable(rq6a_flex)

print(doc_rq6a,target = file.path(output_dir,"RQ6A_chemotherapy_surgery.docx"))

##################################################
#RQ7 - PHOSPHATE EVOLUTION BEFORE & AFTER IV-IRON#
##################################################
cohort3 <- cohort3 %>% mutate(
  phosphate_before_in21 = !is.na(date_lowest_phosphate_before) &
    date_lowest_phosphate_before >= date_first_administration - 21 &
    date_lowest_phosphate_before < date_first_administration,
  phosphate_after_in21 = !is.na(date_lowest_phosphate_after) &
    date_lowest_phosphate_after >= date_first_administration &
    date_lowest_phosphate_after <= date_first_administration + 21,
  phosphate_before_value = if_else(phosphate_before_in21, 
                                    lowest_phosphate_before_injectafer, NA_real_),
  phosphate_after_value = if_else(phosphate_after_in21,
                                  lowest_phosphate_after_injectafer, NA_real_),
  phosphate_before_category = case_when(
    is.na(phosphate_before_value) ~ NA_character_,
    phosphate_before_value > 0.63 ~ "Normal (> 0.63)",
    phosphate_before_value >= 0.32 & 
      phosphate_before_value <= 0.63 ~ "Low (0.32–0.63)",
    phosphate_before_value < 0.32 ~ "Severe (< 0.32)"),
  phosphate_after_category = case_when(
    is.na(phosphate_after_value) ~ NA_character_,
    phosphate_after_value > 0.63 ~ "Normal (> 0.63)",
    phosphate_after_value >= 0.32 & 
      phosphate_after_value <= 0.63 ~ "Low (0.32–0.63)",
    phosphate_after_value < 0.32 ~ "Severe (< 0.32)"))

phosphate_transitions <- cohort3 %>%
  filter(!is.na(phosphate_before_category),
         !is.na(phosphate_after_category)) %>%
  count(phosphate_before_category, phosphate_after_category, name = "n")
write.csv(phosphate_transitions, file.path(output_dir,
              "RQ7_phosphate_transitions.csv"), row.names = FALSE)

if (nrow(phosphate_transitions) > 0) {
  phosphate_long <- cohort3 %>%
    filter(!is.na(phosphate_before_category),
           !is.na(phosphate_after_category)) %>%
    select(alert_id, study_id, phosphate_before_category,
           phosphate_after_category) %>%
    pivot_longer(cols = c(phosphate_before_category, phosphate_after_category),
      names_to = "timepoint", values_to = "phosphate_category") %>%
    mutate(timepoint = factor(recode(timepoint,
               phosphate_before_category = "Before IV iron",
               phosphate_after_category = "After IV iron"),
        levels = c("Before IV iron", "After IV iron")),
      phosphate_category = factor(phosphate_category,
        levels = c("Normal (> 0.63)","Low (0.32–0.63)","Severe (< 0.32)")))
  p_phosphate <- ggplot(phosphate_long,
    aes(x = timepoint, stratum = phosphate_category, alluvium = alert_id,
        y = 1, fill = phosphate_category)) +
    geom_flow(stat = "alluvium", lode.guidance = "frontback", alpha = 0.55) +
    geom_stratum() +
    geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
    labs(x = NULL, y = "Number of alerts", fill = "Phosphate category",
         title = "Phosphate evolution before and after IV iron") +
    scale_fill_manual(values = c("Normal (> 0.63)" = "lightblue",
        "Low (0.32–0.63)" = "#E8B4C8","Severe (< 0.32)" = "#D9534F")) +
    theme_minimal()
  ggsave(file.path(output_dir, "Cohort3_RQ7_phosphate_alluvial.png"),
         p_phosphate, width = 9, height = 6, dpi = 300)}

#Overview table
phosphate_categories <- c("Normal (> 0.63)","Low (0.32–0.63)","Severe (< 0.32)")

phosphate_table <- phosphate_transitions %>%
  complete(phosphate_before_category = phosphate_categories,
    phosphate_after_category = phosphate_categories,fill = list(n = 0))

total_paired_alerts <- sum(phosphate_table$n)

phosphate_table <- phosphate_transitions %>%
  complete(phosphate_before_category = phosphate_categories,
    phosphate_after_category = phosphate_categories,fill = list(n = 0)) %>%
  mutate(`N (%)` = if (total_paired_alerts > 0) {
      sprintf("%.0f (%.1f%%)", n, 100 * n / total_paired_alerts)} else {
      "0 (0.0%)"}) %>%
  select(`Phosphate category before IV iron` = phosphate_before_category,
    `Phosphate category after IV iron` = phosphate_after_category,`N (%)`)

#Export to Word
ft_phosphate <- flextable(phosphate_table) %>%
  autofit() %>%
  bold(part = "all", bold = FALSE)

save_as_docx(ft_phosphate,
    path = file.path(output_dir, "RQ7_phosphate_transitions.docx"))

##############################################################
#RQ8 - INCIDENT HYPOPHOSPHATEMIA WITHIN 3 WEEKS AFTER IV-IRON#
##############################################################
#No hypophosphatemia before the first IV-iron administration
cohort3 <- cohort3 %>% mutate(
  baseline_phosphate_available = !is.na(date_lowest_phosphate_before) &
    !is.na(lowest_phosphate_before_injectafer) &
    date_lowest_phosphate_before < date_first_administration &
    date_lowest_phosphate_before >= date_first_administration - 21,
  no_preexisting_hypophosphatemia = baseline_phosphate_available &
    lowest_phosphate_before_injectafer >= 0.63,
  post_iron_low_phosphate_in21 = !is.na(date_lowest_phosphate_after) &
    date_lowest_phosphate_after >= date_first_administration &
    date_lowest_phosphate_after <= date_first_administration + 21 &
    !is.na(lowest_phosphate_after_injectafer) &
    lowest_phosphate_after_injectafer < 0.63,
  incident_hypophosphatemia = if_else(no_preexisting_hypophosphatemia,
    post_iron_low_phosphate_in21,NA))

#Table in Word
n_total <- nrow(cohort3)

n_at_risk <- sum(!is.na(cohort3$incident_hypophosphatemia))

n_incident <- sum(cohort3$incident_hypophosphatemia %in% TRUE,na.rm = TRUE)

n_incident_percentage <- if (n_at_risk > 0) {
  sprintf("%d (%.1f%%)",n_incident,100 * n_incident / n_at_risk)
} else {"Not estimable"}

#Make table
rq8_table <- tibble(
  Characteristic = c("Total alerts in Cohort 3",
    "Alerts included in incidence analysis",
    "Incident hypophosphatemia within 21 days"),`N (%)` = c(
    as.character(n_total),as.character(n_at_risk),n_incident_percentage))

#Export to Word
ft_rq8 <- flextable(rq8_table) %>%
  set_header_labels(Characteristic = "",`N (%)` = "N (%)") %>%
  autofit() %>%
  bold(part = "all", bold = FALSE)

save_as_docx(ft_rq8,path = file.path(output_dir, "RQ8_results.docx"))

################################################
#RQ9 - TREATMENT HYPOPHOSPHATEMIA AFTER IV-IRON#
################################################
post_iron_hypophos <- cohort3 %>%
  filter(incident_hypophosphatemia == TRUE)

n_incident_hypophosphatemia <- nrow(post_iron_hypophos)

n_treatment_known <- sum(
  !is.na(post_iron_hypophos$treatment_hypophosphatemia))

n_treated <- sum(
  post_iron_hypophos$treatment_hypophosphatemia == "Yes",na.rm = TRUE)

n_treated_percentage <- if (n_treatment_known > 0) {
  sprintf("%d (%.1f%%)",n_treated,100 * n_treated / n_treatment_known)
} else {"Not estimable"}

#Make table
rq9_table <- tibble(Characteristic = c("Alerts with incident hypophosphatemia",
    "Alerts receiving treatment for hypophosphatemia"),`N (%)` = c(
    as.character(n_incident_hypophosphatemia),n_treated_percentage))

#Export to Word
ft_rq9 <- flextable(rq9_table) %>%
  set_header_labels(Characteristic = "",`N (%)` = "N (%)") %>%
  autofit() %>%
  bold(part = "all", bold = FALSE)

save_as_docx(ft_rq9,path = file.path(output_dir, "RQ9_results.docx"))

########################################################
#RQ10 - GLYCOPHOS, ORAL PHOSPHATE, EFFERVESCENT TABLETS#
########################################################
#Hypophosphatemia in cohort 3
hypophos_alerts <- cohort3 %>%
  filter(tolower(trimws(as.character(hypophosphatemia))) == "yes")

n_hypophos_alerts <- nrow(hypophos_alerts)

#Proportion treated for hypophosphatemia
treated_hypophos_alerts <- hypophos_alerts %>%
  filter(tolower(trimws(as.character(treatment_hypophosphatemia))) == "yes")

n_treated_hypophos <- nrow(treated_hypophos_alerts)

#Type medication
medication_categories <- c(
  "Glycophos",
  "Oral phosphate",
  "Effervescent tablets")

medication_counts <- treated_hypophos_alerts %>%
  mutate(phosphate_medication = trimws(as.character(phosphate_medication))) %>%
  count(phosphate_medication, name = "n")

#Make table
rq10_table <- tibble(Characteristic = c(
    "Alerts with hypophosphatemia",
    "Alerts with hypophosphatemia receiving treatment",
    "Type of treatment",
    "Glycophos",
    "Oral phosphate",
    "Effervescent tablets"),`N (%)` = c(
    as.character(n_hypophos_alerts),as.character(n_treated_hypophos),"",
    rq10_medication_table$`N (%)`))

#Export to Word
ft_rq10 <- flextable(rq10_table) %>%
  set_header_labels(Characteristic = "",`N (%)` = "N (%)") %>%
  autofit() %>%
  bold(part = "all", bold = FALSE)

save_as_docx(ft_rq10,path = file.path(output_dir, "RQ10_results.docx"))

#Check results
cat("Total alerts in Cohort 3:", nrow(cohort3), "\n")
cat("Alerts with hypophosphatemia:", n_hypophos_alerts, "\n")
cat("Alerts with hypophosphatemia receiving treatment:",
    n_treated_hypophos, "\n")

cat("\nMedication distribution:\n")
print(medication_counts)

cat("\nFinal table:\n")
print(rq10_table)

#####################################################
#RQ11 - RBC-TRANSFUSION WITHIN 42 DAYS AFTER IV-iRON#
#####################################################
#RBC transfusion within 42 days after IV-iron
cohort3 <- cohort3 %>%
  mutate(
    rbc_within42_after_iron = in_window(date_of_rbc_after_injectafer,
      date_first_administration,42))

#Calculations
n_total_alerts <- nrow(cohort3)

n_rbc_after_iron <- sum(cohort3$rbc_within42_after_iron == TRUE,na.rm = TRUE)

n_no_rbc_after_iron <- sum(cohort3$rbc_within42_after_iron == FALSE,
  na.rm = TRUE)

rbc_percentage <- sprintf("%d (%.1f%%)",n_rbc_after_iron,
  100 * n_rbc_after_iron / n_total_alerts)

no_rbc_percentage <- sprintf("%d (%.1f%%)",n_no_rbc_after_iron,
  100 * n_no_rbc_after_iron / n_total_alerts)

#Make table
rq11_table <- tibble(Characteristic = c(
    "Total alerts in Cohort 3",
    "Alerts receiving RBC transfusion within 42 days after IV iron",
    "Alerts not receiving RBC transfusion within 42 days after IV iron"),
  `N (%)` = c(as.character(n_total_alerts),rbc_percentage,no_rbc_percentage))

#Export to Word
ft_rq11 <- flextable(rq11_table) %>%
  set_header_labels(Characteristic = "",`N (%)` = "N (%)") %>%
  autofit() %>%
  bold(part = "all", bold = FALSE)

save_as_docx(ft_rq11,path = file.path(output_dir, "RQ11_results.docx"))

#Patient-level overview from alerts that receive RBC-transfusion
rbc_after_iron_patient_level <- cohort3 %>%
  filter(rbc_within42_after_iron == TRUE) %>%
  select(alert_id,study_id,date_first_administration,
    date_of_rbc_after_injectafer,hb_at_transfusion_after_g_dl,
    dose_rbc_after_injectafer,times_rbc_after)

#Export patient-level overview to CSV
write.csv(rbc_after_iron_patient_level,
  file.path(output_dir, "RQ11_RBC_patient_level.csv"),row.names = FALSE)