library(tidyverse)
library(gtsummary)

# Load all data
dat <- readRDS("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/demo_dat.rds")

files <- list.files("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/", pattern = "\\.rds$", full.names = TRUE)

for (f in files) {
  obj_name <- tools::file_path_sans_ext(basename(f))
  assign(obj_name, readRDS(f), envir = .GlobalEnv)
}

# Create Table 1
tbl_1 <- dat |>
  select(
    AGE, Sex, Weight_kgs, APACHE2, APACHE3, TotalISS,
    CFS, ICUAdmissionSource, broad_dx,
    mv_received, mv_duration_days,
    icu_los_days, hospital_los_days, hosp_outcome) |>
  tbl_summary(
    missing = "no",
    by = mv_received,
    label = list(
      AGE                = "Age (Years)",
      Sex                = "Sex",
      Weight_kgs         = "Weight (kg)",
      APACHE2            = "APACHE II Score",
      APACHE3            = "APACHE III Score",
      TotalISS           = "Injury Severity Score (ISS)",
      CFS                = "Clinical Frailty Score",
      ICUAdmissionSource = "Admission Source",
      broad_dx           = "Admission Diagnosis",
      mv_duration_days   = "MV Duration (Days)",
      icu_los_days       = "ICU Length of Stay (Days)",
      hospital_los_days  = "Hospital Length of Stay (Days)",
      hosp_outcome       = "Hospital Outcome"),
    statistic = list(
      AGE               ~ "{median} ({p25}–{p75})",
      Weight_kgs        ~ "{median} ({p25}–{p75})",
      APACHE2           ~ "{median} ({p25}–{p75})",
      APACHE3           ~ "{median} ({p25}–{p75})",
      TotalISS          ~ "{median} ({p25}–{p75})",
      mv_duration_days  ~ "{median} ({p25}–{p75})",
      icu_los_days      ~ "{median} ({p25}–{p75})",
      hospital_los_days ~ "{median} ({p25}–{p75})")) |>
  bold_labels() |>
  italicize_levels() |> 
  modify_spanning_header(starts_with("stat_") ~ "**Mechanical Ventilation**") |> 
  add_overall() |> 
  bold_labels() |> 
  italicize_levels()

