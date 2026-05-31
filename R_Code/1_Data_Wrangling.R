# Data Wrangling
library(tidyverse)

source("R_Code/Functions.R")

# Import Data
data_deid <- readxl::read_excel("Data/Metavision_data_FOR_TRAUMA_SUBSET_DE-ID.xlsx") |>
  select(-MV_Duration_Minutes, -MV_Duration_Hours) |> 
  rename("AGE" = "AgeOnICUAdmission")

data_id <- readxl::read_excel("Data/Metavision_opiate_prescr_TRAUMA_SUBSET_DE-ID.xlsx", 
                              sheet = "Patients")

q_script <- readxl::read_excel("Data/QScript_data_TRAUMA_SUBSET_DE-ID.xlsx") |> 
  mutate(
    DispDate...3 = as.Date(
      as.numeric(if_else(DispDate...3 == "-", NA_character_, DispDate...3)),
      origin = "1899-12-30"),
    across(starts_with("DispDate") & !DispDate...3, as.Date))

ANZICS_APD <- readRDS("~/Documents/Research/Projects/Current Projects/ANZICS APD/APD ARF Study/Data/ANZICS_APD.rds") |>
  filter(JurisdictionName == "QLD", IcuAdmitYYYY %in% c(2022, 2023), `﻿DSITEID` == 53) |>
  rename(APACHE2 = Apache2Score, APACHE3 = Apache3Score) |> 
  mutate(Sex = case_when(
    SEX == "M" ~ "Male",
    SEX == "F" ~ "Female")) 

dat_cpot_rass <- readxl::read_excel("Data/Metavision_opiate_prescr_TRAUMA_SUBSET_DE-ID.xlsx", sheet = "Daily_CPOT_RASS")
dat_iv_opioid <- readxl::read_excel("Data/Metavision_opiate_prescr_TRAUMA_SUBSET_DE-ID.xlsx", sheet = "Morph_Fent_Hydromorph")
dat_po_opioid <- readxl::read_excel("Data/Metavision_opiate_prescr_TRAUMA_SUBSET_DE-ID.xlsx", sheet = "EnteralOpioids")
dat_adjuvant <- readxl::read_excel("Data/Metavision_opiate_prescr_TRAUMA_SUBSET_DE-ID.xlsx", sheet = "AdjuvantandKetamine")
dat_sed <- readxl::read_excel("Data/Metavision_opiate_prescr_TRAUMA_SUBSET_DE-ID.xlsx", sheet = "Sedation")

dat <- left_join(q_script, data_deid, by = "Study_ID") |> 
  dplyr::relocate(AGE:MV_EndTime, .after = Study_ID)

parse_mixed_date <- function(x) {
  x <- if_else(x %in% c("NULL", "-", ""), NA_character_, x)
  result <- suppressWarnings(dmy(x))
  # Where dmy failed, try Excel serial number
  is_serial <- is.na(result) & !is.na(x)
  result[is_serial] <- as.Date(as.numeric(x[is_serial]), origin = "1899-12-30")
  result
}

# Helper: convert Excel decimal day fraction (character) to hms
parse_excel_time <- function(x) {
  x <- if_else(x %in% c("NULL", "-", ""), NA_character_, x)
  secs <- round(as.numeric(x) * 86400)
  hms::as_hms(secs)
}

dat <- dat |>
  mutate(
    # Fix date columns
    HospitalAdmissionDate = parse_mixed_date(HospitalAdmissionDate),
    ICUAdmissionDate      = parse_mixed_date(ICUAdmissionDate),
    HospitalDischargeDate = parse_mixed_date(HospitalDischargeDate),
    MV_StartDate          = parse_mixed_date(MV_StartDate),
    MV_EndDate            = parse_mixed_date(MV_EndDate),
    # Fix time columns stored as dttm with 1899-12-31 base
    HospitalAdmissionTime = hms::as_hms(HospitalAdmissionTime),
    ICUAdmissionTime      = hms::as_hms(ICUAdmissionTime),
    HospitalDischargeTime = hms::as_hms(HospitalDischargeTime),
    # Fix time columns stored as Excel decimal day fractions
    MV_StartTime          = parse_excel_time(MV_StartTime),
    MV_EndTime            = parse_excel_time(MV_EndTime)
  )

# Helper: swap month and day only where day <= 12 (ambiguous dates that were mis-parsed)
swap_month_day <- function(date) {
  d <- day(date)
  m <- month(date)
  y <- year(date)
  if_else(
    d <= 12,
    make_date(y, d, m),  # swap: old day becomes new month, old month becomes new day
    date
  )
}

dat <- dat |>
  dplyr::mutate(dplyr::across(
    c(HospitalAdmissionDate, ICUAdmissionDate, HospitalDischargeDate, MV_StartDate, MV_EndDate),
    swap_month_day
  ))

# Combine ICU admission date + time into a single datetime for ANZICS APD linkage
dat <- dat |>
  mutate(ICU_AD_DTM = as.POSIXct(ICUAdmissionDate) + as.numeric(ICUAdmissionTime)) |>
  relocate(ICU_AD_DTM, .after = ICUAdmissionTime)

# Calculate MV duration from parsed start/end datetimes
dat <- dat |>
  mutate(
    MV_Duration_Minutes = round(as.numeric(difftime(
      as.POSIXct(MV_EndDate)   + as.numeric(MV_EndTime),
      as.POSIXct(MV_StartDate) + as.numeric(MV_StartTime),
      units = "mins")), 1),
    MV_Duration_Hours = round(as.numeric(difftime(
      as.POSIXct(MV_EndDate)   + as.numeric(MV_EndTime),
      as.POSIXct(MV_StartDate) + as.numeric(MV_StartTime),
      units = "hours")), 1),
    MV_Duration_Days = round(as.numeric(difftime(
      as.POSIXct(MV_EndDate)   + as.numeric(MV_EndTime),
      as.POSIXct(MV_StartDate) + as.numeric(MV_StartTime),
      units = "days")), 1)) |>
  relocate(MV_Duration_Minutes, MV_Duration_Hours, MV_Duration_Days, .after = MV_EndTime)

# Replace "NULL" strings with NA across all character columns
dat <- dat |>
  mutate(across(where(is.character), \(x) if_else(x == "NULL", NA_character_, x)))

# Add DaysPostDisch (days after hospital discharge) column next to each DispDate
disp_cols <- dat |> select(starts_with("DispDate")) |> names()

for (col in disp_cols) {
  suffix <- stringr::str_extract(col, "\\d+$")
  new_col <- paste0("DaysPostDisch...", suffix)
  dat <- dat |>
    mutate(!!new_col := as.numeric(!!sym(col) - HospitalDischargeDate)) |>
    relocate(all_of(new_col), .after = all_of(col))
}

# Rename all block columns to share a sequential suffix (_1, _2, ...)
col_names      <- names(dat)
disp_positions <- which(str_starts(col_names, "DispDate\\.\\.\\."))
rename_map     <- c()

for (i in seq_along(disp_positions)) {
  start      <- disp_positions[i]
  end        <- if (i < length(disp_positions)) disp_positions[i + 1] - 1 else length(col_names)
  block_cols <- col_names[start:end]
  new_names  <- str_replace(block_cols, "\\.\\.\\.\\d+$", paste0("_", i))
  rename_map <- c(rename_map, setNames(block_cols, new_names))
}

dat <- dat |> rename(all_of(rename_map))

# Join with APD
dat <- left_join(dat, ANZICS_APD, by = c("ICU_AD_DTM", "AGE", "Sex")) |>
  select(-APACHE2.x, -AP3_SUBCODE.y, -APACHE3.y, -ECMO_IND.x, -ECMO_IND.y) |>
  rename(APACHE2 = APACHE2.y, AP3_SUBCODE = AP3_SUBCODE.x, APACHE3 = APACHE3.x)

# Rename ICU Admmission and Discharge Datetimes
dat <- dat |> 
  rename("ICUAdmissionDatetime" = "ICU_AD_DTM") |> 
  mutate(ICUDischargeDatetime = as.POSIXct(ICU_DS_DTM)) |> 
  relocate(ICUDischargeDatetime, .after = ICUAdmissionDatetime)

# Rename Admission Source
dat <- dat |> 
  mutate(ICUAdmissionSource = case_when(
    ICUAdmissionSource == "DEM" ~ "Emergency Dept",
    ICUAdmissionSource == "OT" ~ "Operating Theatre",
    ICUAdmissionSource == "Other hospital ICU" ~ "Other Hospital ICU",
    TRUE ~ ICUAdmissionSource)) |>
  mutate(ICUAdmissionSource = factor(ICUAdmissionSource, levels = c("Emergency Dept", "Operating Theatre", "Ward", "Other Hospital", "Other Hospital ICU")))

# Convert Clinical Frailty Score (CFS) to Categorical
dat <- dat |>
  mutate(CFS = case_when(
    (ClinicalFrailtyScore == "1"|ClinicalFrailtyScore == "2"|ClinicalFrailtyScore == "3") ~ "Fit/Well",
    (ClinicalFrailtyScore == "4"|ClinicalFrailtyScore == "5") ~ "Mild",
    (ClinicalFrailtyScore == "6"|ClinicalFrailtyScore == "7"|ClinicalFrailtyScore == "8")  ~ "Moderate/Severe")) |> 
  mutate(CFS = factor(CFS, levels = c("Fit/Well", "Mild", "Moderate/Severe")))

# Recategorise Hospital Outcome
dat <- dat |> 
  mutate(hosp_outcome = case_when(
    HospitalOutcome == "Hospital in the home" ~ "Hospital in the Home",
    HospitalOutcome == "Transferred to Mental health" ~ "Transferred to Mental Health",
    HospitalOutcome == "Transferred to Nursing home/Chronic care/Palliative care" ~ "Transferred to Higher Level Care",
    HospitalOutcome == "Transferred to other acute hospital" ~ "Transferred to Other Acute Hospital",
    HospitalOutcome == "Transferred to other hospital - ICU" ~ "Transferred to Other Hospital - ICU",
    TRUE ~ HospitalOutcome)) |> 
  mutate(hosp_outcome = factor(hosp_outcome, levels = c("Home", "Hospital in the Home", "Transferred to Rehabilitation", "Transferred to Mental Health", "Transferred to Other Acute Hospital", "Transferred to Other Hospital - ICU", "Transferred to Higher Level Care", "Died")))

# Derive broad admission diagnosis from AP3DIAG_TextValue
dat <- dat |>
  mutate(broad_dx = case_when(
    # CNS Trauma — head/brain/intracranial injury only (incl. face as anatomically adjacent)
    AP3DIAG_TextValue %in% c(
      "Head (CNS) only trauma",
      "Head (CNS) only trauma, surgery for",
      "Head/face trauma",
      "Head/face trauma, surgery for",
      "Haematoma, extradural, surgery for",
      "Haematoma, subdural, surgery for"
    ) ~ "CNS Trauma",
    # Thoracic Trauma — chest/thorax only
    AP3DIAG_TextValue %in% c(
      "Chest/thorax trauma",
      "Chest/thorax only trauma, surgery for"
    ) ~ "Thoracic Trauma",
    # Abdominopelvic Trauma — abdomen/pelvis only
    AP3DIAG_TextValue %in% c(
      "Abdomen only trauma, surgery for",
      "Abdomen/pelvis trauma",
      "Abdomen/pelvis trauma, surgery for",
      "Pelvis/hip trauma, surgery for"
    ) ~ "Abdominopelvic Trauma",
    # Spinal Trauma — spinal cord only
    AP3DIAG_TextValue %in% c(
      "Spinal cord only trauma, surgery for",
      "Fusion-spinal/Harrington rods",
      "Spinal cord surgery, other"
    ) ~ "Spinal Trauma",
    # Extremity Trauma — extremity only
    AP3DIAG_TextValue %in% c(
      "Extremity only trauma",
      "Extremity only trauma, surgery for",
      "Orthopedic surgery, other"
    ) ~ "Extremity Trauma",
    # Burns
    AP3DIAG_TextValue %in% c(
      "Burns",
      "Grafting skin (all)"
    ) ~ "Burns",
    # Multitrauma — two or more body regions
    AP3DIAG_TextValue %in% c(
      "Head/multiple trauma",
      "Head/multiple trauma, surgery for",
      "Chest/abdomen trauma",
      "Chest/abdomen trauma, surgery for",
      "Chest/multiple trauma",
      "Head/extremity trauma",
      "Head/extremity trauma, surgery for",
      "Chest/extremity trauma",
      "Chest/extremity trauma, surgery for",
      "Chest/face trauma",
      "Chest/pelvis trauma",
      "Head/chest trauma",
      "Head/chest trauma, surgery for",
      "Head/spinal trauma",
      "Spinal/extremity trauma",
      "Abdomen/multiple trauma",
      "Abdomen/multiple trauma, surgery for",
      "Chest/spinal trauma",
      "Chest/spinal trauma, surgery for",
      "Extremity/face trauma",
      "Extremity/multiple trauma",
      "Extremity/multiple trauma, surgery for",
      "Abdomen/extremity trauma, surgery for",
      "Pelvis/multiple trauma",
      "Pelvis/spinal trauma, surgery for"
    ) ~ "Multitrauma",
    # Everything else
    TRUE ~ "Other"
  ),
  broad_dx = factor(broad_dx, levels = c(
    "CNS Trauma", "Thoracic Trauma", "Abdominopelvic Trauma",
    "Spinal Trauma", "Extremity Trauma", "Burns", "Multitrauma", "Other"
  )))

# Derive other summary columns used in tbl_1
dat <- dat |>
  mutate(
    mv_received      = factor(if_else(!is.na(MV_StartDate), "Yes", "No"), levels = c("Yes", "No")),
    mv_duration_days = MV_Duration_Days,
    hospital_los_days = as.numeric(HospitalDischargeDate - HospitalAdmissionDate),
    icu_los_days = as.numeric(difftime(
      as.POSIXct(substr(ICUDischargeDatetime, 1, 19), format = "%Y-%m-%d %H:%M:%S"),
      ICUAdmissionDatetime, units = "days")))

# Build monthly ordinal composite outcome (censored at 12 months)
# Levels: Home/Other facility/Higher level care x opioid/no opioid, + Died
# Transition rules: Other facility → Home from month 2; Higher level care → Home from month 3
outcome_levels <- c(
  "Home, no opioid",
  "Home, opioid",
  "Other facility, no opioid",
  "Other facility, opioid",
  "Higher level care, no opioid",
  "Higher level care, opioid",
  "Died"
)

dat <- dat |>
  mutate(
    .discharge_loc = case_when(
      HospitalOutcome %in% c("Home", "Hospital in the home") ~ "Home",
      HospitalOutcome %in% c("Transferred to Rehabilitation",
                             "Transferred to Mental health",
                             "Transferred to other acute hospital") ~ "Other facility",
      HospitalOutcome == "Died" ~ "Died"),
    .death_date = as.Date(if_else(NDI_NHI_DeathDate %in% c("NULL", ""), NA_character_, substr(NDI_NHI_DeathDate, 1, 10))))

disp_mat <- dat |>
  select(starts_with("DispDate_")) |>
  mutate(across(everything(), as.numeric)) |>
  as.matrix()

for (m in 1:12) {
  window_start <- as.numeric(dat$HospitalDischargeDate %m+% months(m - 1))
  window_end   <- as.numeric(dat$HospitalDischargeDate %m+% months(m))
  
  died <- dat$.discharge_loc == "Died" |
    (!is.na(dat$.death_date) & as.numeric(dat$.death_date) < window_end)
  
  location <- case_when(
    dat$.discharge_loc == "Home"              ~ "Home",
    dat$.discharge_loc == "Other facility"    &  m == 1 ~ "Other facility",
    dat$.discharge_loc == "Other facility"    &  m >= 2 ~ "Home",
    dat$.discharge_loc == "Higher level care" &  m <= 2 ~ "Higher level care",
    dat$.discharge_loc == "Higher level care" &  m >= 3 ~ "Home")
  
  has_opioid <- rowSums(
    (disp_mat >= window_start) & (disp_mat < window_end),
    na.rm = TRUE) > 0
  
  dat[[paste0("outcome_m", m)]] <- factor(
    case_when(
      died ~ "Died",
      location == "Higher level care" & has_opioid  ~ "Higher level care, opioid",
      location == "Higher level care" & !has_opioid ~ "Higher level care, no opioid",
      location == "Other facility" & has_opioid  ~ "Other facility, opioid",
      location == "Other facility" & !has_opioid ~ "Other facility, no opioid",
      location == "Home" & has_opioid  ~ "Home, opioid",
      location == "Home"  & !has_opioid ~ "Home, no opioid"),
    levels  = outcome_levels,
    ordered = TRUE)
}

dat <- dat |> select(-.discharge_loc, -.death_date)

# Add Study_ID to ICU exposure dataframes using data_id as the PatientID → Study_ID lookup.
id_lookup <- data_id |> select(Study_ID, PatientID)

# dat dataframe
dat <- dat |> 
  rename("patient_id" = "Study_ID")

# dat_cpot_rass: identifier is `Patient ID`
dat_cpot_rass <- dat_cpot_rass |>
  left_join(id_lookup, by = "PatientID") |>
  relocate(Study_ID, .before = 1) |> 
  rename("patient_id" = "Study_ID")

# dat_iv_opioid, dat_po_opioid, dat_adjuvant: identifier is `patientid`
dat_iv_opioid <- dat_iv_opioid |>
  left_join(id_lookup, by = "PatientID") |>
  relocate(Study_ID, .before = 1) |> 
  rename("patient_id" = "Study_ID")

dat_po_opioid <- dat_po_opioid |>
  left_join(id_lookup, by = "PatientID") |>
  relocate(Study_ID, .before = 1) |> 
  rename("patient_id" = "Study_ID")

dat_adjuvant <- dat_adjuvant |>
  left_join(id_lookup, by = "PatientID") |>
  relocate(Study_ID, .before = 1) |> 
  rename("patient_id" = "Study_ID")

dat_sed <- dat_sed |> 
  rename("patient_id" = "Study_ID")

# Filter all exposure dataframes to study patients only
# Note: distinct patient counts < 155 reflect that not all patients received each exposure type
study_ids <- dat$patient_id

dat_cpot_rass <- dat_cpot_rass |> filter(patient_id %in% study_ids)
dat_iv_opioid <- dat_iv_opioid |> filter(patient_id %in% study_ids)
dat_po_opioid <- dat_po_opioid |> filter(patient_id %in% study_ids)
dat_adjuvant <- dat_adjuvant |> filter(patient_id %in% study_ids)
dat_sed <- dat_sed |> filter(patient_id %in% study_ids)

# ── Shared demo links ──────────────────────────────────────────────────────────

demo_link <- dat |> 
  mutate(
    MV_StartDatetime = as.POSIXct(ymd(MV_StartDate)) + as.numeric(MV_StartTime),
    MV_EndDatetime   = as.POSIXct(ymd(MV_EndDate))   + as.numeric(MV_EndTime),
    mech_vent = if_else(is.na(MV_StartDate), 0, 1))|> 
  select(patient_id,
         ICUAdmissionDatetime,
         ICUDischargeDatetime,
         MV_StartDatetime,
         MV_EndDatetime,
         mech_vent,
         admission_dx = broad_dx,
         weight = Weight_kgs)

# Expand ventilated patients to one row per vent calendar day
mv_ventday <- dat |>
  mutate(
    MV_StartDate = as.POSIXct(MV_StartDate),
    MV_EndDate   = as.POSIXct(MV_EndDate)) |>
  filter(!is.na(MV_StartDate) & !is.na(MV_EndDate) & MV_EndDate >= MV_StartDate) |>
  rowwise() |>
  mutate(cal_dates = list(seq(as.Date(MV_StartDate), as.Date(MV_EndDate), by = "day"))) |>
  unnest(cal_dates) |>
  ungroup() |>
  mutate(vent_day = as.integer(difftime(cal_dates, as.Date(MV_StartDate), units = "days")) + 1L)

# Expand all ICU patients to one row per ICU calendar day
# Note: compare as dates (not datetimes) to avoid false negatives from timezone mismatches
# between ICUAdmissionDatetime (UTC-tagged) and ICUDischargeDatetime (local/untagged).
# Patients with missing ICUDischargeDatetime are assigned a single-day stay.
ICU_days <- dat |>
  filter(!is.na(ICUAdmissionDatetime)) |>
  mutate(
    adm_date = as.Date(ICUAdmissionDatetime),
    dis_date = coalesce(as.Date(ICUDischargeDatetime), adm_date)
  ) |>
  filter(dis_date >= adm_date) |>
  rowwise() |>
  mutate(cal_dates = list(seq(adm_date, dis_date, by = "day"))) |>
  unnest(cal_dates) |>
  ungroup() |>
  mutate(icu_day = as.integer(difftime(cal_dates, adm_date, units = "days")) + 1L) |>
  select(-adm_date, -dis_date)

# Patient counts per day across all three scenarios (ventilated / non-ventilated / overall ICU)
patient_counts_overall <- patient_counts(dat, ICU_days = ICU_days, vent_days = mv_ventday)

patient_counts_mv <- patient_counts(dat, vent_days = mv_ventday) |> 
  rename(vent_day = day)

# Ventilated patient counts by admission diagnosis (used for downstream joins in analysis scripts)
# Filtered to ventilated scenario; columns renamed to match expected join keys (admission_dx, vent_day)
patient_counts_adm <- patient_counts(dat, vent_days = mv_ventday, group_var = "broad_dx") |>
  filter(scenario == "ventilated") |>
  rename(admission_dx = broad_dx, vent_day = day, vent_day_label = day_label) |>
  select(-scenario)

n_patients_df <- patient_counts_mv |>
  distinct(vent_day, n_patients)

# Prepare n_patients data for faceted version
n_patients_df_adm <- patient_counts_adm |>
  distinct(admission_dx, vent_day, n_patients)

# Prepare "N =" label for each facet
n_label_df_adm <- patient_counts_adm |>
  distinct(admission_dx) |>
  mutate(x = 0)

# Pain & RASS Data
dat_cpot_rass <- dat_cpot_rass |> 
  rename(assess_tool = `Assessment Tool`,
         score = Score) |> 
  mutate(Time = format(Time, "%H:%M"),
         datetime = lubridate::ymd_hm(paste(as.Date(Date), Time))) |> 
  select(patient_id, datetime,  assess_tool, score) |> 
  left_join(demo_link, by = "patient_id") |> 
  mutate(vent_day = as.numeric(as.Date(datetime) - as.Date(MV_StartDatetime)) + 1,
         icu_day = as.numeric(as.Date(datetime) - as.Date(ICUAdmissionDatetime)) + 1)

dat_pain <- dat_cpot_rass |> 
  filter(assess_tool == "CPOT", vent_day>0, vent_day<21)

dat_rass <- dat_cpot_rass |> 
  filter(assess_tool == "RASS", vent_day>0, vent_day<21)

# Opioid Data- Link dataframes
dat_iv_opioid <- dat_iv_opioid |> 
  left_join(demo_link, by = "patient_id") |> 
  mutate(vent_day = as.numeric(as.Date(H_StartTime) - as.Date(MV_StartDatetime)) + 1,
         icu_day = as.numeric(as.Date(H_StartTime) - as.Date(ICUAdmissionDatetime)) + 1,
         delivery = case_when(
           TimeUnit == "hour" ~ "Infusion",
           TimeUnit == "Dose" ~ "Bolus"),
         opioid = case_when(
           ParName == "FentaNYL inj" ~ "Fentanyl",
           ParName == "Morphine inj" ~ "Morphine")) |> 
  filter(!is.na(vent_day), vent_day>0, vent_day<21, H_StartTime <= MV_EndDatetime) |> 
  select(patient_id, admission_dx, datetime = H_StartTime, icu_day, vent_day, weight, opioid, delivery, rate_dose = Dose_or_Rate_Verbose, dose = AmountAdminstered) |> 
  arrange(patient_id, datetime)

# Sedative Data
dat_sed <- dat_sed |>
  left_join(demo_link, by = "patient_id") |>
  mutate(vent_day = as.numeric(as.Date(H_StartTime) - as.Date(MV_StartDatetime)) + 1,
         icu_day = as.numeric(as.Date(H_StartTime) - as.Date(ICUAdmissionDatetime)) + 1,
         delivery = case_when(
           TimeUnit == "hour" ~ "Infusion",
           TimeUnit == "Dose" ~ "Bolus"),
         sedative = case_when(
           ParName == "PropOFol inj"         ~ "Propofol",
           ParName == "MIDazolam inj"        ~ "Midazolam",
           ParName == "DexMEDetomidine inj"  ~ "Dexmedetomidine")) |>
  filter(!is.na(vent_day), vent_day > 0, vent_day < 21, H_StartTime <= MV_EndDatetime) |>
  select(patient_id, admission_dx, datetime = H_StartTime, icu_day, vent_day, weight,
         sedative, delivery, rate_dose = Dose_or_Rate_Verbose, dose = AmountAdminstered) |>
  arrange(patient_id, datetime)

# Adjuvant Analgesia Data
dat_adjuvant <- dat_adjuvant |>
  left_join(demo_link, by = "patient_id") |>
  mutate(vent_day = as.numeric(as.Date(H_StartTime) - as.Date(MV_StartDatetime)) + 1,
         icu_day = as.numeric(as.Date(H_StartTime) - as.Date(ICUAdmissionDatetime)) + 1,
         delivery = case_when(
           TimeUnit == "hour" ~ "Infusion",
           TimeUnit == "Dose" ~ "Bolus"),
         adjuvant = case_when(
           ParName %in% c("Paracetamol inj", "Paracetamol Tab") ~ "Paracetamol",
           ParName %in% c("Ibuprofen Tab", "Celecoxib Capsules", "Parecoxib inj") ~ "NSAIDs",
           ParName == "Ketamine inj" ~ "Ketamine",
           ParName == "PreGABalin Cap" ~ "Gabapentinoids"),
         drug_label = case_when(
           ParName == "Paracetamol inj" ~ "IV Paracetamol",
           ParName == "Paracetamol Tab" ~ "Oral Paracetamol",
           ParName == "Ibuprofen Tab" ~ "Ibuprofen",
           ParName == "Celecoxib Capsules" ~ "Celecoxib",
           ParName == "Parecoxib inj" ~ "Parecoxib",
           ParName == "Ketamine inj" ~ "Ketamine",
           ParName == "PreGABalin Cap" ~ "Pregabalin")) |> 
  filter(!is.na(vent_day), vent_day>0, vent_day<21, H_StartTime <= MV_EndDatetime) |> 
  select(patient_id, admission_dx, datetime = H_StartTime, icu_day, vent_day, weight, adjuvant, drug_label, delivery, rate_dose = Dose_or_Rate_Verbose, dose = AmountAdminstered) |> 
  arrange(patient_id, datetime)

saveRDS(dat, file = "Data_Cleaned/demo_dat.rds")
saveRDS(dat_adjuvant, file = "Data_Cleaned/dat_adjuvant.rds")
saveRDS(dat_cpot_rass, file = "Data_Cleaned/dat_cpot_rass.rds")
saveRDS(dat_iv_opioid, file = "Data_Cleaned/dat_iv_opioid.rds")
saveRDS(dat_sed, file = "Data_Cleaned/dat_sed.rds")
saveRDS(patient_counts_mv, file = "Data_Cleaned/patient_counts_mv.rds")
saveRDS(mv_ventday, file = "Data_Cleaned/mv_ventday.rds")
saveRDS(patient_counts_adm, file = "Data_Cleaned/patient_counts_adm.rds")
saveRDS(demo_link, file = "Data_Cleaned/demo_link.rds")
saveRDS(dat_pain, file = "Data_Cleaned/dat_pain.rds")
saveRDS(dat_rass, file = "Data_Cleaned/dat_rass.rds")
saveRDS(n_patients_df, file = "Data_Cleaned/n_patients_df.rds")
saveRDS(n_patients_df_adm, file = "Data_Cleaned/n_patients_df_adm.rds")
saveRDS(n_label_df_adm, file = "Data_Cleaned/n_label_df_adm.rds")