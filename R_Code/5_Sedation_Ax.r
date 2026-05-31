library(tidyverse)

source("R_Code/Functions.R")

# Load Data
dat_rass <- readRDS("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/dat_rass.rds")

# Create time in RASS level
dat_rass <- bind_rows(dat_rass,
                     dat_rass |>
                   group_by(patient_id) |> 
                   summarise(
                     from_date = lubridate::ceiling_date(min(datetime, na.rm = TRUE), "day"),
                     to_date = lubridate::floor_date(max(datetime, na.rm = TRUE), "day"),
                     MV_StartDatetime = first(MV_StartDatetime),
                     .groups = "drop") |> 
                   filter(from_date <= to_date) |> 
                   rowwise() |> 
                   reframe(
                     patient_id = patient_id,
                     datetime = seq.POSIXt(from = from_date, to = to_date, by = "1 day"))) |> 
  arrange(patient_id, datetime) |> 
  group_by(patient_id) |> 
  fill(admission_dx, .direction = "downup") |> 
  fill(c(assess_tool, score, weight), .direction = "down") |> 
  fill(c(vent_day, icu_day), .direction = "up") |>
  ungroup() |> 
  group_by(patient_id) |> 
  mutate(
    next_time = lead(datetime),
    time_diff_hours = round(as.numeric(difftime(next_time, datetime, units = "hours")), 2)) |> 
  ungroup() |> 
  mutate(sed_cat = case_when(
    (score == 0) ~ "Awake",
    (score %in% c(1,2,3,4)) ~ "Agitated",
    (score %in% c(-4, -5)) ~ "Unrousable",
    (score %in% c(-1, -2, -3)) ~ "Sedated")) |> 
  mutate(sed_cat = factor(sed_cat, levels = c("Agitated", "Awake", "Sedated", "Unrousable"))) |> 
  filter(!is.na(time_diff_hours), time_diff_hours != 0, !is.na(vent_day), vent_day> 0, vent_day < 21)

# Number of Sedation Assessments Over Time
sed_assess_num <- dat_rass |> 
  group_by(patient_id, vent_day) |> 
  summarise(n_sed_ax = n(), .groups = "drop") |> 
  group_by(vent_day) |> 
  summarise(
    mean_sed_ax = mean(n_sed_ax),
    median_sed_ax = median(n_sed_ax))

# Create Sedation Metrics
# Create Time in Each Sedation Category
dat_rass <- dat_rass |> 
  mutate(sed_awake = ifelse(sed_cat == "Awake", time_diff_hours, 0),
         sed_sed = ifelse(sed_cat == "Sedated", time_diff_hours, 0),
         sed_unrous = ifelse(sed_cat == "Unrousable", time_diff_hours, 0),
         sed_agit = ifelse(sed_cat == "Agitated", time_diff_hours, 0))

# Create summary for stacked bar chart
sed_mean_overall <- dat_rass |> 
  filter(!is.na(time_diff_hours), !is.na(vent_day)) |> 
  group_by(patient_id, vent_day, sed_cat) |> 
  summarise(
    total_hours = sum(time_diff_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day, sed_cat) |> 
  summarise(
    mean_hours = mean(total_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day) |> 
  mutate(
    total_hours_per_day = sum(mean_hours),
    percentage = (mean_hours / total_hours_per_day) * 100) |> 
  ungroup()

sed_mean_adm <- dat_rass |> 
  filter(!is.na(time_diff_hours), !is.na(vent_day)) |> 
  group_by(patient_id, vent_day, sed_cat, admission_dx) |> 
  summarise(
    total_hours = sum(time_diff_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day, sed_cat, admission_dx) |> 
  summarise(
    mean_hours = mean(total_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day, admission_dx) |> 
  mutate(
    total_hours_per_day = sum(mean_hours),
    percentage = (mean_hours / total_hours_per_day) * 100) |> 
  ungroup()

# Add counts to pain_mean for plotting
sed_mean_overall <- sed_mean_overall |> 
  left_join(patient_counts_mv, by = "vent_day")

# Add counts to pain_mean for plotting
sed_mean_adm <- sed_mean_adm |> 
  left_join(patient_counts_adm, by = c("vent_day", "admission_dx"))

sed_mean_sed_agit_overall <- sed_mean_overall |> 
  mutate(sed_cat = case_when(
    sed_cat == "Awake" ~ "Awake",
    sed_cat == "Agitated" ~ "Agitated",
    sed_cat %in% c("Sedated", "Unrousable") ~ "Sedated")) |> 
  group_by(vent_day, sed_cat) |> 
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    n_patients = first(n_patients),
    .groups = "drop") |> 
  mutate(sed_cat = factor(sed_cat, levels = c("Agitated", "Awake", "Sedated")))

sed_mean_sed_agit_adm <- sed_mean_adm |> 
  mutate(sed_cat = case_when(
    sed_cat == "Awake" ~ "Awake",
    sed_cat == "Agitated" ~ "Agitated",
    sed_cat %in% c("Sedated", "Unrousable") ~ "Sedated")) |> 
  group_by(admission_dx, vent_day, sed_cat) |> 
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    n_patients = first(n_patients),
    .groups = "drop") |> 
  mutate(sed_cat = factor(sed_cat, levels = c("Agitated", "Awake", "Sedated")))

# Create stacked bar chart
plot_sed_overall <- plot_pain_sed(data = sed_mean_overall,
                                  type = "sedation",
                                  fill_colors = c("Agitated" = "#e74c3c",
                                                  "Awake" = "#2ecc71",
                                                  "Sedated" = "#f39c12",
                                                  "Unrousable" = "#e67e22"))

plot_sed_sed_agit_overall <- plot_pain_sed(data = sed_mean_sed_agit_overall,
                                           type = "sedation",
                                           fill_colors = c("Agitated" = "#e74c3c",
                                                           "Awake" = "#2ecc71",
                                                           "Sedated" = "#f39c12"))

plot_sed_adm <- plot_pain_sed(data = sed_mean_adm, 
                              subtitle = "By Admission Diagnosis",
                              type = "sedation", 
                              facet_var = "admission_dx", 
                              geom_text_size = 1.5,
                              fill_colors = c("Agitated" = "#e74c3c",
                                              "Awake" = "#2ecc71",
                                              "Sedated" = "#f39c12",
                                              "Unrousable" = "#e67e22"))

plot_sed_sed_agit_adm <- plot_pain_sed(data = sed_mean_sed_agit_adm, type = "sedation",
                                       fill_colors = c("Awake" = "#2ecc71",
                                                       "Sedated" = "#f39c12",
                                                       "Agitated" = "#e74c3c"),
                                       subtitle = "By Admission Diagnosis",
                                       facet_var = "admission_dx", geom_text_size = 1.5)

# =============================================================================
# RASS Assessment Coverage
# =============================================================================

# Raw RASS assessments per patient-day (equivalent to dat_pain for CPOT)
dat_rass_assess <- dat_cpot_rass |>
  filter(assess_tool == "RASS", vent_day > 0, vent_day < 21)

# Assessment coverage: assessed vs not assessed by vent day (overall)
# Use semi_join to restrict to ventilated patient-days only, avoiding
# n_assessed > n_patients from post-extubation RASS recordings.
rass_assessed_ventday <- patient_counts_mv |>
  left_join(
    dat_rass_assess |>
      semi_join(mv_ventday |> select(patient_id, vent_day),
                by = c("patient_id", "vent_day")) |>
      group_by(vent_day) |>
      summarise(n_assessed = n_distinct(patient_id), .groups = "drop"),
    by = "vent_day") |>
  mutate(
    n_assessed     = replace_na(n_assessed, 0),
    n_not_assessed = n_patients - n_assessed) |>
  pivot_longer(
    cols      = c(n_assessed, n_not_assessed),
    names_to  = "assessment_status",
    values_to = "n_type") |>
  mutate(
    assessment_status = if_else(assessment_status == "n_assessed", "Assessed", "No Assessment"),
    pct_assess        = round((n_type / n_patients) * 100, 2),
    assessment_status = factor(assessment_status, levels = c("No Assessment", "Assessed"))) |>
  select(vent_day, n_patients, scenario, day_label, assessment_status, n_type, pct_assess) |>
  arrange(vent_day, assessment_status)

rass_assessed_ventday_total <- rass_assessed_ventday |>
  group_by(assessment_status) |>
  summarise(
    mean_pct_assess   = mean(pct_assess),
    sd_pct_assess     = sd(pct_assess),
    median_pct_assess = median(pct_assess))

plot_rass_assessed_ventday <-
  ggplot(rass_assessed_ventday,
         aes(x = vent_day, y = pct_assess, fill = assessment_status)) +
  geom_col(position = "stack") +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -0.5, size = 3, inherit.aes = FALSE) +
  geom_text(aes(x = vent_day, y = Inf, label = n_patients),
            data = n_patients_df,
            vjust = -0.5, size = 3, inherit.aes = FALSE) +
  scale_fill_manual(values = c("No Assessment" = "#e74c3c",
                               "Assessed"       = "#2ecc71")) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Percentage of Patients",
    title = "RASS Assessment Coverage by Ventilation Day",
    fill = "Assessment Status") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 5),
    plot.margin = margin(t = 30, r = 10, b = 10, l = 10))

# By admission diagnosis
rass_assessed_ventday_adm <- patient_counts_adm |>
  left_join(
    dat_rass_assess |>
      semi_join(mv_ventday |> select(patient_id, vent_day, broad_dx),
                by = c("patient_id", "vent_day", "admission_dx" = "broad_dx")) |>
      group_by(admission_dx, vent_day) |>
      summarise(n_assessed = n_distinct(patient_id), .groups = "drop"),
    by = c("admission_dx", "vent_day")) |>
  mutate(
    n_assessed     = replace_na(n_assessed, 0),
    n_not_assessed = n_patients - n_assessed) |>
  pivot_longer(
    cols      = c(n_assessed, n_not_assessed),
    names_to  = "assessment_status",
    values_to = "n_type") |>
  mutate(
    assessment_status = if_else(assessment_status == "n_assessed", "Assessed", "No Assessment"),
    pct_assess        = round((n_type / n_patients) * 100, 2),
    assessment_status = factor(assessment_status, levels = c("No Assessment", "Assessed"))) |>
  select(admission_dx, vent_day, assessment_status, n_type, pct_assess) |>
  arrange(admission_dx, vent_day, assessment_status)

plot_rass_assessed_ventday_adm <-
  ggplot(rass_assessed_ventday_adm,
         aes(x = vent_day, y = pct_assess, fill = assessment_status)) +
  geom_col(position = "stack") +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            data = n_label_df_adm,
            vjust = -0.5, size = 2, inherit.aes = FALSE) +
  geom_text(aes(x = vent_day, y = Inf, label = n_patients),
            data = n_patients_df_adm,
            vjust = -0.5, size = 2, inherit.aes = FALSE) +
  scale_fill_manual(values = c("No Assessment" = "#e74c3c",
                               "Assessed"       = "#2ecc71")) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Percentage of Patients",
    title = "RASS Assessment Coverage by Ventilation Day",
    subtitle = "By Admission Diagnosis",
    fill = "Assessment Status") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    panel.spacing.y = unit(2, "lines"),
    strip.text = element_text(margin = margin(t = 15, b = 10), vjust = 6, face = "bold")) +
  facet_wrap(~ admission_dx)

# =============================================================================
# Number & Frequency of RASS Assessments
# =============================================================================

rass_assess_num <- dat_rass_assess |>
  group_by(patient_id, vent_day) |>
  summarise(n_rass_ax = n(), .groups = "drop") |>
  left_join(patient_counts_mv, by = "vent_day") |>
  filter(vent_day > 0, vent_day < 21)

rass_assess_num_total <- rass_assess_num |>
  summarise(
    mean_rass_ax   = mean(n_rass_ax),
    sd_rass_ax     = sd(n_rass_ax),
    median_rass_ax = median(n_rass_ax))

rass_assess_num_avg <- rass_assess_num |>
  group_by(vent_day) |>
  summarise(
    mean_rass_ax   = mean(n_rass_ax),
    median_rass_ax = median(n_rass_ax))

plot_rass_ax_num <-
  ggplot(rass_assess_num_avg, aes(x = vent_day, y = mean_rass_ax)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "Ventilation Day",
    y = "Mean Number of Assessments",
    title = "Number of RASS Assessments Per Patient",
    subtitle = "By Ventilation Day") +
  theme_minimal() +
  coord_cartesian(ylim = c(0, 30))

# Distribution of assessments per patient (days 1-10, % scale, recipients only)
plot_rass_ax_ventday_histo_percent_d10 <- rass_assess_num |>
  filter(vent_day < 11) |>
  ggplot() +
  geom_histogram(
    aes(x = n_rass_ax,
        y = after_stat(count / tapply(count, PANEL, sum)[PANEL] * 100)),
    color = "blue", fill = "steelblue", binwidth = 1) +
  labs(x = "Number of Assessments", y = "Percentage",
       title = "Distribution of Number of RASS Assessments",
       subtitle = "By Ventilation Days") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(xlim = c(0, 50), ylim = c(0, 50)) +
  facet_wrap(~ day_label, ncol = 5) +
  theme_minimal()

# Including patients with zero assessments
rass_assess_num_all <- mv_ventday |>
  distinct(patient_id, vent_day) |>
  left_join(dat_rass_assess |>
      group_by(patient_id, vent_day) |>
      summarise(n_rass_ax = n(), .groups = "drop"),
    by = c("patient_id", "vent_day")) |>
  mutate(n_rass_ax = replace_na(n_rass_ax, 0)) |>
  left_join(patient_counts_mv, by = "vent_day")

plot_rass_ax_ventday_all_histo_percent_d10 <- rass_assess_num_all |>
  filter(vent_day < 11) |>
  ggplot() +
  geom_histogram(
    aes(x = n_rass_ax,
        y = after_stat(count / tapply(count, PANEL, sum)[PANEL] * 100)),
    color = "blue", fill = "steelblue", binwidth = 1) +
  labs(x = "Number of Assessments", y = "Percentage",
       title = "Distribution of Number of RASS Assessments",
       subtitle = "By Ventilation Days") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(xlim = c(0, 50), ylim = c(0, 50)) +
  facet_wrap(~ day_label, ncol = 5) +
  theme_minimal()

# Frequency by hour of day (overall) — n_distinct to avoid >100% from multiple
# assessments per patient per hour
rass_assessments_hour <- dat_rass_assess |>
  mutate(hour = lubridate::hour(datetime)) |>
  group_by(hour) |>
  summarise(n_assessments = n_distinct(patient_id), .groups = "drop")

plot_rass_ax_24h <-
  ggplot(rass_assessments_hour, aes(x = hour, y = n_assessments)) +
  geom_col(fill = "steelblue") +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  labs(
    x = "Hour of Day",
    y = "Number of Patients Assessed",
    title = "Frequency of RASS Assessments Over 24 Hours") +
  theme_minimal()

# By vent day and hour (including all patient-hours, days 1-10)
rass_assessments_hour_ventday_all <- expand.grid(
    vent_day = 1:20, hour = 0:23) |>
  as_tibble() |>
  left_join(dat_rass_assess |>
      mutate(hour = lubridate::hour(datetime)) |>
      group_by(vent_day, hour) |>
      summarise(n_assessments = n_distinct(patient_id), .groups = "drop"),
    by = c("vent_day", "hour")) |>
  mutate(n_assessments = replace_na(n_assessments, 0)) |>
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(pct_assessments = (n_assessments / n_patients) * 100)

plot_rass_ax_24h_ventday_all_d10 <- rass_assessments_hour_ventday_all |>
  filter(vent_day < 11) |>
  ggplot(aes(x = hour, y = pct_assessments)) +
  geom_col(fill = "steelblue") +
  scale_x_continuous(breaks = seq(0, 23, by = 4)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(xlim = c(0, 23), ylim = c(0, 100)) +
  labs(
    x = "Hour of Day",
    y = "Patients Receiving an Assessment (%)",
    title = "Frequency of RASS Assessments Over 24 Hours",
    subtitle = "By Ventilation Day") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()) +
  facet_wrap(~ day_label, ncol = 5)

