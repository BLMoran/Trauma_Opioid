library(tidyverse)

# Load data
dat_pain <- readRDS("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/dat_pain.rds")

dat_pain <- bind_rows(dat_pain,
                  dat_pain |>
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
                      datetime = seq.POSIXt(from = from_date, to = to_date, by = "1 day"),
                      MV_StartDatetime = MV_StartDatetime)) |> 
  arrange(patient_id, datetime) |> 
  group_by(patient_id) |> 
  fill(admission_dx, .direction = "downup") |> 
  fill(score, .direction = "down") |> 
  fill(c(vent_day, icu_day), .direction = "up") |>
  ungroup() |>  
  arrange(patient_id, datetime) |> 
  group_by(patient_id) |> 
  mutate(
    next_time = lead(datetime),
    time_diff_hours = round(as.numeric(difftime(next_time, datetime, units = "hours")), 2)) |> 
  ungroup() |> 
  mutate(pain_cat = case_when(
    (score == 0) ~ "None",
    (score >= 1) & (score <= 2) ~ "Mild",
    (score >= 3) & (score <= 5) ~ "Moderate",
    (score >= 6) ~ "Severe")) |> 
  filter(time_diff_hours != 0) |> 
  select(patient_id, datetime, icu_day, vent_day, score, mech_vent, admission_dx, time_diff_hours, pain_cat)

dat_pain_assess <-  dat_cpot_rass |> 
  filter(assess_tool == "CPOT", vent_day>0, vent_day<21)

pain_assessed_ventday <- dat_pain_assess |>
  group_by(vent_day) |>
  summarise(n_assessed = n_distinct(patient_id), .groups = "drop") |>
  mutate(assessment_status = "Assessed") |>
  rename(n_type = n_assessed) |>
  bind_rows(patient_counts_mv |>
      left_join(dat_pain |>
          group_by(vent_day) |>
          summarise(n_assessed = n_distinct(patient_id), .groups = "drop"),
        by = "vent_day") |>
      mutate(
        n_assessed = replace(n_assessed, is.na(n_assessed), 0),
        n_type = n_patients - n_assessed,
        assessment_status = "No Assessment") |>
      select(vent_day, assessment_status, n_type)) |>
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(
    pct_assess = round((n_type / n_patients) * 100, 2),
    assessment_status = factor(assessment_status, levels = c("No Assessment", "Assessed"))) |>
  arrange(vent_day, assessment_status)

pain_assessed_ventday_total <- pain_assessed_ventday |> 
  group_by(assessment_status) |> 
  summarise(
    mean_pct_assess = mean(pct_assess),
    sd_pct_assess = sd(pct_assess),
    median_pct_assess = median(pct_assess))

plot_pain_assessed_ventday <- ggplot(pain_assessed_ventday, 
                                     aes(x = vent_day, y = pct_assess, fill = assessment_status)) +
  geom_col(position = "stack") +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -0.5, size = 3, inherit.aes = FALSE) +
  geom_text(aes(x = vent_day, y = Inf, label = n_patients),
            data = n_patients_df,
            vjust = -0.5, size = 3, inherit.aes = FALSE) +
  scale_fill_manual(values = c("No Assessment" = "#e74c3c", 
                               "Assessed" = "#2ecc71")) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Percentage of Patients",
    title = "Pain Assessment Coverage by Ventilation Day",
    fill = "Assessment Status") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 5),
    plot.margin = margin(t = 30, r = 10, b = 10, l = 10))

pain_assessed_ventday_adm <- patient_counts_adm |>
  left_join(
    dat_pain_assess |>
      # Only count assessments for patients who were actually ventilated that day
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

plot_pain_assessed_ventday_adm <- 
  ggplot(pain_assessed_ventday_adm, aes(x = vent_day, y = pct_assess, fill = assessment_status)) +
  geom_col(position = "stack") +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            data = n_label_df_adm,
            vjust = -0.5, size = 2, inherit.aes = FALSE) +
  geom_text(aes(x = vent_day, y = Inf, label = n_patients),
            data = n_patients_df_adm,
            vjust = -0.5, size = 2, inherit.aes = FALSE) +
  scale_fill_manual(values = c("No Assessment" = "#e74c3c", 
                               "Assessed" = "#2ecc71")) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Percentage of Patients",
    title = "Pain Assessment Coverage by Ventilation Day",
    subtitle = "By Admission Diagnosis",
    fill = "Assessment Status") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    panel.spacing.y = unit(2, "lines"),
    strip.text = element_text(margin = margin(t = 15, b = 10), vjust = 6, face = "bold"))+
  facet_wrap(~ admission_dx)

# Number of Pain Assessments Over Time
pain_assess_num <- dat_pain |> 
  group_by(patient_id, vent_day) |> 
  summarise(n_pain_ax = n(), .groups = "drop") |> 
  left_join(patient_counts_mv, by = "vent_day") |> 
  filter(vent_day>0, vent_day<21)

pain_assess_num_total <- pain_assess_num |> 
  summarise(
    mean_pain_ax = mean(n_pain_ax),
    sd_pain_ax = sd(n_pain_ax),
    median_pain_ax = median(n_pain_ax))

pain_assess_num_avg <- pain_assess_num |> 
  group_by(vent_day) |> 
  summarise(
    mean_pain_ax = mean(n_pain_ax),
    median_pain_ax = median(n_pain_ax))

plot_pain_ax_num <- ggplot(pain_assess_num_avg, aes(x = vent_day, y = mean_pain_ax)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "Ventilation Day",
    y = "Mean Number of Assessments",
    title = "Number of Pain Assessments Per Patient",
    subtitle = "By Ventilation Day") +
  theme_minimal() +
  coord_cartesian(ylim = c(0, 5))

plot_pain_ax_ventday_histo <- pain_assess_num |> 
  ggplot()+
  geom_histogram(aes(x=n_pain_ax), color = "blue", fill="steelblue", binwidth = 1)+
  labs(x="Number of Assessments", y=NULL, title="Distribution of Pain Assessments",
       subtitle = "By Ventilation Days")+
  coord_cartesian(xlim = c(0,15))+
  facet_wrap(~day_label)+
  theme_minimal()

plot_pain_ax_ventday_histo_d10 <- pain_assess_num |> 
  filter(vent_day<11) |> 
  ggplot()+
  geom_histogram(aes(x=n_pain_ax), color = "blue", fill="steelblue", binwidth = 1)+
  labs(x="Number of Assessments", y=NULL, title="Distribution of Pain Assessments",
       subtitle = "By Ventilation Days")+
  coord_cartesian(xlim = c(0,15))+
  facet_wrap(~day_label, ncol = 5)+
  theme_minimal()

plot_pain_ax_ventday_histo_percent_d10 <- pain_assess_num |> 
  filter(vent_day < 11) |> 
  ggplot() +
  geom_histogram(aes(x = n_pain_ax, y = after_stat(count / tapply(count, PANEL, sum)[PANEL] * 100)), 
                 color = "blue", fill = "steelblue", binwidth = 1) +
  labs(x = "Number of Assessments", y = "Percentage", 
       title = "Distribution of Number of Pain Assessments",
       subtitle = "By Ventilation Days") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(xlim = c(0, 15), ylim = c(0,50)) +
  facet_wrap(~day_label, ncol = 5) +
  theme_minimal()

# Include no pain assessments in the plot:
pain_assess_num_all <- mv_ventday |>
  distinct(patient_id, vent_day) |>
  left_join(dat_pain |>
      group_by(patient_id, vent_day) |>
      summarise(n_pain_ax = n(), .groups = "drop"),
    by = c("patient_id", "vent_day")) |>
  mutate(n_pain_ax = replace_na(n_pain_ax, 0)) |>
  left_join(patient_counts_mv, by = "vent_day")

plot_pain_ax_ventday_all_histo_percent_d10 <- pain_assess_num_all |> 
  filter(vent_day < 11) |> 
  ggplot() +
  geom_histogram(aes(x = n_pain_ax, y = after_stat(count / tapply(count, PANEL, sum)[PANEL] * 100)), 
                 color = "blue", fill = "steelblue", binwidth = 1) +
  labs(x = "Number of Assessments", y = "Percentage", 
       title = "Distribution of Number of Pain Assessments",
       subtitle = "By Ventilation Days") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(xlim = c(0, 15), ylim = c(0,50)) +
  facet_wrap(~day_label, ncol = 5) +
  theme_minimal()

# Frequency of Pain Assessments
# Overall
assessments_hour <- dat_pain |>
  mutate(hour = lubridate:: hour(datetime)) |>
  group_by(hour) |>
  summarise(n_assessments = n(), .groups = "drop")

plot_pain_ax_24h <- ggplot(assessments_hour, aes(x = hour, y = n_assessments)) +
  geom_col(fill = "steelblue") +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  labs(
    x = "Hour of Day",
    y = "Number of Assessments per Patient",
    title = "Frequency of Pain Assessments Over 24 Hours") +
  theme_minimal()

# Per Ventilation Day
assessments_hour_ventday <- dat_pain |>
  mutate(hour = lubridate:: hour(datetime)) |>
  group_by(vent_day, hour) |>
  summarise(n_assessments = n(), .groups = "drop") |> 
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(pct_assessments = (n_assessments / n_patients) * 100) |> 
  filter(vent_day>0, vent_day<21)

plot_pain_ax_24h_ventday <- ggplot(assessments_hour_ventday, aes(x = hour, y = pct_assessments)) +
  geom_col(fill = "steelblue") +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    x = "Hour of Day",
    y = "Percentage of Patients Received an Assessment",
    title = "Frequency of Pain Assessments Over 24 Hours",
    subtitle = "By Ventilation Day") +
  theme_minimal()+
  facet_wrap(~ day_label)

plot_pain_ax_24h_ventday_d10 <-
  assessments_hour_ventday |> 
  filter(vent_day < 11) |> 
  ggplot(aes(x = hour, y = pct_assessments)) +
  geom_col(fill = "steelblue") +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    x = "Hour of Day",
    y = "Percentage of Patients Received an Assessment",
    title = "Frequency of Pain Assessments Over 24 Hours",
    subtitle = "By Ventilation Day") +
  theme_minimal()+
  facet_wrap(~ day_label, ncol = 5)

assessments_hour_ventday_all <- expand.grid(
  vent_day = 1:20, hour = 0:23) |>
  as_tibble() |>
  left_join(dat_pain |>
      mutate(hour = lubridate:: hour(datetime)) |>
      group_by(vent_day, hour) |>
      summarise(n_assessments = n(), .groups = "drop"),
    by = c("vent_day", "hour")) |>
  mutate(n_assessments = replace_na(n_assessments, 0)) |>
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(pct_assessments = (n_assessments / n_patients) * 100)

plot_pain_ax_24h_ventday_all_d10 <-
  assessments_hour_ventday_all |> 
  filter(vent_day < 11) |> 
  ggplot(aes(x = hour, y = pct_assessments)) +
  geom_col(fill = "steelblue") +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    x = "Hour of Day",
    y = "Percentage of Patients Received an Assessment",
    title = "Frequency of Pain Assessments Over 24 Hours",
    subtitle = "By Ventilation Day") +
  theme_minimal()+
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank()) +
  facet_wrap(~ day_label, ncol = 5)

# Create Pain Metrics
# Create Time in Each Pain Cateogory
dat_pain <- dat_pain |> 
  mutate(pain_none = ifelse(pain_cat == "None", time_diff_hours, 0),
         pain_mild = ifelse(pain_cat == "Mild", time_diff_hours, 0),
         pain_mod = ifelse(pain_cat == "Moderate", time_diff_hours, 0),
         pain_sev = ifelse(pain_cat == "Severe", time_diff_hours, 0),
         pain_mild_sev = pain_mild + pain_mod + pain_sev,
         pain_mod_sev = pain_mod + pain_sev) 

# Create summary for stacked bar chart
pain_mean_overall <- dat_pain |> 
  filter(!is.na(time_diff_hours), !is.na(vent_day), vent_day>0, vent_day<21) |> 
  group_by(patient_id, vent_day, pain_cat) |> 
  summarise(
    total_hours = sum(time_diff_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day, pain_cat) |> 
  summarise(
    mean_hours = mean(total_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day) |> 
  mutate(
    total_hours_per_day = sum(mean_hours),
    percentage = (mean_hours / total_hours_per_day) * 100) |> 
  ungroup() |> 
  mutate(pain_cat = factor(pain_cat, levels = c("Severe", "Moderate", "Mild", "None")))

pain_mean_adm <- dat_pain |> 
  filter(!is.na(time_diff_hours), !is.na(vent_day), vent_day>0, vent_day<21) |> 
  group_by(patient_id, vent_day, pain_cat, admission_dx) |> 
  summarise(
    total_hours = sum(time_diff_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day, pain_cat, admission_dx) |> 
  summarise(
    mean_hours = mean(total_hours, na.rm = TRUE),
    .groups = "drop") |> 
  group_by(vent_day, admission_dx) |> 
  mutate(
    total_hours_per_day = sum(mean_hours),
    percentage = (mean_hours / total_hours_per_day) * 100) |> 
  ungroup() |> 
  mutate(pain_cat = factor(pain_cat, levels = c("Severe", "Moderate", "Mild", "None")))

# Add counts to pain_mean for plotting
pain_mean_overall <- pain_mean_overall |> 
  left_join(patient_counts_mv, by = "vent_day")

# Add counts to pain_mean for plotting
pain_mean_adm <- pain_mean_adm |> 
  left_join(patient_counts_adm, by = c("vent_day", "admission_dx"))

# Create dataframes for mild-severe pain & mod_severe pain
pain_mean_mild_sev_overall <- pain_mean_overall |> 
  mutate(pain_cat = ifelse(pain_cat == "None", "None", "Mild-Severe")) |> 
  group_by(vent_day, pain_cat) |>
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    n_patients = first(n_patients),
    .groups = "drop")

pain_mean_mod_sev_overall <- pain_mean_overall |> 
  mutate(
  pain_cat = case_when(
    pain_cat == "None" ~ "None",
    pain_cat == "Mild" ~ "Mild",
    pain_cat %in% c("Moderate", "Severe") ~ "Moderate/Severe")) |> 
  group_by(vent_day, pain_cat) |> 
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    n_patients = first(n_patients),
    .groups = "drop") |> 
  mutate(pain_cat = factor(pain_cat, levels = c("Moderate/Severe", "Mild", "None")))

# By Admission diagnosis
pain_mean_mild_sev_adm <- pain_mean_adm |> 
  mutate(pain_cat = ifelse(pain_cat == "None", "None", "Mild-Severe")) |> 
  group_by(admission_dx, vent_day, pain_cat) |>
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    n_patients = first(n_patients),
    .groups = "drop")

pain_mean_mod_sev_adm <- pain_mean_adm |> 
  mutate(
    pain_cat = case_when(
      pain_cat == "None" ~ "None",
      pain_cat == "Mild" ~ "Mild",
      pain_cat %in% c("Moderate", "Severe") ~ "Moderate/Severe")) |> 
  group_by(admission_dx, vent_day, pain_cat) |> 
  summarise(
    percentage = sum(percentage, na.rm = TRUE),
    n_patients = first(n_patients),
    .groups = "drop") |> 
  mutate(pain_cat = factor(pain_cat, levels = c("Moderate/Severe", "Mild", "None")))

# Create stacked bar chart
plot_pain_overall <- plot_pain_sed(data = pain_mean_overall, type = "pain")

plot_pain_mild_sev_overall <- plot_pain_sed(data = pain_mean_mild_sev_overall,
                                            type = "pain",
                                            fill_colors = c("None" = "#2ecc71",
                                                            "Mild-Severe" = "#e74c3c"))

plot_pain_mod_sev_overall <- plot_pain_sed(data = pain_mean_mod_sev_overall,
                                           type = "pain",
                                           fill_colors = c("None" = "#2ecc71",
                                                           "Mild" = "#f39c12",
                                                           "Moderate/Severe" = "#e74c3c"))

plot_pain_adm <- plot_pain_sed(data = pain_mean_adm, subtitle = "By Admission Diagnosis",
                               type = "pain", facet_var = "admission_dx", geom_text_size = 2.5) +
  facet_wrap(~ admission_dx, ncol = 2)

plot_pain_mild_sev_adm <- plot_pain_sed(data = pain_mean_mild_sev_adm, type = "pain",
                                        fill_colors = c("None" = "#2ecc71",
                                                        "Mild-Severe" = "#e74c3c"), 
                                        subtitle = "By Admission Diagnosis",
                                        facet_var = "admission_dx", geom_text_size = 2.5)

plot_pain_mod_sev_adm <- plot_pain_sed(data = pain_mean_mod_sev_adm, type = "pain",
                                       fill_colors = c("None" = "#2ecc71",
                                                       "Mild" = "#f39c12",
                                                       "Moderate/Severe" = "#e74c3c"),
                                       subtitle = "By Admission Diagnosis",
                                       facet_var = "admission_dx", geom_text_size = 2.5)+
  facet_wrap(~ admission_dx, ncol = 2)
