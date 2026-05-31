library(tidyverse)

source("R_Code/Functions.R")
# Load data
dat_iv_opioid <- readRDS("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/dat_iv_opioid.rds")

opioid_daily <- dat_iv_opioid |> 
  group_by(patient_id, vent_day, opioid) |> 
  summarise(
    admission_dx = first(admission_dx),
    vent_day = first(vent_day),
    date = first(datetime),
    weight = first(weight),
    datetime = first(datetime),
    opioid_dose = sum(dose),
    bolus_dose = sum(dose[delivery == "Bolus"], na.rm = TRUE),
    bolus_count = sum(delivery == "Bolus", na.rm = TRUE),
    infusion_dose = sum(dose[delivery == "Infusion"], na.rm = TRUE),
    .groups = "drop") |> 
  mutate(ome = case_when(
      opioid == "Morphine" ~ opioid_dose * 3,
      opioid == "Fentanyl" ~ opioid_dose / 5,
      TRUE ~ NA_real_),
    ome_kg = ome/weight) |> 
  select(patient_id, admission_dx, datetime, vent_day, weight, opioid, infusion_dose, bolus_dose, bolus_count, opioid_dose, ome, ome_kg)

# Determine whether a patient didn't have any opioid during admission
no_opioids_ever <- mv_ventday |>
  distinct(patient_id) |>
  anti_join(
    opioid_daily |> distinct(patient_id),
    by = "patient_id")

# Count & Percentage
n_no_opioids <- nrow(no_opioids_ever)
total_patients <- n_distinct(mv_ventday$patient_id)
pct_no_opioids <- round((n_no_opioids / total_patients) * 100, 2)

# View summary
opioid_received <- 
  tibble(
    total_patients = total_patients,
    n_no_opioids = n_no_opioids,
    pct_no_opioids = pct_no_opioids,
    n_any_opioid = total_patients - n_no_opioids,
    pct_any_opioid = 100 - pct_no_opioids)

# Admission_dx of those that didn't receive an opioid.
no_opioid_adm <- no_opioids_ever |> 
  left_join(dat |> select(patient_id, AP3DIAG_TextValue, admission_dx = broad_dx), by = "patient_id")

opioid_type_ventday <- opioid_daily |>
  group_by(vent_day, opioid) |>
  summarise(n_type = n_distinct(patient_id), .groups = "drop") |>
  bind_rows(patient_counts_mv |>
      left_join(opioid_daily |>
          group_by(vent_day) |>
          summarise(n_any_opioid = n_distinct(patient_id), .groups = "drop"),
        by = "vent_day") |>
      mutate(
        n_any_opioid = replace(n_any_opioid, is.na(n_any_opioid), 0),
        n_type = n_patients - n_any_opioid,
        opioid = "None") |>
      select(vent_day, opioid, n_type)) |>
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(
    pct_type = round((n_type / n_patients) * 100, 2),
    opioid = factor(opioid, levels = c("None", "Hydromorphone", "Morphine", "Fentanyl"))) |>
  arrange(vent_day, opioid)

plot_opioid_type_ventday_facet <- 
  ggplot(opioid_type_ventday, aes(x = opioid, y = pct_type)) +
  geom_col(aes(fill = opioid)) +
  scale_x_discrete(limits = rev)+
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  geom_text(aes(label = paste0(round(pct_type, 1), "%")), 
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("Morphine" = "#2ecc71",
                               "Fentanyl" = "#3498db",
                               "None" = "#e74c3c")) +
  labs(
    x = "Opioid Type",
    y = "Percentage of Patients Received Opioid",
    title = "Opioid Type",
    subtitle = "By Ventilation Day",
    fill = "Opioid Type") +
  coord_cartesian(ylim = c(0,100), clip = "off") +
  theme_minimal()+
  theme(axis.text.x = element_blank())+
  facet_wrap(~ day_label)

# Prepare n_patients data
n_patients_df <- opioid_type_ventday |>
  distinct(vent_day, n_patients)

plot_opioid_type_ventday_stackedbar <- 
  ggplot(opioid_type_ventday, aes(x = vent_day, y = pct_type, fill = opioid)) +
  geom_col(position = "stack") +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  geom_text(aes(x = vent_day, y = Inf, label = n_patients),
            data = n_patients_df,
            vjust = -3, size = 3, inherit.aes = FALSE) +
  scale_fill_manual(values = c("Morphine" = "#2ecc71",
                               "Fentanyl" = "#3498db",
                               "None" = "#e74c3c")) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Percentage of Patients Received Opioid",
    title = "Opioid Type by Ventilation Day",
    fill = "Opioid Type") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10))

opioid_type_ventday_adm <- opioid_daily |>
  group_by(admission_dx, vent_day, opioid) |>
  summarise(n_type = n_distinct(patient_id), .groups = "drop") |>
  bind_rows(patient_counts_adm |>
      left_join(opioid_daily |>
          group_by(admission_dx, vent_day) |>
          summarise(n_any_opioid = n_distinct(patient_id), .groups = "drop"),
        by = c("admission_dx", "vent_day")) |>
      mutate(
        n_any_opioid = replace(n_any_opioid, is.na(n_any_opioid), 0),
        n_type = n_patients - n_any_opioid,
        opioid = "None")) |>
      select(admission_dx, vent_day, opioid, n_type) |>
  left_join(patient_counts_adm, by = c("admission_dx", "vent_day")) |>
  mutate(
    pct_type = round((n_type / n_patients) * 100, 2),
    opioid = factor(opioid, levels = c("None", "Hydromorphone", "Morphine", "Fentanyl"))) |>
  arrange(admission_dx, vent_day, opioid)

plot_opioid_type_ventday_adm_stackedbar <- 
  ggplot(opioid_type_ventday_adm, aes(x = vent_day, y = pct_type, fill = opioid)) +
  geom_col(position = "stack") +
  geom_text(aes(x = x, y = Inf, label = "N ="),
            data = n_label_df_adm,
            vjust = -3.5, size = 2, inherit.aes = FALSE) +
  geom_text(aes(x = vent_day, y = Inf, label = n_patients),
            data = n_patients_df_adm,
            vjust = -3.5, size = 2, inherit.aes = FALSE) +
  scale_fill_manual(values = c("Morphine" = "#2ecc71",
                               "Fentanyl" = "#3498db",
                               "None" = "#e74c3c")) +
  scale_y_continuous(
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0))) +
  scale_x_continuous(
    breaks = seq(0, 20, by = 2))+
  coord_cartesian(ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Percentage of Patients (%)",
    title = "Opioid Type by Ventilation Day",
    subtitle = "By Admission Diagnosis",
    fill = "Opioid Type") +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10), plot.subtitle = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10),
    strip.text = element_text(margin = margin(t = 5, b = 15), vjust = 10, face = "bold"),
    panel.spacing.y = unit(3, "lines")) +
  facet_wrap(~ admission_dx, ncol = 2)

# Plot for Opioid Dose over Time
# Calculate mean doses per day across all patients
opioid_daily_summary <- opioid_daily |> 
  group_by(vent_day) |> 
  summarise(
    mean_ome = mean(ome, na.rm = TRUE),
    sd_ome = sd(ome, na.rm = TRUE),
    median_ome = median(ome, na.rm = TRUE),
    q25 = quantile(ome, 0.25, na.rm = TRUE),
    q75 = quantile(ome, 0.75, na.rm = TRUE),
    mean_ome_kg = mean(ome_kg, na.rm = TRUE),
    sd_ome_kg = sd(ome_kg, na.rm = TRUE),
    .groups = "drop") |> 
  left_join(patient_counts_mv, by = "vent_day")

# By Opioid Type
opioid_type_daily_summary <- opioid_daily |> 
  group_by(vent_day, opioid) |> 
  summarise(
    mean_ome = mean(ome, na.rm = TRUE),
    sd_ome = sd(ome, na.rm = TRUE),
    median_ome = median(ome, na.rm = TRUE),
    q25 = quantile(ome, 0.25, na.rm = TRUE),
    q75 = quantile(ome, 0.75, na.rm = TRUE),
    mean_ome_kg = mean(ome_kg, na.rm = TRUE),
    sd_ome_kg = sd(ome_kg, na.rm = TRUE),
    .groups = "drop") |> 
  left_join(patient_counts_mv, by = "vent_day")

# Calculate mean doses per day by admission diagnosis
opioid_daily_summary_adm <- opioid_daily |> 
  group_by(admission_dx, vent_day) |> 
  summarise(
    mean_ome = mean(ome, na.rm = TRUE),
    sd_ome = sd(ome, na.rm = TRUE),
    median_ome = median(ome, na.rm = TRUE),
    q25 = quantile(ome, 0.25, na.rm = TRUE),
    q75 = quantile(ome, 0.75, na.rm = TRUE),
    mean_ome_kg = mean(ome_kg, na.rm = TRUE),
    sd_ome_kg = sd(ome_kg, na.rm = TRUE),
    .groups = "drop") |> 
  left_join(patient_counts_adm, by = c("vent_day", "admission_dx"))

# Plot 1: Absolute OME doses per day
plot_ome_ventday <- 
  ggplot(opioid_daily_summary, aes(x = vent_day, y = mean_ome)) +
  geom_line(color = "red", size = 1.5) +
  geom_point(color = "red") +
  geom_ribbon(ggplot2::aes(ymin = mean_ome - sd_ome, ymax = mean_ome + sd_ome),color = "red", fill = "red", alpha = 0.2) +
  labs(x = "Ventilation Day", y = "Mean OME Dose (mg)", title = "OME Dose per Day") +
  ggplot2::theme_minimal() +
  coord_cartesian(xlim = c(1,20))

plot_ome_ventday_se_smooth <- 
  ggplot2:: ggplot(opioid_daily, ggplot2::aes(x = vent_day, y = ome)) +
  ggplot2::geom_smooth(aes(colour = "Overall", fill = "Overall"), method = "glm", formula = y ~ splines::ns(x, 4), se = TRUE, size = 1.5, alpha = 0.2) +
  ggplot2:: geom_smooth(aes(x = vent_day, y = ome, colour = opioid, fill = opioid), method = "glm", formula = y ~ splines::ns(x, 4), se = TRUE, size = 1.5, alpha = 0.2) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Opioid Dose (mg OME)",
    title = "Mean Opioid Dose (OME) per Ventilation Day",
    subtitle = "By Opioid Type", 
    colour = "Opioid Type",
    fill = "Opioid Type") +
  scale_colour_manual(values = c("Overall" = "#9b59b6",
                                 "Morphine" = "#2ecc71",
                                 "Fentanyl" = "#3498db"),
                      limits = c("Overall", "Fentanyl", "Morphine")) +
  scale_fill_manual(values = c("Overall" = "#9b59b6",
                               "Morphine" = "#2ecc71",
                               "Fentanyl" = "#3498db"),
                    limits = c("Overall", "Fentanyl", "Morphine")) +
  guides(colour = guide_legend(override.aes = list(fill = NA, linetype = c(1, 1, 1)))) +
  ggplot2::theme_minimal() +
  ggplot2:: coord_cartesian(xlim = c(1, 20), ylim = c(0, 750))

plot_ome_ventday_nose_smooth <- 
  ggplot2:: ggplot(opioid_daily, ggplot2::aes(x = vent_day, y = ome)) +
  ggplot2::geom_smooth(aes(colour = "Overall", fill = "Overall"), method = "glm", formula = y ~ splines::ns(x, 4), se = F, size = 1.5, alpha = 0.2) +
  ggplot2:: geom_smooth(aes(x = vent_day, y = ome, colour = opioid, fill = opioid), method = "glm", formula = y ~ splines::ns(x, 4), se = F, size = 1.5, alpha = 0.2) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Opioid Dose (mg OME)",
    title = "Mean Opioid Dose (OME) per Ventilation Day",
    subtitle = "By Opioid Type", 
    colour = "Opioid Type",
    fill = "Opioid Type") +
  scale_colour_manual(values = c("Overall" = "#9b59b6",
                                 "Morphine" = "#2ecc71",
                                 "Fentanyl" = "#3498db"),
                      limits = c("Overall", "Fentanyl", "Morphine")) +
  scale_fill_manual(values = c("Overall" = "#9b59b6",
                               "Morphine" = "#2ecc71",
                               "Fentanyl" = "#3498db"),
                    limits = c("Overall", "Fentanyl", "Morphine")) +
  guides(colour = guide_legend(override.aes = list(fill = NA, linetype = c(1, 1, 1)))) +
  ggplot2::theme_minimal() +
  ggplot2:: coord_cartesian(xlim = c(1, 20), ylim = c(0, 750))

# Plot 2: Weight-adjusted OME doses per day
plot_ome_wt_vent_day <- 
  ggplot(opioid_daily_summary, aes(x = vent_day, y = mean_ome_kg)) +
  geom_line() +
  geom_point() +
  geom_ribbon(aes(ymin = mean_ome_kg - sd_ome_kg, ymax = mean_ome_kg + sd_ome_kg), alpha = 0.2) +
  labs(x = "Day", y = "Mean OME Dose per kg", title = "Weight-Adjusted Opioid Dose per Day") +
  theme_minimal() +
  coord_cartesian(xlim = c(0,20), ylim = c(0,20))

# Plot with individual patient lines
plot_ome_pt <- 
  ggplot(opioid_daily, aes(x = vent_day, y = ome, group = patient_id)) +
  geom_line(alpha = 0.3) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", color = "red", size = 1.5) +
  labs(x = "Day", y = "OME Dose", title = "Opioid Dose per Day (Individual Patients)", subtitle = "Red line = mean across patients") +
  theme_minimal() +
  coord_cartesian(xlim = c(0,20))

# By admission diagnosis
plot_ome_se_adm <- 
ggplot2::ggplot(opioid_daily, ggplot2::aes(x = vent_day, y = ome, 
                                           color = admission_dx,
                                           fill = admission_dx)) +
  ggplot2::geom_smooth(method = "loess", se = T, size = 1.5) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Opioid Dose (mg OME)",
    title = "Mean Opioid Dose (OME) per Ventilation Day",
    subtitle = "By Admission Diagnosis",
    color = "Admission Diagnosis",
    fill = "Admission Diagnosis") +
  ggplot2::theme_minimal() +
  scale_y_continuous(breaks = seq(0, 750, by = 100))+
  ggplot2::coord_cartesian(xlim = c(1, 20), ylim = c(0, 750), expand = FALSE)

plot_ome_nose_adm <- 
  ggplot2::ggplot(opioid_daily, ggplot2::aes(x = vent_day, y = ome, 
                                             color = admission_dx,
                                             fill = admission_dx)) +
  ggplot2::geom_smooth(method = "loess", se = F, size = 1.5) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Opioid Dose (mg OME)",
    title = "Mean Opioid Dose (OME) per Ventilation Day",
    subtitle = "By Admission Diagnosis",
    color = "Admission Diagnosis",
    fill = "Admission Diagnosis") +
  ggplot2::theme_minimal() +
  scale_y_continuous(breaks = seq(0, 750, by = 100))+
  ggplot2::coord_cartesian(xlim = c(1, 20), ylim = c(0, 750), expand = FALSE)

plot_opioid_median <- 
  ggplot2::ggplot(opioid_daily_summary, ggplot2::aes(x = vent_day, y = median_ome)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = q25, ymax = q75), alpha = 0.3, color = NA) +
  ggplot2::geom_line(size = 1.5) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "OME Dose",
    title = "Median Opioid Dose per Day") +
  ggplot2::theme_minimal() +
  ggplot2::coord_cartesian(xlim = c(0, 20), ylim = c(0, 1000))

plot_opioid_median_adm <- 
ggplot2::ggplot(opioid_daily_summary_adm, ggplot2::aes(x = vent_day, y = median_ome,
                                             color = admission_dx,
                                             fill = admission_dx)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = q25, ymax = q75), alpha = 0.1, color = NA) +
  ggplot2::geom_line(size = 1.5) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "OME Dose",
    title = "Median Opioid Dose per Day by Admission Diagnosis",
    color = "Admission Diagnosis",
    fill = "Admission Diagnosis"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::coord_cartesian(xlim = c(0, 20), ylim = c(0, 1000))

plot_ome_boxplot <- 
  ggplot2::ggplot(opioid_daily |> 
                    dplyr::filter(!is.na(admission_dx), vent_day <= 20), 
                  ggplot2::aes(x = factor(vent_day), y = ome)) +
  ggplot2::geom_boxplot(position = "dodge") +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Mean OME Dose",
    title = "Mean Opioid Dose per Day by Admission Diagnosis") +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "none") +
  ggplot2::coord_cartesian(xlim = c(0, 20), ylim = c(0, 1500))

plot_ome_boxplot_adm <- 
ggplot2::ggplot(opioid_daily |> 
                  dplyr::filter(!is.na(admission_dx), vent_day <= 20), 
                ggplot2::aes(x = factor(vent_day), y = ome, 
                             fill = admission_dx)) +
  ggplot2::geom_boxplot(position = "dodge") +
  ggplot2::facet_wrap(~admission_dx, ncol = 2) +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Mean OME Dose",
    title = "Mean Opioid Dose per Day by Admission Diagnosis"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "none") +
  ggplot2::coord_cartesian(xlim = c(0, 20), ylim = c(0, 1500))

# Create ventilation day groups
opioid_grouped <- opioid_daily |> 
  dplyr::mutate(
    vent_day_group = dplyr::case_when(
      vent_day <= 5 ~ "Days 0-5",
      vent_day <= 10 ~ "Days 6-10",
      vent_day <= 15 ~ "Days 11-15",
      vent_day <= 20 ~ "Days 16-20",
      vent_day > 20 ~ "Days >20",
      TRUE ~ NA_character_),
    vent_day_group = factor(vent_day_group, 
                            levels = c("Days 0-5", "Days 6-10", 
                                       "Days 11-15", "Days 16-20"))) |> 
  dplyr::filter(!is.na(vent_day_group))

# Plot with facets by day groups
plot_boxplot_days_adm <- 
ggplot2::ggplot(opioid_grouped |> 
                  dplyr::filter(!is.na(admission_dx), vent_day <= 20), 
                ggplot2::aes(x = factor(vent_day), y = ome, 
                             fill = admission_dx)) +
  ggplot2::geom_boxplot(position = "dodge") +
  ggplot2::facet_wrap(~vent_day_group, ncol = 2, scales = "free") +
  ggplot2::labs(
    x = "Ventilation Day",
    y = "Mean OME Dose",
    title = "Mean Opioid Dose by Admission Diagnosis",
    color = "Admission Diagnosis") +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    strip.text = ggplot2::element_text(size = 11, face = "bold"))

# Plot Opioid Vs Pain
pain_opioid <- mv_ventday |>
  distinct(patient_id, vent_day, admission_dx = broad_dx, Weight_kgs) |>
  left_join(dat_pain |>
      group_by(patient_id, vent_day) |>
      summarise(mean_pain = mean(score, na.rm = TRUE), .groups = "drop"),
    by = c("patient_id", "vent_day")) |>
  left_join(opioid_daily |>
      group_by(patient_id, vent_day) |>
      summarise(total_ome = sum(ome, na.rm = TRUE), .groups = "drop"),
    by = c("patient_id", "vent_day")) |>
  mutate(
    mean_pain = replace_na(mean_pain, NA),
    total_ome = replace_na(total_ome, 0),
    ome_kg = total_ome/Weight_kgs) |> 
  left_join(patient_counts_mv, by = "vent_day")

ome_vs_cpot <- 
ggplot(pain_opioid |> filter(!is.na(mean_pain), vent_day <= 10), 
       aes(x = total_ome, y = mean_pain)) +
  geom_point(alpha = 0.2, colour = "#3498db") +
  geom_smooth(method = "lm", colour = "#e74c3c", se = FALSE) +
  facet_wrap(~ day_label, ncol = 5) +
  labs(
    x = "Daily Opioid Dose (mg OME)",
    y = "Mean Pain Score",
    title = "Relationship Between Daily Opioid Dose and Pain Score",
    subtitle = " by Ventilation Day") +
  theme_minimal()+
  coord_cartesian(xlim = c(0,1000), ylim = c(0,8))

ome_wt_vs_cpot <- 
  ggplot(pain_opioid |> filter(!is.na(mean_pain), vent_day <= 10), 
         aes(x = ome_kg, y = mean_pain)) +
  geom_point(alpha = 0.3, colour = "#3498db") +
  geom_smooth(method = "lm", colour = "#e74c3c", se = FALSE) +
  facet_wrap(~ day_label, ncol = 5) +
  labs(
    x = "Daily Opioid Dose (mg/kg OME)",
    y = "Mean Pain Score",
    title = "Relationship Between Daily Weight-Based Opioid Dose and Pain Score",
    subtitle = " by Ventilation Day") +
  theme_minimal()+
  coord_cartesian(xlim = c(0,5), ylim = c(0,8))

#Plot for weight vs opioid dose
plot_opioid_weight <- 
  ggplot(pain_opioid |> filter(!is.na(mean_pain)), aes(x = Weight_kgs, y = total_ome)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Weight (kg)",
    y = "Daily Opioid Dose (mg OME)",
    title = "Daily Opioid Dose by Patient Weight") +
  theme_minimal() +
  coord_cartesian(ylim = c(0, 1500), xlim = c(40, 160))

# Plot Opioid vs RASS
sed_opioid <- mv_ventday |>
  distinct(patient_id, vent_day, admission_dx = broad_dx, Weight_kgs) |>
  left_join(dat_rass |>
              group_by(patient_id, vent_day) |>
              summarise(mean_rass = mean(score, na.rm = TRUE), .groups = "drop"),
            by = c("patient_id", "vent_day")) |>
  left_join(opioid_daily |>
              group_by(patient_id, vent_day) |>
              summarise(total_ome = sum(ome, na.rm = TRUE), .groups = "drop"),
            by = c("patient_id", "vent_day")) |>
  mutate(
    mean_rass = replace_na(mean_rass, NA),
    total_ome = replace_na(total_ome, 0),
    ome_kg = total_ome / Weight_kgs) |>
  left_join(patient_counts_mv, by = "vent_day")

ome_vs_rass <-
  ggplot(sed_opioid |> filter(!is.na(mean_rass), vent_day <= 10),
         aes(x = total_ome, y = mean_rass)) +
  geom_point(alpha = 0.2, colour = "#3498db") +
  geom_smooth(method = "lm", colour = "#e74c3c", se = FALSE) +
  facet_wrap(~ day_label, ncol = 5) +
  labs(
    x = "Daily Opioid Dose (mg OME)",
    y = "Mean RASS Score",
    title = "Relationship Between Daily Opioid Dose and RASS Score",
    subtitle = "by Ventilation Day") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 1000), ylim = c(-5, 4))

# OME/weight vs RASS
ome_wt_vs_rass <-
  ggplot(sed_opioid |> filter(!is.na(mean_rass), vent_day <= 10),
         aes(x = ome_kg, y = mean_rass)) +
  geom_point(alpha = 0.2, colour = "#3498db") +
  geom_smooth(method = "lm", colour = "#e74c3c", se = FALSE) +
  facet_wrap(~ day_label, ncol = 5) +
  labs(
    x = "Daily Opioid Dose (mg OME)",
    y = "Mean RASS Score",
    title = "Relationship Between Daily Weight-Based Opioid Dose and RASS Score",
    subtitle = "by Ventilation Day") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 5), ylim = c(-5, 4))
