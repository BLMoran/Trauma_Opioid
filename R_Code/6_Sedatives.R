library(tidyverse)

# Load data
dat_sed <- readRDS("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/dat_sed.rds")

# --- Daily dose summary (per patient per drug per vent day) ---
# Dose units: mg for Propofol and Midazolam; mcg for Dexmedetomidine

sedative_daily <- dat_sed |>
  group_by(patient_id, vent_day, sedative) |>
  summarise(
    admission_dx  = first(admission_dx),
    weight        = first(weight),
    infusion_dose = sum(dose[delivery == "Infusion"], na.rm = TRUE),
    bolus_dose    = sum(dose[delivery == "Bolus"],    na.rm = TRUE),
    bolus_count   = sum(delivery == "Bolus",          na.rm = TRUE),
    total_dose    = sum(dose, na.rm = TRUE),
    .groups = "drop") |>
  mutate(dose_kg = total_dose / weight)

# --- Patients who never received any sedative ---

no_sedative_ever <- mv_ventday |>
  distinct(patient_id) |>
  anti_join(sedative_daily |> distinct(patient_id), by = "patient_id")

total_patients  <- n_distinct(mv_ventday$patient_id)
n_no_sedative   <- nrow(no_sedative_ever)

sedative_received <- tibble(
  total_patients   = total_patients,
  n_no_sedative    = n_no_sedative,
  pct_no_sedative  = round(n_no_sedative / total_patients * 100, 2),
  n_any_sedative   = total_patients - n_no_sedative,
  pct_any_sedative = round((total_patients - n_no_sedative) / total_patients * 100, 2))

# --- Type-by-ventday prevalence ---
# Note: patients are often co-prescribed multiple sedatives on the same day,
# so percentages do not sum to 100%. Line charts are used instead of stacked bars.

sedative_type_ventday <- sedative_daily |>
  group_by(vent_day, sedative) |>
  summarise(n_type = n_distinct(patient_id), .groups = "drop") |>
  bind_rows(
    patient_counts_mv |>
      left_join(sedative_daily |>
          group_by(vent_day) |>
          summarise(n_any = n_distinct(patient_id), .groups = "drop"),
        by = "vent_day") |>
      mutate(
        n_any    = replace(n_any, is.na(n_any), 0),
        n_type   = n_patients - n_any,
        sedative = "None") |>
      select(vent_day, sedative, n_type)) |>
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(
    pct_type = round(n_type / n_patients * 100, 2),
    sedative = factor(sedative,
                      levels = c("None", "Dexmedetomidine", "Midazolam", "Propofol"))) |>
  arrange(vent_day, sedative)

sedative_type_ventday_adm <- sedative_daily |>
  group_by(admission_dx, vent_day, sedative) |>
  summarise(n_type = n_distinct(patient_id), .groups = "drop") |>
  bind_rows(
    patient_counts_adm |>
      left_join(sedative_daily |>
          group_by(admission_dx, vent_day) |>
          summarise(n_any = n_distinct(patient_id), .groups = "drop"),
        by = c("admission_dx", "vent_day")) |>
      mutate(
        n_any    = replace(n_any, is.na(n_any), 0),
        n_type   = n_patients - n_any,
        sedative = "None") |>
      select(admission_dx, vent_day, sedative, n_type)) |>
  left_join(patient_counts_adm, by = c("admission_dx", "vent_day")) |>
  mutate(
    pct_type = round(n_type / n_patients * 100, 2),
    sedative = factor(sedative,
                      levels = c("None", "Dexmedetomidine", "Midazolam", "Propofol"))) |>
  arrange(admission_dx, vent_day, sedative)

# N-count helpers
n_patients_sed_df     <- sedative_type_ventday |> distinct(vent_day, n_patients)
n_patients_sed_adm_df <- sedative_type_ventday_adm |> distinct(admission_dx, vent_day, n_patients)

# --- Colour palette ---
sedative_colours <- c(
  "Propofol"        = "#3498db",
  "Midazolam"       = "#2ecc71",
  "Dexmedetomidine" = "#9b59b6",
  "None"            = "#e74c3c")

# --- Plots: Type prevalence ---

# Line chart: % receiving each sedative by vent day (overall)
plot_sedative_type_ventday_line <-
  ggplot(sedative_type_ventday |> filter(vent_day <= 20, sedative != "None"),
         aes(x = vent_day, y = pct_type, colour = sedative)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  geom_text(data = n_patients_sed_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  scale_colour_manual(values = sedative_colours) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     breaks = seq(0, 100, by = 10)) +
  scale_x_continuous(breaks = seq(1, 20, by = 2)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(x = "Ventilation Day", y = "Patients Receiving Sedative (%)",
       title = "Sedative Use by Ventilation Day", colour = "Sedative") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(vjust = 10),
        plot.margin = margin(t = 50, r = 10, b = 10, l = 10))

# Faceted bar: days 1-10
plot_sedative_type_ventday_facet <-
  ggplot(sedative_type_ventday |> filter(vent_day <= 10),
         aes(x = sedative, y = pct_type, fill = sedative)) +
  geom_col() +
  geom_text(aes(label = paste0(round(pct_type, 1), "%")), vjust = -0.5, size = 3) +
  scale_fill_manual(values = sedative_colours) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 110), clip = "off") +
  labs(x = "Sedative", y = "Percentage of Patients",
       title = "Sedative Type", subtitle = "By Ventilation Day",
       fill = "Sedative") +
  theme_minimal() +
  theme(axis.text.x = element_blank()) +
  facet_wrap(~ day_label, ncol = 5)

# Line chart: by admission dx
plot_sedative_type_ventday_adm_line <-
  ggplot(sedative_type_ventday_adm |> filter(vent_day <= 20, sedative != "None"),
         aes(x = vent_day, y = pct_type, colour = sedative)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.5) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            data = n_label_df_adm,
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  geom_text(data = n_patients_sed_adm_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  scale_colour_manual(values = sedative_colours) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     breaks = seq(0, 100, by = 20)) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(x = "Ventilation Day", y = "Patients Receiving Sedative (%)",
       title = "Sedative Use by Ventilation Day",
       subtitle = "By Admission Diagnosis", colour = "Sedative") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(vjust = 10), plot.subtitle = element_text(vjust = 10),
        plot.margin = margin(t = 50, r = 10, b = 10, l = 10),
        panel.spacing.y = unit(3, "lines"),
        strip.text = element_text(margin = margin(t = 5, b = 15), vjust = 10, face = "bold")) +
  facet_wrap(~ admission_dx, ncol = 2)

# --- Dose summary tables ---

sedative_daily_summary <- sedative_daily |>
  group_by(vent_day, sedative) |>
  summarise(
    mean_dose    = mean(total_dose,   na.rm = TRUE),
    sd_dose      = sd(total_dose,     na.rm = TRUE),
    median_dose  = median(total_dose, na.rm = TRUE),
    q25          = quantile(total_dose, 0.25, na.rm = TRUE),
    q75          = quantile(total_dose, 0.75, na.rm = TRUE),
    mean_dose_kg = mean(dose_kg,      na.rm = TRUE),
    sd_dose_kg   = sd(dose_kg,        na.rm = TRUE),
    .groups = "drop") |>
  left_join(patient_counts_mv, by = "vent_day")

sedative_daily_summary_adm <- sedative_daily |>
  group_by(admission_dx, vent_day, sedative) |>
  summarise(
    median_dose = median(total_dose, na.rm = TRUE),
    q25         = quantile(total_dose, 0.25, na.rm = TRUE),
    q75         = quantile(total_dose, 0.75, na.rm = TRUE),
    .groups = "drop") |>
  left_join(patient_counts_adm, by = c("admission_dx", "vent_day"))

# --- Plots: Dose over time ---
# Plots are faceted by drug with free y-scales because units differ:
# Propofol & Midazolam = mg/day; Dexmedetomidine = mcg/day

# Smooth dose curves (overall, faceted by drug)
plot_sedative_dose_smooth <-
  ggplot(sedative_daily |> filter(vent_day <= 20),
         aes(x = vent_day, y = total_dose, colour = sedative, fill = sedative)) +
  geom_smooth(method = "glm", formula = y ~ splines::ns(x, 4),
              se = TRUE, linewidth = 1.5, alpha = 0.2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  geom_text(data = n_patients_sed_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  scale_colour_manual(values = sedative_colours) +
  scale_fill_manual(values = sedative_colours) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), clip = "off") +
  labs(x = "Ventilation Day", y = "Daily Dose (among recipients)",
       title = "Sedative Dose per Ventilation Day",
       subtitle = "Propofol & Midazolam in mg; Dexmedetomidine in mcg",
       colour = "Sedative", fill = "Sedative") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(vjust = 10),
        plot.margin = margin(t = 50, r = 10, b = 10, l = 10)) +
  facet_wrap(~ sedative, ncol = 3, scales = "free_y")

# Smooth dose curves by admission dx (faceted by drug)
plot_sedative_dose_smooth_adm <-
  ggplot(sedative_daily |> filter(vent_day <= 20),
         aes(x = vent_day, y = total_dose, colour = admission_dx, fill = admission_dx)) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), clip = "off") +
  labs(x = "Ventilation Day", y = "Daily Dose (among recipients)",
       title = "Sedative Dose per Ventilation Day",
       subtitle = "By Admission Diagnosis",
       colour = "Admission Diagnosis", fill = "Admission Diagnosis") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold")) +
  facet_wrap(~ sedative, ncol = 3, scales = "free_y")

# Median + IQR ribbon (overall, faceted by drug)
plot_sedative_median_dose <-
  ggplot(sedative_daily_summary |> filter(vent_day <= 20),
         aes(x = vent_day, y = median_dose, colour = sedative, fill = sedative)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  geom_text(data = n_patients_sed_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  scale_colour_manual(values = sedative_colours) +
  scale_fill_manual(values = sedative_colours) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), clip = "off") +
  labs(x = "Ventilation Day", y = "Daily Dose — median + IQR (among recipients)",
       title = "Median Sedative Dose per Ventilation Day",
       subtitle = "Propofol & Midazolam in mg; Dexmedetomidine in mcg",
       colour = "Sedative", fill = "Sedative") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(vjust = 10),
        plot.margin = margin(t = 50, r = 10, b = 10, l = 10)) +
  facet_wrap(~ sedative, ncol = 3, scales = "free_y")

# Median + IQR by admission dx (faceted by drug)
plot_sedative_median_dose_adm <-
  ggplot(sedative_daily_summary_adm |> filter(vent_day <= 20),
         aes(x = vent_day, y = median_dose, colour = admission_dx, fill = admission_dx)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.1, colour = NA) +
  geom_line(linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), clip = "off") +
  labs(x = "Ventilation Day", y = "Median Daily Dose",
       title = "Median Sedative Dose per Ventilation Day",
       subtitle = "By Admission Diagnosis",
       colour = "Admission Diagnosis", fill = "Admission Diagnosis") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold")) +
  facet_wrap(~ sedative, ncol = 3, scales = "free_y")

# --- Plots: Boxplots ---

# Boxplot by vent day, faceted by drug (admission dx fill)
plot_sedative_boxplot_adm <-
  ggplot(sedative_daily |> filter(vent_day <= 20),
         aes(x = factor(vent_day), y = total_dose, fill = admission_dx)) +
  geom_boxplot(position = "dodge") +
  scale_x_discrete(breaks = as.character(seq(1, 20, by = 2))) +
  labs(x = "Ventilation Day", y = "Daily Dose",
       title = "Sedative Dose by Ventilation Day",
       subtitle = "By Admission Diagnosis",
       fill = "Admission Diagnosis") +
  theme_minimal() +
  theme(legend.position = "bottom",
        strip.text = element_text(face = "bold"),
        panel.grid.minor = element_blank()) +
  facet_wrap(~ sedative, ncol = 1, scales = "free_y")

# Day-grouped boxplot
sedative_grouped <- sedative_daily |>
  mutate(
    vent_day_group = case_when(
      vent_day <= 5  ~ "Days 1-5",
      vent_day <= 10 ~ "Days 6-10",
      vent_day <= 15 ~ "Days 11-15",
      vent_day <= 20 ~ "Days 16-20"),
    vent_day_group = factor(vent_day_group,
                            levels = c("Days 1-5", "Days 6-10",
                                       "Days 11-15", "Days 16-20"))) |>
  filter(!is.na(vent_day_group))

plot_sedative_boxplot_days <-
  ggplot(sedative_grouped,
         aes(x = factor(vent_day), y = total_dose, fill = sedative)) +
  geom_boxplot(position = "dodge") +
  scale_fill_manual(values = sedative_colours) +
  labs(x = "Ventilation Day", y = "Daily Dose",
       title = "Sedative Dose by Day Group",
       fill = "Sedative") +
  theme_minimal() +
  theme(strip.text = element_text(size = 11, face = "bold"),
        panel.grid.minor = element_blank()) +
  facet_wrap(~ vent_day_group, ncol = 2, scales = "free")
