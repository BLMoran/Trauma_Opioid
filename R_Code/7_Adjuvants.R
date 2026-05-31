library(tidyverse)

# load data
dat_adjuvant <- readRDS("~/Documents/Research/Projects/Current Projects/Opioids in ICU Program/Trauma Opioid (RBWH)/Opioid_Trauma_RBWH/Data_Cleaned/dat_adjuvant.rds")

# --- Summary Tables ---

# Per-patient-day presence of each adjuvant type
adjuvant_daily <- dat_adjuvant |>
  group_by(patient_id, vent_day, adjuvant) |>
  summarise(
    admission_dx = first(admission_dx),
    received = TRUE,
    .groups = "drop"
  )

# Overall: % of ventilated patients receiving each adjuvant type by vent day
adjuvant_type_ventday <- mv_ventday |>
  distinct(patient_id, vent_day) |>
  crossing(adjuvant = unique(adjuvant_daily$adjuvant)) |>
  left_join(adjuvant_daily |> select(patient_id, vent_day, adjuvant, received),
            by = c("patient_id", "vent_day", "adjuvant")) |>
  mutate(received = replace_na(received, FALSE)) |>
  group_by(vent_day, adjuvant) |>
  summarise(n_received = sum(received), .groups = "drop") |>
  left_join(patient_counts_mv, by = "vent_day") |>
  mutate(
    pct = round(n_received / n_patients * 100, 1),
    adjuvant = factor(adjuvant, levels = c("Paracetamol", "Ketamine", "Gabapentinoids", "NSAIDs"))
  )

# By admission dx
adjuvant_type_ventday_adm <- mv_ventday |>
  distinct(patient_id, vent_day, admission_dx = broad_dx) |>
  crossing(adjuvant = unique(adjuvant_daily$adjuvant)) |>
  left_join(adjuvant_daily |> select(patient_id, vent_day, adjuvant, received),
            by = c("patient_id", "vent_day", "adjuvant")) |>
  mutate(received = replace_na(received, FALSE)) |>
  group_by(admission_dx, vent_day, adjuvant) |>
  summarise(n_received = sum(received), .groups = "drop") |>
  left_join(patient_counts_adm, by = c("admission_dx", "vent_day")) |>
  mutate(
    pct = round(n_received / n_patients * 100, 1),
    adjuvant = factor(adjuvant, levels = c("Paracetamol", "Ketamine", "Gabapentinoids", "NSAIDs"))
  )

# Binary received/not per patient-day-adjuvant (for smooth curves)
adjuvant_daily_binary <- mv_ventday |>
  distinct(patient_id, vent_day, admission_dx = broad_dx) |>
  crossing(adjuvant = unique(adjuvant_daily$adjuvant)) |>
  left_join(adjuvant_daily |> select(patient_id, vent_day, adjuvant, received),
            by = c("patient_id", "vent_day", "adjuvant")) |>
  mutate(
    received = as.numeric(replace_na(received, FALSE)),
    adjuvant = factor(adjuvant, levels = c("Paracetamol", "Ketamine", "Gabapentinoids", "NSAIDs"))
  )

# --- N-count helpers for annotations ---
n_patients_mv_df  <- adjuvant_type_ventday |> distinct(vent_day, n_patients)
n_patients_adm_df <- adjuvant_type_ventday_adm |> distinct(admission_dx, vent_day, n_patients)

# --- Colour palette ---
adjuvant_colours <- c(
  "Paracetamol"    = "#2ecc71",
  "Ketamine"       = "#3498db",
  "Gabapentinoids" = "#9b59b6",
  "NSAIDs"         = "#e67e22"
)

# --- Plots ---

# Line chart: % receiving each adjuvant by vent day (overall)
plot_adjuvant_type_ventday_line <-
  ggplot(adjuvant_type_ventday |> filter(vent_day <= 20),
         aes(x = vent_day, y = pct, colour = adjuvant)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  geom_text(data = n_patients_mv_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  scale_colour_manual(values = adjuvant_colours) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     breaks = seq(0, 100, by = 10)) +
  scale_x_continuous(breaks = seq(1, 20, by = 2)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Patients Receiving Adjuvant (%)",
    title = "Adjuvant Analgesic Use by Ventilation Day",
    colour = "Adjuvant"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10)
  )

# Faceted bar chart by day_label (days 1-10), matching plot_opioid_type_ventday_facet
# N is already embedded in the day_label facet titles (e.g. "Day 1 (N = 119)")
plot_adjuvant_type_ventday_facet <-
  ggplot(adjuvant_type_ventday |> filter(vent_day <= 10),
         aes(x = adjuvant, y = pct, fill = adjuvant)) +
  geom_col() +
  geom_text(aes(label = paste0(round(pct, 1), "%")),
            vjust = -0.5, size = 3) +
  scale_fill_manual(values = adjuvant_colours) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     breaks = seq(0, 100, by = 20)) +
  coord_cartesian(ylim = c(0, 110), clip = "off") +
  labs(
    x = "Adjuvant",
    y = "Patients Receiving (%)",
    title = "Adjuvant Analgesic Use",
    subtitle = "By Ventilation Day",
    fill = "Adjuvant"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_blank()) +
  facet_wrap(~ day_label, ncol = 5)

# Line chart: % receiving each adjuvant by vent day, by admission dx
plot_adjuvant_type_ventday_adm_line <-
  ggplot(adjuvant_type_ventday_adm |> filter(vent_day <= 20),
         aes(x = vent_day, y = pct, colour = adjuvant)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.5) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  geom_text(data = n_patients_adm_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  scale_colour_manual(values = adjuvant_colours) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     breaks = seq(0, 100, by = 20)) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 100), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Patients Receiving Adjuvant (%)",
    title = "Adjuvant Analgesic Use by Ventilation Day",
    subtitle = "By Admission Diagnosis",
    colour = "Adjuvant"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10), plot.subtitle = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10),
    panel.spacing.y = unit(3, "lines"),
    strip.text = element_text(margin = margin(t = 5, b = 15), vjust = 10, face = "bold")
  ) +
  facet_wrap(~ admission_dx, ncol = 2)

# Smooth prevalence curves (overall)
plot_adjuvant_smooth_overall <-
  ggplot(adjuvant_daily_binary |> filter(vent_day <= 20),
         aes(x = vent_day, y = received, colour = adjuvant, fill = adjuvant)) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"),
              formula = y ~ splines::ns(x, 4), se = TRUE, linewidth = 1.5, alpha = 0.15) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  geom_text(data = n_patients_mv_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  scale_colour_manual(values = adjuvant_colours) +
  scale_fill_manual(values = adjuvant_colours) +
  scale_y_continuous(labels = scales::percent_format(),
                     breaks = seq(0, 1, by = 0.2)) +
  scale_x_continuous(breaks = seq(1, 20, by = 2)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 1), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Probability of Receiving Adjuvant",
    title = "Adjuvant Analgesic Use Over Time",
    colour = "Adjuvant", fill = "Adjuvant"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10)
  )

# Smooth prevalence curves by admission dx, faceted by adjuvant type
plot_adjuvant_smooth_adm <-
  ggplot(adjuvant_daily_binary |> filter(vent_day <= 20),
         aes(x = vent_day, y = received, colour = admission_dx, fill = admission_dx)) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"),
              formula = y ~ splines::ns(x, 4), se = FALSE, linewidth = 1.2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  geom_text(data = n_patients_mv_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 2.5, inherit.aes = FALSE) +
  scale_y_continuous(labels = scales::percent_format(),
                     breaks = seq(0, 1, by = 0.2)) +
  scale_x_continuous(breaks = seq(1, 20, by = 4)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 1), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Probability of Receiving Adjuvant",
    title = "Adjuvant Analgesic Use Over Time",
    subtitle = "By Admission Diagnosis",
    colour = "Admission Diagnosis", fill = "Admission Diagnosis"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10), plot.subtitle = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10),
    panel.spacing.y = unit(3, "lines"),
    strip.text = element_text(margin = margin(t = 5, b = 15), vjust = 10, face = "bold")
  ) +
  facet_wrap(~ adjuvant, ncol = 2)

# --- Dose Over Time ---

# Daily dose per patient (among recipients)
paracetamol_daily <- dat_adjuvant |>
  filter(adjuvant == "Paracetamol") |>
  group_by(patient_id, vent_day, drug_label) |>
  summarise(
    admission_dx = first(admission_dx),
    daily_dose = sum(dose, na.rm = TRUE),
    .groups = "drop"
  )

ketamine_daily <- dat_adjuvant |>
  filter(adjuvant == "Ketamine") |>
  group_by(patient_id, vent_day, delivery) |>
  summarise(
    admission_dx = first(admission_dx),
    daily_dose = sum(dose, na.rm = TRUE),
    .groups = "drop"
  )

# Median + IQR summaries
paracetamol_daily_summary <- paracetamol_daily |>
  group_by(vent_day, drug_label) |>
  summarise(
    median_dose = median(daily_dose, na.rm = TRUE),
    q25 = quantile(daily_dose, 0.25, na.rm = TRUE),
    q75 = quantile(daily_dose, 0.75, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

ketamine_daily_summary <- ketamine_daily |>
  group_by(vent_day, delivery) |>
  summarise(
    median_dose = median(daily_dose, na.rm = TRUE),
    q25 = quantile(daily_dose, 0.25, na.rm = TRUE),
    q75 = quantile(daily_dose, 0.75, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

# N-count helpers for dose plots
# Paracetamol: total MV patients (context for denominator)
n_paracetamol_df <- paracetamol_daily_summary |>
  distinct(vent_day) |>
  left_join(n_patients_mv_df, by = "vent_day")

# Ketamine: n recipients (infusion only), to reflect actual denominator
n_ketamine_inf_df <- ketamine_daily_summary |>
  filter(delivery == "Infusion") |>
  select(vent_day, n)

# Paracetamol dose over time, split by IV vs oral
plot_paracetamol_dose_ventday <-
  ggplot(paracetamol_daily_summary |> filter(vent_day <= 20),
         aes(x = vent_day, y = median_dose, colour = drug_label, fill = drug_label)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1.5) +
  geom_point(size = 2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  geom_text(data = n_paracetamol_df,
            aes(x = vent_day, y = Inf, label = n_patients),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  scale_colour_manual(values = c("IV Paracetamol" = "#3498db", "Oral Paracetamol" = "#2ecc71")) +
  scale_fill_manual(values   = c("IV Paracetamol" = "#3498db", "Oral Paracetamol" = "#2ecc71")) +
  scale_y_continuous(breaks = seq(0, 4000, by = 1000),
                     labels = function(x) paste0(x, " mg")) +
  scale_x_continuous(breaks = seq(1, 20, by = 2)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 4500), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Daily Dose (mg)",
    title = "Paracetamol Dose per Ventilation Day",
    subtitle = "Median with IQR ribbon — among recipients only",
    colour = "Formulation", fill = "Formulation"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10)
  )

# Ketamine infusion dose over time (bolus excluded — too sparse for a trend)
# N = recipients of ketamine infusion on each day
plot_ketamine_dose_ventday <-
  ggplot(ketamine_daily_summary |> filter(vent_day <= 20, delivery == "Infusion"),
         aes(x = vent_day, y = median_dose)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), fill = "#3498db", alpha = 0.2) +
  geom_line(colour = "#3498db", linewidth = 1.5) +
  geom_point(colour = "#3498db", size = 2) +
  geom_text(aes(x = 0.25, y = Inf, label = "N ="),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  geom_text(data = n_ketamine_inf_df,
            aes(x = vent_day, y = Inf, label = n),
            vjust = -3, size = 3, inherit.aes = FALSE) +
  scale_y_continuous(breaks = seq(0, 400, by = 50),
                     labels = function(x) paste0(x, " mg")) +
  scale_x_continuous(breaks = seq(1, 20, by = 2)) +
  coord_cartesian(xlim = c(1, 20), ylim = c(0, 400), clip = "off") +
  labs(
    x = "Ventilation Day",
    y = "Daily Dose (mg)",
    title = "Ketamine Infusion Dose per Ventilation Day",
    subtitle = "Median with IQR ribbon — N = ketamine infusion recipients"
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(vjust = 10),
    plot.margin = margin(t = 50, r = 10, b = 10, l = 10)
  )
