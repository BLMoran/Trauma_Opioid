library(tidyverse)

# Post-hospital-discharge opioid dispensing
# Source: PBS dispensing records stored wide in dat (Opioid/DaysPostDisch/DispDate/
# Strength/Quant/Form/Route columns, numbered 1-64 per patient)

# =============================================================================
# Data preparation
# =============================================================================

# Quant columns have mixed types across events — coerce all to character before pivoting
quant_cols <- dat |>
  select(starts_with("Quant_")) |>
  mutate(across(everything(), as.character))

opioid_postdc <- dat |>
  select(-starts_with("Quant_")) |>
  bind_cols(quant_cols) |>
  select(patient_id, admission_dx = broad_dx, HospitalDischargeDate,
         starts_with("Opioid_"), starts_with("DaysPostDisch_"),
         starts_with("DispDate_"), starts_with("Strength_"),
         starts_with("Quant_"), starts_with("Form_"), starts_with("Route_")) |>
  pivot_longer(
    -c(patient_id, admission_dx, HospitalDischargeDate),
    names_to  = c(".value", "event_num"),
    names_pattern = "([A-Za-z]+)_(\\d+)") |>
  mutate(event_num = as.integer(event_num)) |>
  filter(!is.na(Opioid), Opioid != "-") |>
  rename(drug = Opioid, days_post_dc = DaysPostDisch, disp_date = DispDate,
         strength = Strength, quant = Quant, form = Form, route = Route) |>
  mutate(
    quant = as.numeric(quant),
    drug  = if_else(drug == "parcetamol/codeine", "paracetamol/codeine", drug),
    drug_group = case_when(
      str_detect(drug, "oxycodone/naloxone")              ~ "Oxycodone/Naloxone",
      str_detect(drug, "oxycodone")                       ~ "Oxycodone",
      str_detect(drug, "tapentadol")                      ~ "Tapentadol",
      str_detect(drug, "buprenorphine/naloxone|Suboxone") ~ "Buprenorphine/Naloxone",
      str_detect(drug, "Subutex")                         ~ "Buprenorphine (Subutex)",
      str_detect(drug, "buprenorphine")                   ~ "Buprenorphine",
      str_detect(drug, "tramadol")                        ~ "Tramadol",
      str_detect(drug, "morphine")                        ~ "Morphine",
      str_detect(drug, "codeine")                         ~ "Codeine",
      str_detect(drug, "hydromorphone")                   ~ "Hydromorphone",
      TRUE ~ str_to_title(drug)),
    # Parse strength to mg for OME calculation
    strength_num  = as.numeric(str_extract(strength, "^[0-9.]+")),
    strength_unit = case_when(
      str_detect(strength, "mcg/hr") ~ "mcg_hr",
      str_detect(strength, "mcg")    ~ "mcg",
      str_detect(strength, "mg")     ~ "mg",
      TRUE                           ~ NA_character_),
    strength_mg = case_when(
      strength_unit == "mcg"    ~ strength_num / 1000,
      strength_unit == "mcg_hr" ~ strength_num / 1000,
      TRUE                      ~ strength_num),
    # OME conversion factors (approximate):
    #   Oxycodone oral        1 mg  = 1.5 mg OME
    #   Tapentadol            1 mg  = 0.4 mg OME
    #   Tramadol              1 mg  = 0.1 mg OME
    #   Morphine              1 mg  = 1.0 mg OME
    #   Hydromorphone         1 mg  = 5.0 mg OME
    #   Codeine               1 mg  = 0.15 mg OME
    #   Buprenorphine SL IR   1 mg  = 50 mg OME
    #   Buprenorphine TD patch: strength_num (mcg/hr) × 168 hr/week ÷ 1000 × 50
    #   Buprenorphine (Subutex) / Buprenorphine/Naloxone (Suboxone): 1 mg = 50 mg OME
    #   NOTE: Subutex/Suboxone are used for MOUD; their calculated OME overstates
    #   clinical effect due to buprenorphine's partial agonist ceiling effect.
    ome_per_unit = case_when(
      drug_group == "Oxycodone"              ~ strength_mg * 1.5,
      drug_group == "Oxycodone/Naloxone"     ~ strength_mg * 1.5,
      drug_group == "Tapentadol"             ~ strength_mg * 0.4,
      drug_group == "Tramadol"               ~ strength_mg * 0.1,
      drug_group == "Morphine"               ~ strength_mg * 1.0,
      drug_group == "Hydromorphone"          ~ strength_mg * 5.0,
      drug_group == "Codeine" & !str_detect(strength, "/") ~ strength_mg * 0.15,
      drug_group == "Codeine" &  str_detect(strength, "/") ~
        as.numeric(str_extract(strength, "(?<=/)[0-9.]+")) * 0.15,
      drug_group == "Buprenorphine" & strength_unit == "mcg"    ~ strength_mg * 50,
      drug_group == "Buprenorphine" & strength_unit == "mcg_hr" ~
        strength_num * 168 / 1000 * 50,
      drug_group == "Buprenorphine (Subutex)" ~ strength_mg * 50,
      drug_group == "Buprenorphine/Naloxone"  ~ strength_mg * 50,
      TRUE ~ NA_real_),
    total_ome     = ome_per_unit * quant,
    month_post_dc = ceiling(days_post_dc / 30))

# =============================================================================
# Summary tables
# =============================================================================

n_total <- n_distinct(dat$patient_id)

# Per-patient summary (recipients only)
first_disp <- opioid_postdc |>
  group_by(patient_id, admission_dx) |>
  summarise(
    n_dispensings = n(),
    days_to_first = min(days_post_dc, na.rm = TRUE),
    days_to_last  = max(days_post_dc, na.rm = TRUE),
    duration_days = days_to_last - days_to_first,
    n_drug_types  = n_distinct(drug_group),
    total_ome_all = sum(total_ome, na.rm = TRUE),
    .groups = "drop")

# Overall summary
postdc_summary <- tibble(
  total_patients       = n_total,
  n_any_opioid         = n_distinct(opioid_postdc$patient_id),
  pct_any_opioid       = round(n_distinct(opioid_postdc$patient_id) / n_total * 100, 1),
  median_dispensings   = median(first_disp$n_dispensings),
  iqr_dispensings      = paste0(quantile(first_disp$n_dispensings, 0.25),
                                "\u2013", quantile(first_disp$n_dispensings, 0.75)),
  median_days_to_first = median(first_disp$days_to_first, na.rm = TRUE),
  median_duration      = median(first_disp$duration_days, na.rm = TRUE))

# By admission dx
postdc_summary_adm <- dat |>
  select(patient_id, admission_dx = broad_dx) |>
  left_join(first_disp, by = c("patient_id", "admission_dx")) |>
  group_by(admission_dx) |>
  summarise(
    n_total            = n(),
    n_any_opioid       = sum(!is.na(n_dispensings)),
    pct_any_opioid     = round(n_any_opioid / n_total * 100, 1),
    median_dispensings = median(n_dispensings, na.rm = TRUE),
    iqr_dispensings    = paste0(quantile(n_dispensings, 0.25, na.rm = TRUE),
                                "\u2013", quantile(n_dispensings, 0.75, na.rm = TRUE)),
    median_days_first  = round(median(days_to_first, na.rm = TRUE)),
    median_duration    = round(median(duration_days, na.rm = TRUE)),
    median_total_ome   = round(median(total_ome_all, na.rm = TRUE)),
    .groups = "drop") |>
  arrange(desc(pct_any_opioid))

# Monthly proportion: % of ALL patients with any dispensing in each calendar month
month_prop <- expand.grid(patient_id = dat$patient_id, month_post_dc = 1:12) |>
  as_tibble() |>
  left_join(dat |> select(patient_id, admission_dx = broad_dx), by = "patient_id") |>
  left_join(
    opioid_postdc |>
      filter(month_post_dc >= 1, month_post_dc <= 12) |>
      distinct(patient_id, month_post_dc) |>
      mutate(dispensed = TRUE),
    by = c("patient_id", "month_post_dc")) |>
  mutate(dispensed = replace_na(dispensed, FALSE))

month_prop_overall <- month_prop |>
  group_by(month_post_dc) |>
  summarise(n_dispensed = sum(dispensed), n_total = n(),
            pct = round(n_dispensed / n_total * 100, 1), .groups = "drop")

month_prop_adm <- month_prop |>
  group_by(admission_dx, month_post_dc) |>
  summarise(n_dispensed = sum(dispensed), n_total = n(),
            pct = round(n_dispensed / n_total * 100, 1), .groups = "drop")

# Monthly OME (among recipients, months 1-12)
month_ome_overall <- opioid_postdc |>
  filter(month_post_dc >= 1, month_post_dc <= 12, !is.na(total_ome)) |>
  group_by(patient_id, admission_dx, month_post_dc) |>
  summarise(monthly_ome = sum(total_ome, na.rm = TRUE), .groups = "drop") |>
  right_join(
    expand.grid(patient_id = dat$patient_id, month_post_dc = 1:12) |>
      as_tibble() |>
      left_join(dat |> select(patient_id, admission_dx = broad_dx), by = "patient_id"),
    by = c("patient_id", "admission_dx", "month_post_dc")) |>
  mutate(monthly_ome = replace_na(monthly_ome, 0))

month_ome_summary <- month_ome_overall |>
  group_by(month_post_dc) |>
  summarise(
    median_ome     = median(monthly_ome),
    q25            = quantile(monthly_ome, 0.25),
    q75            = quantile(monthly_ome, 0.75),
    # Among recipients only (non-zero months)
    median_ome_rec = median(monthly_ome[monthly_ome > 0]),
    q25_rec        = quantile(monthly_ome[monthly_ome > 0], 0.25),
    q75_rec        = quantile(monthly_ome[monthly_ome > 0], 0.75),
    .groups = "drop")

month_ome_summary_adm <- month_ome_overall |>
  group_by(admission_dx, month_post_dc) |>
  summarise(
    median_ome     = median(monthly_ome),
    median_ome_rec = median(monthly_ome[monthly_ome > 0]),
    .groups = "drop")

# =============================================================================
# Colour palette
# =============================================================================

drug_colours <- c(
  "Tapentadol"              = "#3498db",
  "Oxycodone"               = "#2ecc71",
  "Oxycodone/Naloxone"      = "#27ae60",
  "Tramadol"                = "#e67e22",
  "Buprenorphine"           = "#9b59b6",
  "Buprenorphine/Naloxone"  = "#8e44ad",
  "Buprenorphine (Subutex)" = "#6c3483",
  "Codeine"                 = "#f39c12",
  "Morphine"                = "#e74c3c",
  "Hydromorphone"           = "#c0392b")

# =============================================================================
# Plots: Drug type frequency
# =============================================================================

plot_postdc_drug_freq <-
  ggplot(opioid_postdc |>
           count(drug_group) |>
           mutate(drug_group = fct_reorder(drug_group, n)),
         aes(y = drug_group, x = n, fill = drug_group)) +
  geom_col() +
  geom_text(aes(label = n), hjust = -0.3, size = 3.5) +
  scale_fill_manual(values = drug_colours) +
  coord_cartesian(xlim = c(0, 200)) +
  labs(x = "Number of Dispensing Events", y = NULL,
       title = "Post-Discharge Opioid Dispensing Events by Drug Type") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid.minor = element_blank())

plot_postdc_drug_freq_adm <-
  ggplot(opioid_postdc |>
           count(admission_dx, drug_group) |>
           mutate(drug_group = fct_reorder(drug_group, n, .fun = sum)),
         aes(y = drug_group, x = n, fill = drug_group)) +
  geom_col() +
  scale_fill_manual(values = drug_colours) +
  labs(x = "Number of Dispensing Events", y = NULL,
       title = "Post-Discharge Opioid Dispensing Events by Drug Type",
       subtitle = "By Admission Diagnosis") +
  theme_minimal() +
  theme(legend.position = "none",
        strip.text = element_text(face = "bold")) +
  facet_wrap(~ admission_dx, ncol = 2, scales = "free_x")

# =============================================================================
# Plots: Timing and prevalence
# =============================================================================

# Days to first dispensing
plot_postdc_days_first <-
  ggplot(first_disp, aes(x = days_to_first)) +
  geom_histogram(binwidth = 30, fill = "#3498db", colour = "white") +
  scale_x_continuous(breaks = seq(0, 400, by = 60),
                     labels = function(x) paste0(x, "d")) +
  labs(x = "Days Post-Discharge to First Dispensing", y = "Number of Patients",
       title = "Timing of First Post-Discharge Opioid Dispensing") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

# Rolling 30-day prevalence over 12 months
days_seq <- seq(0, 365, by = 7)
opioid_active <- map_dfr(days_seq, function(d) {
  tibble(
    day      = d,
    n_active = opioid_postdc |>
      filter(days_post_dc >= (d - 30), days_post_dc <= d) |>
      distinct(patient_id) |> nrow())
}) |>
  mutate(pct = n_active / n_total * 100)

plot_postdc_prevalence <-
  ggplot(opioid_active, aes(x = day, y = pct)) +
  geom_line(colour = "#3498db", linewidth = 1.2) +
  geom_area(fill = "#3498db", alpha = 0.15) +
  scale_x_continuous(breaks = seq(0, 365, by = 60),
                     labels = function(x) paste0(x, "d")) +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     breaks = seq(0, 100, by = 10)) +
  coord_cartesian(xlim = c(0, 365), ylim = c(0, 100)) +
  labs(x = "Days Post-Hospital Discharge",
       y = "Patients with Dispensing in Preceding 30 Days (%)",
       title = "Post-Discharge Opioid Dispensing Prevalence Over Time",
       subtitle = "Rolling 30-day window") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

# =============================================================================
# Plots: Monthly proportion
# =============================================================================

plot_postdc_month_prop <-
  ggplot(month_prop_overall, aes(x = month_post_dc, y = pct)) +
  geom_col(fill = "#3498db") +
  geom_text(aes(label = paste0(pct, "%")), vjust = -0.4, size = 3.5) +
  scale_x_continuous(breaks = 1:12, labels = paste0("M", 1:12)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(ylim = c(0, 35)) +
  labs(x = "Month Post-Discharge", y = "Patients with Any Dispensing (%)",
       title = "Proportion of Patients Receiving Opioid by Month Post-Discharge") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

plot_postdc_month_prop_adm <-
  ggplot(month_prop_adm, aes(x = month_post_dc, y = pct)) +
  geom_col(fill = "#3498db") +
  scale_x_continuous(breaks = c(1, 3, 6, 9, 12),
                     labels = paste0("M", c(1, 3, 6, 9, 12))) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(x = "Month Post-Discharge", y = "Patients with Any Dispensing (%)",
       title = "Opioid Dispensing by Month Post-Discharge",
       subtitle = "By Admission Diagnosis") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        strip.text = element_text(face = "bold")) +
  facet_wrap(~ admission_dx, ncol = 2)

# =============================================================================
# Plots: Duration
# =============================================================================

plot_postdc_duration_hist <-
  ggplot(first_disp, aes(x = duration_days)) +
  geom_histogram(binwidth = 30, fill = "#3498db", colour = "white") +
  scale_x_continuous(breaks = seq(0, 400, by = 60),
                     labels = function(x) paste0(x, "d")) +
  labs(x = "Duration (Days from First to Last Dispensing)", y = "Number of Patients",
       title = "Distribution of Post-Discharge Opioid Duration") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

plot_postdc_duration_adm <-
  ggplot(first_disp |>
           mutate(admission_dx = fct_reorder(admission_dx, duration_days,
                                             .fun = median, na.rm = TRUE)),
         aes(y = admission_dx, x = duration_days)) +
  geom_boxplot(fill = "#3498db", alpha = 0.7, outlier.alpha = 0.4) +
  scale_x_continuous(breaks = seq(0, 400, by = 60),
                     labels = function(x) paste0(x, "d")) +
  labs(x = "Duration (Days from First to Last Dispensing)", y = NULL,
       title = "Duration of Post-Discharge Opioid Use by Admission Diagnosis",
       subtitle = "Among recipients only") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

# =============================================================================
# Plots: Dispensing frequency
# =============================================================================

plot_postdc_n_disp <-
  ggplot(first_disp, aes(x = n_dispensings)) +
  geom_histogram(binwidth = 1, fill = "#3498db", colour = "white") +
  scale_x_continuous(breaks = seq(0, 60, by = 5)) +
  labs(x = "Number of Dispensing Events", y = "Number of Patients",
       title = "Post-Discharge Opioid Dispensing Events per Patient") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

plot_postdc_freq_adm <-
  ggplot(first_disp |>
           mutate(admission_dx = fct_reorder(admission_dx, n_dispensings,
                                             .fun = median, na.rm = TRUE)),
         aes(y = admission_dx, x = n_dispensings)) +
  geom_boxplot(fill = "#3498db", alpha = 0.7, outlier.alpha = 0.4) +
  scale_x_continuous(breaks = seq(0, 60, by = 5)) +
  labs(x = "Number of Dispensing Events", y = NULL,
       title = "Post-Discharge Opioid Dispensing Frequency by Admission Diagnosis",
       subtitle = "Among recipients only") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

# =============================================================================
# Plots: Approximate OME
# =============================================================================

# Median + IQR among recipients, by month (overall)
plot_postdc_ome_month <-
  ggplot(month_ome_summary, aes(x = month_post_dc)) +
  geom_ribbon(aes(ymin = q25_rec, ymax = q75_rec), fill = "#3498db", alpha = 0.2) +
  geom_line(aes(y = median_ome_rec), colour = "#3498db", linewidth = 1.4) +
  geom_point(aes(y = median_ome_rec), colour = "#3498db", size = 2.5) +
  scale_x_continuous(breaks = 1:12, labels = paste0("M", 1:12)) +
  scale_y_continuous(labels = function(x) paste0(x, " mg")) +
  labs(x = "Month Post-Discharge", y = "Total OME (mg)",
       title = "Approximate Monthly Opioid Load Post-Discharge",
       subtitle = "Median + IQR among recipients — OME values are approximate;\n
       Subutex/Suboxone OME overstated due to buprenorphine partial agonist ceiling") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())

# Median OME by month, faceted by admission dx
plot_postdc_ome_month_adm <-
  ggplot(month_ome_summary_adm |> filter(!is.na(median_ome_rec)),
         aes(x = month_post_dc, y = median_ome_rec)) +
  geom_line(colour = "#3498db", linewidth = 1.1) +
  geom_point(colour = "#3498db", size = 1.8) +
  scale_x_continuous(breaks = c(1, 3, 6, 9, 12),
                     labels = paste0("M", c(1, 3, 6, 9, 12))) +
  scale_y_continuous(labels = function(x) paste0(x, " mg")) +
  labs(x = "Month Post-Discharge", y = "Median OME Among Recipients (mg)",
       title = "Approximate Monthly Opioid Load Post-Discharge",
       subtitle = "By Admission Diagnosis — median among recipients only") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold")) +
  facet_wrap(~ admission_dx, ncol = 2, scales = "free_y")

# Prevalence by admission diagnosis (summary bar)
plot_postdc_prev_adm <-
  ggplot(postdc_summary_adm |>
           mutate(admission_dx = fct_reorder(admission_dx, pct_any_opioid)),
         aes(y = admission_dx, x = pct_any_opioid)) +
  geom_col(fill = "#3498db") +
  geom_text(aes(label = paste0(pct_any_opioid, "% (", n_any_opioid, "/", n_total, ")")),
            hjust = -0.1, size = 3.5) +
  scale_x_continuous(labels = function(x) paste0(x, "%")) +
  coord_cartesian(xlim = c(0, 110)) +
  labs(y = NULL, x = "Patients Receiving Post-Discharge Opioid (%)",
       title = "Post-Discharge Opioid Prevalence by Admission Diagnosis") +
  theme_minimal() +
  theme(panel.grid.minor = element_blank())
