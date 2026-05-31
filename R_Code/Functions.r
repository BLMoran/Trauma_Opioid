# Function for getting patient counts per day across three scenarios:
#   "ventilated"     - ventilated patients per vent_day (from vent_days)
#   "non_ventilated" - never-ventilated patients per icu_day (from ICU_days + data)
#   "overall_icu"    - all ICU patients per icu_day (from ICU_days)
#
# Arguments:
#   data      - patient-level data frame (one row per patient); used to identify
#               non-ventilated patients via is.na(MV_StartDate)
#   ICU_days  - expanded data frame with one row per patient per ICU calendar day,
#               containing at minimum: patient_id, icu_day (and group_var if used)
#   vent_days - expanded data frame with one row per patient per vent calendar day,
#               containing at minimum: patient_id, vent_day (and group_var if used)
#   group_var - optional string; column name to stratify counts by
#   max_day   - maximum day number to include (applied to both icu_day and vent_day)
patient_counts <- function(data, ICU_days = NULL, vent_days = NULL,
                           group_var = NULL, max_day = 20) {
  
  # Inner helper: count unique patients per day, optionally by group_var
  count_by_day <- function(df, day_col, scenario_name) {
    
    if (!is.null(group_var)) {
      df |>
        distinct(patient_id, .data[[day_col]], .data[[group_var]]) |>
        filter(.data[[day_col]] <= max_day) |>
        count(.data[[group_var]], .data[[day_col]], name = "n_patients") |>
        arrange(.data[[group_var]], .data[[day_col]]) |>
        rename_with(~ "day", all_of(day_col)) |>
        mutate(scenario  = scenario_name,
               day_label = paste0("Day ", day, " (N = ", n_patients, ")")) |>
        group_by(.data[[group_var]]) |>
        mutate(day_label = factor(day_label, levels = unique(day_label[order(day)]))) |>
        ungroup()
    } else {
      df |>
        distinct(patient_id, .data[[day_col]]) |>
        filter(.data[[day_col]] <= max_day) |>
        count(.data[[day_col]], name = "n_patients") |>
        arrange(.data[[day_col]]) |>
        rename_with(~ "day", all_of(day_col)) |>
        mutate(scenario  = scenario_name,
               day_label = paste0("Day ", day, " (N = ", n_patients, ")"),
               day_label = factor(day_label, levels = unique(day_label[order(day)])))
    }
  }
  
  results <- list()
  
  # Ventilated patients per vent_day
  if (!is.null(vent_days)) {
    results[["ventilated"]] <- count_by_day(vent_days, "vent_day", "ventilated")
  }
  
  if (!is.null(ICU_days)) {
    # Overall ICU patients per icu_day
    results[["overall_icu"]] <- count_by_day(ICU_days, "icu_day", "overall_icu")
    
    # Non-ventilated: ICU patients who were never mechanically ventilated
    non_vent_ids <- data |> filter(is.na(MV_StartDate)) |> pull(patient_id)
    results[["non_ventilated"]] <- ICU_days |>
      filter(patient_id %in% non_vent_ids) |>
      count_by_day("icu_day", "non_ventilated")
  }
  
  bind_rows(results)
}

# Function for Pain and Sedation Plotting
plot_pain_sed <- function(data,
                          type = c("pain", "sedation"),
                          fill_colors = NULL,
                          x_limits = c(1, 20),
                          y_limits = c(0, 100),
                          subtitle = NULL,
                          facet_var = NULL,
                          geom_text_size = 3,
                          n_label_vjust = -0.5) {
  
  
  # Match and validate type argument
  type <- match.arg(type)
  
  # Set defaults based on type
  if (type == "pain") {
    if (is.null(fill_colors)) {
      fill_colors <- c("None" = "#2ecc71",
                       "Mild" = "#f39c12",
                       "Moderate" = "#e67e22",
                       "Severe" = "#e74c3c")
    }
    cat_var <- "pain_cat"
    plot_title <- "Percentage of Time in Each Pain Category per Ventilation Day"
    legend_title <- "Pain Category"
  } else {
    if (is.null(fill_colors)) {
      fill_colors <- c("Awake" = "#2ecc71",
                       "Sedated" = "#f39c12",
                       "Unrousable" = "#e67e22",
                       "Agitated" = "#e74c3c")
    }
    cat_var <- "sed_cat"
    plot_title <- "Percentage of Time in Each Sedation Category per Ventilation Day"
    legend_title <- "Sedation Category"
  }
  
  # Prepare N per day (and per facet if needed)
  if (!is.null(facet_var)) {
    n_patients_df <- data |>
      dplyr:: distinct(dplyr::across(dplyr::all_of(c(facet_var, "vent_day", "n_patients"))))
    n_label_df <- data |>
      dplyr::distinct(dplyr::across(dplyr::all_of(facet_var))) |>
      dplyr::mutate(x = 0)
  } else {
    n_patients_df <- data |>
      dplyr::distinct(vent_day, n_patients)
    n_label_df <- data |>
      dplyr::slice(1) |>
      dplyr::mutate(x = 0.25)
  }
  
  p <- ggplot2::ggplot(data, ggplot2::aes(x = vent_day, y = percentage, fill = .data[[cat_var]])) +
    ggplot2::geom_col(position = "stack") +
    ggplot2::geom_text(
      ggplot2::aes(x = x, y = Inf, label = "N ="),
      data = n_label_df,
      vjust = n_label_vjust, size = geom_text_size, inherit.aes = FALSE) +
    ggplot2::geom_text(
      ggplot2:: aes(x = vent_day, y = Inf, label = n_patients),
      data = n_patients_df,
      vjust = n_label_vjust, size = geom_text_size, inherit.aes = FALSE) +
    ggplot2::scale_fill_manual(values = fill_colors, breaks = names(fill_colors)) +
    ggplot2::scale_y_continuous(
      breaks = seq(0, 100, by = 20),
      labels = function(x) paste0(x, "%"),
      expand = ggplot2::expansion(mult = c(0, 0))) +
    ggplot2::coord_cartesian(xlim = x_limits, ylim = y_limits, clip = "off") +
    ggplot2::labs(
      x = "Ventilation Day", y = "Percentage of Time (%)",
      title = plot_title,
      subtitle = subtitle, fill = legend_title) +
    ggplot2::theme_minimal() +
    ggplot2:: theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(vjust = 3.5),
      plot.margin = ggplot2::margin(t = 30, r = 10, b = 10, l = 10))
  
  # Add faceting
  if (!is.null(facet_var)) {
    p <- p + ggplot2::facet_wrap(as.formula(paste("~", facet_var))) +
      ggplot2:: theme(strip.text = ggplot2::element_text(margin = ggplot2::margin(b = 15)))
  }
  
  return(p)
}

# Function to save plots
save_plot <- function(plot, 
                      output_folder = "Visualisations",
                      subfolder = NULL,
                      width = 10, height = 6, dpi = 300, ...) {
  
  # Create file path
  if (!is.null(subfolder)) {
    full_path <- file.path(output_folder, subfolder)
  } else {
    full_path <- output_folder
  }
  
  # Create filename
  plot_name <- deparse(substitute(plot))
  filename <- paste0(plot_name, ".png")
  
  # Save plot
  ggsave(
    filename = file.path(full_path, filename),
    plot = plot,
    width = width,
    height = height,
    dpi = dpi
  )
  
  message("Saved:  ", file.path(full_path, filename))
}
