# heatmap_template.R

library(tidyverse)
library(jsonlite)
library(lubridate)

# The API requires this specific function name to execute
run_analysis <- function(context) {

  print("Dissolved Oxygen Plot: Input Parameters received:")
  print(context)
  
  # --- PATH RESOLUTION ---
  # These come from the 'mnts' list defined in api.R
  input_folderpath      <- context$input
  output_directory_path <- context$output
  
  # Derive profile folder name from context if provided, otherwise from input folder name
  profile_name <- if (!is.null(context$profile_id) && nzchar(context$profile_id)) {
    context$profile_id
  } else {
    basename(normalizePath(input_folderpath, mustWork = FALSE))
  }
  
  profile_output_dir <- file.path(output_directory_path, profile_name)
  dir.create(profile_output_dir, recursive = TRUE, showWarnings = FALSE)
  
  message(paste("Starting Heatmap Generation. Input:", input_folderpath))
  message(paste("Output Profile Directory:", profile_output_dir))
  
  # --- FILE DISCOVERY ---
  # Sort files deterministically to avoid OS/filesystem ordering differences
  all_files <- sort(list.files(
    path = input_folderpath,
    pattern = "\\.csv$",
    full.names = TRUE,
    recursive = TRUE
  ))
  
  if (length(all_files) == 0) {
    stop("No files found matching the naming pattern in the input mount.")
  }
  
  # --- FILENAME PARSING ---
  # Updated regex and substring logic to cleanly parse YYYYMMDD formats
  file_registry <- data.frame(full_path = all_files, stringsAsFactors = FALSE) %>%
    mutate(
      file_name = basename(full_path),
      date_string = str_extract(file_name, "\\d{8}"), # Extracts 8 consecutive digits (YYYYMMDD)
      month_id = paste0(substr(date_string, 1, 4), "-", substr(date_string, 5, 6)) # Transforms YYYYMMDD to YYYY-MM
    ) %>%
    filter(!is.na(date_string) & nchar(date_string) == 8) %>%
    arrange(month_id, file_name, full_path)

  unique_months <- sort(unique(file_registry$month_id))

  # --- PROCESSING LOOP ---
  for (current_month in unique_months) {
    
    plot_filename    <- paste0("DO_Heatmap_", current_month, ".png")
    csv_filename     <- paste0("DO_Heatmap_", current_month, ".csv")
    
    plot_dir <- file.path(profile_output_dir, "heatmap")
    csv_dir  <- file.path(profile_output_dir, "tables")
    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
    dir.create(csv_dir, recursive = TRUE, showWarnings = FALSE)
    plot_destination <- file.path(plot_dir, plot_filename)
    csv_destination  <- file.path(csv_dir, csv_filename)
    
    # Idempotency Check (requires both PNG and CSV to exist before skipping)
    if (file.exists(plot_destination) && file.exists(csv_destination)) {
      message(paste("Skipping", current_month, "- Map and CSV already exist."))
      next
    }
    
    message(paste("Processing month:", current_month))
    
    # Aggregate Data in deterministic file order
    monthly_data <- file_registry %>% 
      filter(month_id == current_month) %>% 
      arrange(file_name, full_path) %>%
      pull(full_path) %>%
      map_df(~read_csv(.x, show_col_types = FALSE))
    
    if (nrow(monthly_data) == 0) next
    
    # Summarize and enforce consistent column and row ordering
    summary_stats <- monthly_data %>%
      group_by(latitude, longitude) %>%
      summarize(
        avg_dissolved_oxygen = mean(dissolved_oxygen_count, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      select(latitude, longitude, avg_dissolved_oxygen) %>%
      arrange(latitude, longitude)
    
    # Export Heatmap Data CSV
    write_csv(summary_stats, csv_destination)
    
    # Plotting
    heatmap_plot <- ggplot(summary_stats, aes(x = longitude, y = latitude, fill = avg_dissolved_oxygen)) +
      geom_tile() +
      scale_fill_viridis_c(option = "mako") +
      labs(
        title = paste("Average Dissolved Oxygen:", current_month),
        subtitle = paste("Job ID:", context$job_id),
        x = "Longitude", y = "Latitude"
      ) +
      theme_minimal()
    
    ggsave(plot_destination, plot = heatmap_plot, width = 10, height = 8, dpi = 300, bg = "white")
  }
  
  message("Heatmap generation sequence finalized.")
}

print("Script loaded successfully. Awaiting execution.")