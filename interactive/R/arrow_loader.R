# File: interactive/R/arrow_loader.R
# Provides lazy-loading of Parquet dataset via Arrow

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tidyr)   # for pivot_longer
})

# Option: If a unified dataset path is provided (e.g. via env var), use it
arrow_base <- Sys.getenv("TROMBAT_DATASET", unset = NA)
ds <- NULL
if (!is.na(arrow_base) && nzchar(arrow_base)) {
  # Open one Arrow dataset covering all series (partitioned by series)
  ds <- arrow::open_dataset(arrow_base, partitioning = "series")
}

# Helper function: load cycle-level summary (Q_charge, Q_discharge, CE) for given filters
ce_by_cycle <- function(series = NULL, cells = NULL, cycles = NULL) {
  # Determine the Arrow dataset to query
  # If a unified dataset is available, use it; otherwise combine selected series paths
  if (!is.null(ds)) {
    dataset <- ds
    if (!is.null(series)) {
      dataset <- dataset %>% filter(series %in% !!series)
    }
  } else {
    # Fall back to per-series directories defined in series_cfg
    validate(need(!is.null(series), "No series specified for Arrow data query."))
    # Open datasets for each selected series and combine
    paths <- vapply(series, function(s) series_cfg[[s]]$dir, FUN.VALUE = "")
    dataset <- arrow::open_dataset(paths, unify_schemas = TRUE)
    # (Note: if Parquet files don’t include a 'series' field, we assume each path is a single series)
  }
  
  # Apply cell filter (if cell keys provided, parse "Series||Label" format)
  if (!is.null(cells)) {
    # Extract labels (and series) from 'cells' keys if needed
    if (any(grepl("\\|\\|", cells))) {
      # cells are in format "SeriesName||CellLabel"
      cell_df <- as.data.frame(do.call(rbind, strsplit(cells, "\\|\\|")), 
                               stringsAsFactors = FALSE)
      colnames(cell_df) <- c("series", "label")
      dataset <- dataset %>% 
        filter(series %in% !!cell_df$series, label %in% !!cell_df$label)
    } else {
      dataset <- dataset %>% filter(label %in% !!cells)
    }
  }
  if (!is.null(cycles)) {
    dataset <- dataset %>% filter(cycle %in% !!cycles)
  }
  
  # Summarize to one row per cell-cycle: max charge/discharge capacity
  summary_df <- dataset %>%
    group_by(series, label, cycle) %>%
    summarise(Q_charge    = max(ah_cyc_charge_0, na.rm = TRUE),
              Q_discharge = max(ah_cyc_discharge_0, na.rm = TRUE),
              .groups = "drop") %>%
    collect()
  
  # Compute delta_Q and CE in R (Arrow can’t do ratio of two aggregated columns easily)
  summary_df <- summary_df %>%
    mutate(delta_Q_Ah = Q_charge - Q_discharge,
           CE = if_else(Q_charge > 0, Q_discharge / Q_charge, NA_real_))
  return(summary_df)
}

# Helper function: get long-format capacity (charge/discharge) per cycle
q_by_cycle <- function(series = NULL, cells = NULL, cycles = NULL, mode = c("Both", "Charge", "Discharge")) {
  mode <- match.arg(mode)
  # Start from the same summary data as CE:
  df <- ce_by_cycle(series = series, cells = cells, cycles = cycles)
  # Pivot to long format: one row per (cycle, type)
  q_df <- df %>%
    pivot_longer(cols = c(Q_charge, Q_discharge), names_to = "type", values_to = "Q") %>%
    mutate(type = factor(type, levels = c("Q_charge","Q_discharge"), labels = c("Charge","Discharge")))
  if (mode != "Both") {
    q_df <- filter(q_df, type == !!mode)  # filter only Charge or Discharge
  }
  return(q_df)
}

# (Optional) Helper for U–Q raw data: load all point data for selected filters
uq_data <- function(series = NULL, cells = NULL, cycles = NULL, mode = c("both","charge","discharge")) {
  if (!is.null(ds)) {
    dataset <- ds
    if (!is.null(series)) dataset <- dataset %>% filter(series %in% !!series)
  } else {
    validate(need(!is.null(series), "No series specified for Arrow data query."))
    paths <- vapply(series, function(s) series_cfg[[s]]$dir, FUN.VALUE = "")
    dataset <- arrow::open_dataset(paths, unify_schemas = TRUE)
  }
  # Apply filters similarly
  if (!is.null(cells)) {
    if (any(grepl("\\|\\|", cells))) {
      cell_df <- as.data.frame(do.call(rbind, strsplit(cells, "\\|\\|")), stringsAsFactors = FALSE)
      colnames(cell_df) <- c("series", "label")
      dataset <- dataset %>% filter(series %in% !!cell_df$series, label %in% !!cell_df$label)
    } else {
      dataset <- dataset %>% filter(label %in% !!cells)
    }
  }
  if (!is.null(cycles)) {
    dataset <- dataset %>% filter(cycle %in% !!cycles)
  }
  if (!is.null(mode) && mode != "both") {
    dataset <- dataset %>% filter(mode == !!mode)
  }
  # Collect the needed columns for U–Q plotting
  df <- dataset %>%
    select(series, label, cycle, mode, u_v, ah_cyc_charge_0, ah_cyc_discharge_0) %>%
    collect()
  return(df)
}
