# pipeline.R  — Basytec → tidy (run-aware) → Parquet (+ QC)
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(lubridate)
  library(tidyr); library(janitor); library(arrow); library(fs)
  library(gt); library(htmltools); library(purrr)
})

# ── Config ────────────────────────────────────────────────────────────────────
# Typical German Basytec export: comma-delimited + dot decimals + Latin1
BASYTEC_DELIM    <- ","       # change to ";" if you see semicolons in data rows
BASYTEC_DECIMAL  <- "."       # change to "," if decimals use comma
BASYTEC_ENCODING <- "Latin1"  # Windows-1252/Latin1 handles "°" etc.

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# ── Helpers ───────────────────────────────────────────────────────────────────
parse_ids_from_filename <- function(path, fallback_series = NA_character_) {
  bn <- basename(path)
  tb <- stringr::str_match(bn, "MonocellTB\\s*(\\d+)")[,2]
  cell_id <- ifelse(is.na(tb), tools::file_path_sans_ext(bn), paste0("TB", tb))
  series  <- fallback_series %||% NA_character_
  list(cell_id = cell_id, series = series)
}

# FIXED: absolute cycle within *one segment* (between resets)
# We track the current segment's max and reset it when a drop is seen.
compute_abs_cycle <- function(cyc_count) {
  cyc <- suppressWarnings(as.integer(cyc_count))
  n <- length(cyc)
  if (!n) return(integer())
  
  abs     <- integer(n)
  offset  <- 0L
  seg_max <- ifelse(is.na(cyc[1]), 1L, cyc[1])
  abs[1]  <- ifelse(is.na(cyc[1]), NA_integer_, cyc[1])
  
  for (k in 2:n) {
    if (!is.na(cyc[k]) && !is.na(cyc[k-1]) && cyc[k] < cyc[k-1]) {
      # reset detected → advance by the segment's max then start a new segment
      offset  <- offset + seg_max
      seg_max <- cyc[k]
    } else {
      # update segment max within the current run segment
      if (is.finite(cyc[k])) seg_max <- max(seg_max, cyc[k], na.rm = TRUE)
    }
    abs[k] <- ifelse(is.na(cyc[k]), NA_integer_, cyc[k] + offset)
  }
  abs
}

derive_mode <- function(command_raw) {
  x <- toupper(trimws(as.character(command_raw)))
  dplyr::case_when(
    grepl("PAUSE|REST|IDLE", x) ~ "pause",
    grepl("DISCHARGE",       x) ~ "discharge",
    grepl("CHARGE|CCCV|CVCHARGE|CCCHARGE|CP CHARGE", x) ~ "charge",
    TRUE ~ "other"
  )
}

# Robust, encoding-aware Basytec header + table reader
# RETURNS: list(data = <tibble>, meta = <list>)
read_basytec_standard <- function(path) {
  # 1) Read header lines with explicit encoding
  hdr <- readr::read_lines(path, n_max = 300,
                           locale = readr::locale(encoding = BASYTEC_ENCODING))
  hdr <- sub("^\ufeff", "", hdr)  # strip possible BOM
  
  # Grab common header fields (robust to spaces/case)
  take <- function(tag) {
    i <- which(grepl(paste0("^\\s*~\\s*", tag, "\\s*:\\s*"), hdr, ignore.case = TRUE))
    if (!length(i)) return(NA_character_)
    sub(paste0("^\\s*~\\s*", tag, "\\s*:\\s*"), "", hdr[i[1]], ignore.case = TRUE)
  }
  start_str   <- take("Start\\s+of\\s+Test")
  end_str     <- take("End\\s+of\\s+Test")
  testplan    <- take("Testplan")
  test_name   <- take("Name\\s+of\\s+Test")
  channel     <- take("Testchannel")
  operator_t  <- take("Operator\\s*\\(Test\\)")
  operator_dc <- take("Operator\\s*\\(Data\\s+converting\\)")
  
  start_ts <- suppressWarnings(parse_date_time(
    start_str,
    orders = c("d.m.Y H:M:S","d.m.Y H:M","Y-m-d H:M:S","Y/m/d H:M:S","d.m.Y")
  ))
  end_ts <- suppressWarnings(parse_date_time(
    end_str,
    orders = c("d.m.Y H:M:S","d.m.Y H:M","Y-m-d H:M:S","Y/m/d H:M:S","d.m.Y")
  ))
  stopifnot(!is.na(start_ts))  # we rely on this
  
  # Plan label like "P10", "P19" (first occurrence)
  plan_id <- {
    m <- stringr::str_match(testplan, "(P\\d+)")[,2]
    ifelse(is.na(m), NA_character_, m)
  }
  # Compose a stable run_id (plan + start_ts or fallback to file hash)
  run_id <- if (!is.na(plan_id)) {
    paste0(plan_id, "_", format(start_ts, "%Y%m%dT%H%M%S"))
  } else {
    paste0("RUN_", digest::digest(paste0(path, start_ts)))
  }
  
  # 2) Find header row "~DataSet,..." and its column names (always comma-separated)
  i_head <- which(grepl("^\\s*~\\s*DataSet\\s*,", hdr, ignore.case = TRUE))
  stopifnot(length(i_head) >= 1)
  header_line <- sub("^\\s*~\\s*", "", hdr[i_head[1]])
  col_names   <- strsplit(header_line, ",", fixed = TRUE)[[1]]
  
  # 3) Read the data block with configured delimiter/decimal/encoding
  dat <- readr::read_delim(
    file           = path,
    delim          = BASYTEC_DELIM,
    skip           = i_head[1],          # skip header line itself
    col_names      = col_names,          # enforce canonical names
    show_col_types = FALSE,
    locale         = readr::locale(decimal_mark = BASYTEC_DECIMAL,
                                   encoding     = BASYTEC_ENCODING)
  ) %>% janitor::clean_names()
  
  need <- c("time_h","command","u_v","i_a",
            "ah_cyc_charge_0","ah_cyc_discharge_0","cyc_count")
  miss <- setdiff(need, names(dat))
  if (length(miss)) stop("Missing required columns: ", paste(miss, collapse = ", "))
  
  dat <- dat %>%
    mutate(
      time_h    = suppressWarnings(as.numeric(time_h)),
      timestamp = start_ts + lubridate::dseconds(time_h * 3600)
    )
  
  list(
    data = dat,
    meta = list(
      test_name    = test_name,
      testplan     = testplan,
      plan_id      = plan_id,
      run_id       = run_id,
      run_start_ts = start_ts,
      run_end_ts   = end_ts,
      channel      = channel,
      operator_t   = operator_t,
      operator_dc  = operator_dc
    )
  )
}
# keeps all cols

process_raw_file <- function(path, series_name = NA_character_) {
  message("• Reading: ", path)
  rs  <- read_basytec_standard(path)   # <- list(data, meta)
  dat <- rs$data
  met <- rs$meta
  ids <- parse_ids_from_filename(path, series_name)
  
  dat <- dat %>%
    # add derived + id columns, but DO NOT drop existing columns
    mutate(
      series        = ids$series,
      cell_id       = ids$cell_id,
      command_std   = toupper(trimws(command)),        # keep raw `command` intact
      mode          = derive_mode(command),
      cyc_count     = suppressWarnings(as.integer(cyc_count)),
      abs_cycle     = compute_abs_cycle(cyc_count),    # your local cycle
      run_id        = met$run_id,
      plan_id       = met$plan_id,
      run_start_ts  = met$run_start_ts,
      run_end_ts    = met$run_end_ts
    ) %>%
    # drop only the rows you truly don't need; keep all columns
    # filter(mode != "pause", !is.na(timestamp)) %>%
    filter(!is.na(timestamp)) %>%
    # just reorder for convenience; KEEP everything else
    relocate(
      series, cell_id, run_id, plan_id, abs_cycle, mode, timestamp,
      .before = 1
    )
  
  dat
}

# After binding all runs, compute abs_cycle_global per (series, cell_id)
add_abs_cycle_global <- function(df) {
  # max cycle per run
  run_max <- df %>%
    summarise(max_run = max(abs_cycle, na.rm = TRUE),
              .by = c(series, cell_id, run_id, run_start_ts)) %>%
    arrange(series, cell_id, run_start_ts) %>%
    group_by(series, cell_id) %>%
    mutate(offset_before = lag(cumsum(coalesce(max_run, 0L)), default = 0L)) %>%
    ungroup() %>%
    select(series, cell_id, run_id, offset_before)
  
  df %>%
    left_join(run_max, by = c("series","cell_id","run_id")) %>%
    mutate(abs_cycle_global = abs_cycle + coalesce(offset_before, 0L)) %>%
    select(-offset_before)
}

# Write Parquet under .../data/ with partitions including run_id + abs_cycle
write_parquet_and_indices <- function(df, out_base) {
  fs::dir_create(out_base, recurse = TRUE)
  data_dir <- fs::path(out_base, "data")
  fs::dir_create(data_dir, recurse = TRUE)
  
  arrow::write_dataset(
    df,
    path         = data_dir,
    format       = "parquet",
    partitioning = c("series","cell_id","run_id","mode","abs_cycle"),
    existing_data_behavior = "overwrite"
  )
  
  # Per-run index
  idx_runs <- df %>%
    summarise(
      n_rows    = dplyr::n(),
      n_cycles  = dplyr::n_distinct(abs_cycle),
      t_min     = min(timestamp, na.rm = TRUE),
      t_max     = max(timestamp, na.rm = TRUE),
      has_chg   = any(mode == "charge"),
      has_dis   = any(mode == "discharge"),
      .by = c(series, cell_id, plan_id, run_id, run_start_ts, run_end_ts)
    ) %>%
    arrange(series, cell_id, run_start_ts)
  
  # Per-cell summary (aggregate runs)
  idx_cells <- idx_runs %>%
    summarise(
      runs       = dplyr::n(),
      rows_total = sum(n_rows),
      cycles_tot = sum(n_cycles),
      first_run  = min(run_start_ts, na.rm = TRUE),
      last_run   = max(run_end_ts,   na.rm = TRUE),
      .by = c(series, cell_id)
    ) %>%
    arrange(series, cell_id)
  
  readr::write_csv(idx_runs,  fs::path(out_base, "index_runs.csv"))
  readr::write_csv(idx_cells, fs::path(out_base, "index_cells.csv"))
  list(idx_runs = idx_runs, idx_cells = idx_cells,
       runs_csv = fs::path(out_base, "index_runs.csv"),
       cells_csv = fs::path(out_base, "index_cells.csv"))
}

write_qc_report <- function(idx_runs, out_base) {
  qc <- idx_runs %>%
    mutate(
      anomaly_no_charge = !has_chg,
      anomaly_no_dis    = !has_dis
    ) %>%
    mutate(
      t_min_chr = format(as.POSIXct(t_min, tz = "UTC"), "%Y-%m-%d %H:%M:%S"),
      t_max_chr = format(as.POSIXct(t_max, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
    ) %>%
    select(
      series, cell_id, plan_id, run_id,
      n_rows, n_cycles,
      t_min = t_min_chr, t_max = t_max_chr,
      has_chg, has_dis, anomaly_no_charge, anomaly_no_dis
    )
  
  gt_tbl <- qc %>%
    gt::gt() %>%
    gt::tab_header(title = gt::md("**Derived dataset QC report (per run)**")) %>%
    gt::tab_style(
      style = list(gt::cell_fill(color = "#fff3cd")),
      locations = gt::cells_body(
        columns = c(anomaly_no_charge, anomaly_no_dis),
        rows = anomaly_no_charge | anomaly_no_dis
      )
    )
  
  html <- htmltools::as.tags(gt_tbl)
  out  <- fs::path(out_base, "qc_report.html")
  htmltools::save_html(html, file = out)
  out
}

# Driver: process every raw .txt in a folder
process_raw_folder <- function(input_dir, out_dir, series_name) {
  stopifnot(fs::dir_exists(input_dir))
  fs::dir_create(out_dir, recurse = TRUE)
  
  files <- fs::dir_ls(input_dir, regexp = "\\.(txt|csv)$", type = "file", recurse = FALSE)
  if (!length(files)) stop("No raw files found in: ", input_dir)
  
  all <- dplyr::bind_rows(lapply(files, process_raw_file, series_name = series_name)) %>%
    add_abs_cycle_global()
  
  parquet_base <- fs::path(out_dir, paste0("series_", series_name, "_parquet"))
  idx_res <- write_parquet_and_indices(all, parquet_base)
  qc_path <- write_qc_report(idx_res$idx_runs, parquet_base)
  
  message("\n✅ Done.",
          "\nParquet: ", parquet_base,
          "\nIndex (runs):  ", idx_res$runs_csv,
          "\nIndex (cells): ", idx_res$cells_csv,
          "\nQC:      ", qc_path)
  invisible(list(parquet_base = parquet_base,
                 idx_runs = idx_res$idx_runs,
                 idx_cells = idx_res$idx_cells,
                 qc = qc_path))
}

# ── Usage (example) ───────────────────────────────────────────────────────────
process_raw_folder(
  input_dir   = tbutils::get_env_dir("TROMBAT_RAW_DATA_SERIES4"),
  out_dir     = tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  series_name = "4"
)
process_raw_folder(
  input_dir   = tbutils::get_env_dir("TROMBAT_RAW_DATA_SERIES5"),
  out_dir     = tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES5"),
  series_name = "5"
)
