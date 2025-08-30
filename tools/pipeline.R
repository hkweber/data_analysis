# pipeline.R  — strict Basytec reader → tidy → Parquet (+ QC) with encoding fix
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(lubridate)
  library(tidyr); library(janitor); library(arrow); library(fs)
  library(gt); library(htmltools)
})

# ── Config ────────────────────────────────────────────────────────────────────
# Typical German Basytec export: semicolon-delimited + comma decimals + Latin1
# Adjust these only if your raw files differ.
BASYTEC_DELIM    <- ","       # e.g. ";" or ","
BASYTEC_DECIMAL  <- "."       # e.g. "," or "."
BASYTEC_ENCODING <- "Latin1"  # Latin1/Windows-1252 handles "°" etc.

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# ── Helpers ───────────────────────────────────────────────────────────────────
parse_ids_from_filename <- function(path, fallback_series = NA_character_) {
  bn <- basename(path)
  tb <- stringr::str_match(bn, "MonocellTB\\s*(\\d+)")[,2]
  cell_id <- ifelse(is.na(tb), tools::file_path_sans_ext(bn), paste0("TB", tb))
  series  <- fallback_series %||% NA_character_
  list(cell_id = cell_id, series = series)
}

# compute_abs_cycle <- function(cyc_count) {
#   cyc <- suppressWarnings(as.integer(cyc_count))
#   n <- length(cyc); if (!n) return(integer())
#   abs <- integer(n); offset <- 0L; prev <- cyc[1]
#   abs[1] <- ifelse(is.na(cyc[1]), NA_integer_, cyc[1])
#   for (k in seq_len(n)[-1]) {
#     if (!is.na(prev) && !is.na(cyc[k]) && cyc[k] < prev) {
#       local_max <- suppressWarnings(max(cyc[seq_len(k-1)], na.rm = TRUE))
#       if (!is.finite(local_max)) local_max <- prev
#       offset <- offset + as.integer(local_max + 1L)
#     }
#     abs[k] <- ifelse(is.na(cyc[k]), NA_integer_, cyc[k] + offset)
#     prev <- cyc[k]
#   }
#   abs
# }
# compute_abs_cycle <- function(cyc_count) {
#   cyc <- suppressWarnings(as.integer(cyc_count))
#   n <- length(cyc); if (!n) return(integer())
#   
#   abs <- integer(n)
#   offset <- 0L
#   prev <- cyc[1]
#   abs[1] <- ifelse(is.na(cyc[1]), NA_integer_, cyc[1])
#   
#   for (k in 2:n) {
#     if (!is.na(prev) && !is.na(cyc[k]) && cyc[k] < prev) {
#       # bump by the max value reached in the *previous* run (NO +1)
#       local_max <- suppressWarnings(max(cyc[1:(k-1)], na.rm = TRUE))
#       if (!is.finite(local_max)) local_max <- prev
#       offset <- offset + as.integer(local_max)
#     }
#     abs[k] <- ifelse(is.na(cyc[k]), NA_integer_, cyc[k] + offset)
#     prev <- cyc[k]
#   }
#   abs
# }

# Every time cyc_count changes from the previous row, increment abs_cycle.
# If the first value isn't 1 we still start abs_cycle at 1 (just like your Python).
compute_abs_cycle <- function(cyc_count) {
  cyc <- suppressWarnings(as.integer(cyc_count))
  n <- length(cyc)
  if (!n) return(integer())
  
  abs <- integer(n)
  abs[1] <- 1L
  last <- cyc[1]
  
  for (k in 2:n) {
    # treat NA as "no change" to avoid spurious increments
    if (!is.na(cyc[k]) && !is.na(last) && cyc[k] != last) {
      abs[k] <- abs[k - 1] + 1L
    } else {
      abs[k] <- abs[k - 1]
    }
    last <- cyc[k]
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
read_basytec_standard <- function(path) {
  # 1) Read header lines with explicit encoding (handles "°" etc.)
  hdr <- readr::read_lines(path, n_max = 300,
                           locale = readr::locale(encoding = BASYTEC_ENCODING))
  hdr <- sub("^\ufeff", "", hdr)  # strip possible BOM
  
  # 2) Find "~ Start of Test:"
  i_start <- which(grepl("^\\s*~\\s*Start\\s+of\\s+Test\\s*:\\s*", hdr, ignore.case = TRUE))
  stopifnot(length(i_start) >= 1)
  start_str <- sub("^\\s*~\\s*Start\\s+of\\s+Test\\s*:\\s*", "", hdr[i_start[1]], ignore.case = TRUE)
  start_ts <- suppressWarnings(parse_date_time(
    start_str,
    orders = c("d.m.Y H:M:S","d.m.Y H:M","Y-m-d H:M:S","Y/m/d H:M:S","d.m.Y")
  ))
  stopifnot(!is.na(start_ts))
  
  # 3) Find "~DataSet,..." line
  i_head <- which(grepl("^\\s*~\\s*DataSet\\s*,", hdr, ignore.case = TRUE))
  stopifnot(length(i_head) >= 1)
  header_line <- sub("^\\s*~\\s*", "", hdr[i_head[1]])
  col_names <- strsplit(header_line, ",", fixed = TRUE)[[1]]
  
  # 4) Read the data block with fixed delimiter/decimal/encoding
  dat <- readr::read_delim(
    file           = path,
    delim          = BASYTEC_DELIM,
    skip           = i_head[1],          # skip header line itself
    col_names      = col_names,          # enforce canonical names
    show_col_types = FALSE,
    locale         = readr::locale(decimal_mark = BASYTEC_DECIMAL,
                                   encoding     = BASYTEC_ENCODING)
  )
  
  dat <- janitor::clean_names(dat)
  
  # REQUIRE only the essentials; the Ah-cyc columns are OPTIONAL
  need <- c("time_h","command","u_v","i_a","cyc_count")
  miss <- setdiff(need, names(dat))
  if (length(miss)) stop("Missing required columns: ", paste(miss, collapse = ", "))
  
  # Build POSIXct timestamp from "Start of Test" + time_h
  dat <- dat |>
    mutate(
      time_h    = suppressWarnings(as.numeric(time_h)),
      timestamp = start_ts + lubridate::dseconds(time_h * 3600)
    )
  
  dat
}

# Keep ALL measured columns; add canonical fields; (rows with pause are dropped, as before)
process_raw_file <- function(path, series_name = NA_character_) {
  message("• Reading: ", path)
  raw <- read_basytec_standard(path)
  ids <- parse_ids_from_filename(path, series_name)
  
  raw |>
    mutate(
      series      = ids$series,
      cell_id     = ids$cell_id,
      command_raw = command,
      mode        = derive_mode(command),
      cyc_count   = suppressWarnings(as.integer(cyc_count)),
      abs_cycle   = compute_abs_cycle(cyc_count)
    ) |>
    filter(mode != "pause", !is.na(timestamp)) |>
    # ⬇️ Order columns: canonical fields first, then EVERYTHING from raw
    select(series, cell_id, abs_cycle, mode, timestamp, dplyr::everything())
}

write_parquet_and_index <- function(df, out_base) {
  # ensure both the parent and the data/ subfolder exist
  fs::dir_create(out_base, recurse = TRUE)
  data_dir <- fs::path(out_base, "data")
  fs::dir_create(data_dir, recurse = TRUE)
  
  # write only Parquet files under data/
  arrow::write_dataset(
    df,
    path          = data_dir,                                  # ← stay with `path=` for broad Arrow compat
    format        = "parquet",
    partitioning  = c("series","cell_id","mode","abs_cycle"),
    existing_data_behavior = "overwrite"
  )
  
  # summary index stays at the parent folder
  idx <- df |>
    dplyr::summarise(
      n_rows   = dplyr::n(),
      n_cycles = dplyr::n_distinct(abs_cycle),
      t_min    = min(timestamp, na.rm = TRUE),
      t_max    = max(timestamp, na.rm = TRUE),
      n_charge = sum(mode == "charge"),
      n_dis    = sum(mode == "discharge"),
      .by = c(series, cell_id)
    ) |>
    dplyr::arrange(series, cell_id)
  
  idx_path <- fs::path(out_base, "index.csv")
  readr::write_csv(idx, idx_path)
  list(index = idx, index_path = idx_path)
}

write_qc_report <- function(idx_tbl, out_base) {
  qc <- idx_tbl %>%
    mutate(
      anomaly_no_charge = n_charge == 0,
      anomaly_no_dis    = n_dis == 0
    )
  
  # Pre-format datetimes to avoid locale/AM-PM replacement issues
  qc_fmt <- qc %>%
    mutate(
      t_min_chr = format(as.POSIXct(t_min, tz = "UTC"), "%Y-%m-%d %H:%M:%S"),
      t_max_chr = format(as.POSIXct(t_max, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
    ) %>%
    select(
      series, cell_id, n_rows, n_cycles,
      t_min = t_min_chr, t_max = t_max_chr,
      n_charge, n_dis, anomaly_no_charge, anomaly_no_dis
    )
  
  gt_tbl <- qc_fmt %>%
    gt::gt() %>%
    gt::tab_header(title = gt::md("**Derived dataset QC report**")) %>%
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

process_raw_folder <- function(input_dir, out_dir, series_name) {
  stopifnot(fs::dir_exists(input_dir))
  fs::dir_create(out_dir, recurse = TRUE)
  
  files <- fs::dir_ls(input_dir, regexp = "\\.(txt|csv)$", type = "file", recurse = FALSE)
  if (!length(files)) stop("No raw files found in: ", input_dir)
  
  all <- dplyr::bind_rows(lapply(files, process_raw_file, series_name = series_name))
  
  parquet_base <- fs::path(out_dir, paste0("series_", series_name, "_parquet"))
  idx_res <- write_parquet_and_index(all, parquet_base)
  qc_path <- write_qc_report(idx_res$index, parquet_base)
  
  message("\n✅ Done.",
          "\nParquet: ", parquet_base,
          "\nIndex:   ", idx_res$index_path,
          "\nQC:      ", qc_path)
  invisible(list(parquet_base = parquet_base, index = idx_res$index, qc = qc_path))
}

# ── Usage (example) ───────────────────────────────────────────────────────────
process_raw_folder(
  input_dir   = tbutils::get_env_dir("TROMBAT_RAW_DATA_SERIES4"),
  out_dir     = tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  series_name = "4"
)

