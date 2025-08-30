library(fs)
library(readr)
library(arrow)
library(dplyr)

# Adjust the series you just processed:
series <- "4"

# Base folder created by the pipeline:
base <- fs::path(tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
                 paste0("series_", series, "_parquet"))

# 1) See the directory layout (partitions)
fs::dir_tree(base, recurse = 3)

# 2) Open the quick index and QC report
idx <- readr::read_csv(fs::path(base, "index.csv"), show_col_types = FALSE)
idx

qc <- fs::path(base, "qc_report.html")
if (file.exists(qc)) utils::browseURL(qc)


###--------

# Open the partitioned dataset
ds <- arrow::open_dataset(fs::path(base, "data"), format = "parquet")

# Schema (column names & types)
ds$schema

# Distinct cells that were written
ds %>% distinct(series, cell_id) %>% arrange(series, cell_id) %>% collect()

# How many rows per (series, cell)
ds %>% count(series, cell_id) %>% arrange(series, cell_id) %>% collect()

# Modes present (pause should be gone)
ds %>% count(mode) %>% collect()

# First few rows (lazy -> collect)
ds %>%
  select(series, cell_id, mode, abs_cycle_run, timestamp, u_v, i_a,
         ah_cyc_charge_0, ah_cyc_discharge_0) %>%
  slice_head(n = 12) %>%
  collect()

### ----
# Example: TB49, discharge, cycle 1
ds %>%
  filter(cell_id == "TB49", mode == "discharge", abs_cycle_run == 1) %>%
#  select(timestamp, u_v, i_a, ah_cyc_discharge_0) %>%
  slice_head(n = 10) %>% collect()

ds

###   

part_path <- fs::path(
  tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  "series_4_parquet", "data",
  "series=4", "cell_id=TB53", "run_id=P10_20250725T175843", "mode=discharge", "abs_cycle_run=2"
)

ds_part <- arrow::open_dataset(part_path, format = "parquet")
tb53_c1_dis <- ds_part %>% collect()

head(tb53_c1_dis)


library(ggplot2)
p <- ggplot(tb53_c1_dis, aes(ah_cyc_discharge_0, u_v)) +
  geom_point() +
  labs(x = "Q (Ah)", y = "U (V)", title = "TB53 · abs_cycle 2 · discharge") +
  theme_minimal()

p %>% plotly::ggplotly()


part_path <- fs::path(
  tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  "series_4_parquet", "data",
  "series=4", "cell_id=TB53", "run_id=P19_20250802T180833", "mode=discharge", "abs_cycle_run=2"
)

ds_part <- arrow::open_dataset(part_path, format = "parquet")
tb53_c1_dis <- ds_part %>% collect()

head(tb53_c1_dis)


library(ggplot2)
p <- ggplot(tb53_c1_dis, aes(ah_cyc_discharge_0, u_v)) +
  geom_point() +
  labs(x = "Q (Ah)", y = "U (V)", title = "TB53 · abs_cycle 2 · discharge") +
  theme_minimal()

p %>% plotly::ggplotly()
