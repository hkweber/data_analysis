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
idx_cells <- readr::read_csv(fs::path(base, "index_cells.csv"), show_col_types = FALSE)
idx_cells
idx_runs <- readr::read_csv(fs::path(base, "index_runs.csv"), show_col_types = FALSE)
idx_runs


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

part_path_TB53_run10 <- fs::path(
  tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  "series_4_parquet", "data",
  "series=4", "cell_id=TB53", "run_id=P10_20250725T175843", "mode=discharge", "abs_cycle_run=2"
)

ds_part <- arrow::open_dataset(part_path_TB53_run10, format = "parquet")
tb53_c1_dis_run10 <- ds_part %>% collect()

part_path_TB53_run19 <- fs::path(
  tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  "series_4_parquet", "data",
  "series=4", "cell_id=TB53", "run_id=P19_20250802T180833", "mode=discharge", "abs_cycle_run=2"
)

ds_part <- arrow::open_dataset(part_path_TB53_run19, format = "parquet")
tb53_c1_dis_run19 <- ds_part %>% collect()


library(ggplot2)
p <- ggplot(tb53_c1_dis_run19, aes(ah_cyc_discharge_0, u_v)) +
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


###
path <- fs::path(
  tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4"),
  "series_4_parquet", "data",
  "series=4", "cell_id=TB53", "run_id=P19_20250802T180833", "mode=discharge", "abs_cycle_run=2"
)

TB53 <- open_dataset(sources = path)

###
base <- tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES4") 

one_file <- fs::dir_ls(
  fs::path(base, "series_4_parquet","data", "series=4", "cell_id=TB53"),
  glob = "*.parquet", recurse = TRUE
)[1]

pf <- arrow::read_parquet(one_file)
names(pf)         # should include "t1_c"
head(pf$t1_c)

### S5 

base <- tbutils::get_env_dir("TROMBAT_DERIVED_DATA_SERIES5") 

one_file <- fs::dir_ls(
  fs::path(base, "series_5_parquet","data", "series=5"),
  glob = "*.parquet", recurse = TRUE
)[1]

pf <- arrow::read_parquet(one_file)
names(pf)         # should include "t1_c"
head(pf$t1_c)
pf


