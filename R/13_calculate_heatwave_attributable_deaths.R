############################################################################
# 23. Calculate heatwave-attributable deaths.
#
#
# m5-m9 correspond to daily mortality proportion in a given year (May-Sept)
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)

source("config/config.R")

options(scipen = 999)

# ==================== 1. File paths ====================
grid_pop_file = file.path(
  intermediate_dir,
  "population",
  "grid_pop.csv"
)

mort_rt_grid_file = file.path(
  raw_dir,
  "health",
  "mort_rt_grid_all.csv"
)

mort_prop_day_grid_file = file.path(
  included_dir,
  "national",
  "mort_prop_day_grid_all.csv"
)

AF1_grid_file = file.path(
  intermediate_dir,
  "AF",
  "AF1_grid.csv"
)

AF2_grid_file = file.path(
  intermediate_dir,
  "AF",
  "AF2_grid.csv"
)

AF3_grid_file = file.path(
  intermediate_dir,
  "AF",
  "AF3_grid.csv"
)

heatwave_output_dir = file.path(
  intermediate_dir,
  "heatwave"
)

grid_May_file = file.path(heatwave_output_dir, "grid_HWdays_May.csv")
grid_June_file = file.path(heatwave_output_dir, "grid_HWdays_June.csv")
grid_July_file = file.path(heatwave_output_dir, "grid_HWdays_July.csv")
grid_Aug_file = file.path(heatwave_output_dir, "grid_HWdays_Aug.csv")
grid_Sept_file = file.path(heatwave_output_dir, "grid_HWdays_Sept.csv")

AD_output_dir = file.path(
  intermediate_dir,
  "AN"
)

dir.create(
  AD_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

required_files = c(
  grid_pop_file,
  mort_rt_grid_file,
  mort_prop_day_grid_file,
  AF1_grid_file,
  AF2_grid_file,
  AF3_grid_file,
  grid_May_file,
  grid_June_file,
  grid_July_file,
  grid_Aug_file,
  grid_Sept_file
)

# ==================== 2. Read in and order ====================
grid_pop = read.csv(
  grid_pop_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

mort_rt_grid_all = read.csv(
  mort_rt_grid_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

mort_prop_day_grid_all = read.csv(
  mort_prop_day_grid_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

AF1_grid = read.csv(
  AF1_grid_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

AF2_grid = read.csv(
  AF2_grid_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

AF3_grid = read.csv(
  AF3_grid_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_data_MAY = read.csv(
  grid_May_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_data_JUNE = read.csv(
  grid_June_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_data_JULY = read.csv(
  grid_July_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_data_AUG = read.csv(
  grid_Aug_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_data_SEPT = read.csv(
  grid_Sept_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

# ==================== 3. Checks ====================
year_columns = paste0("y", 1981:2020)

required_grid_columns = c("lon", "lat", year_columns, "province")
required_rate_columns = c("province", "lon", "lat", year_columns)
required_fraction_columns = c("province", "lon", "lat", "m5", "m6", "m7", "m8", "m9")


input_row_counts = c(
  nrow(grid_pop),
  nrow(mort_rt_grid_all),
  nrow(mort_prop_day_grid_all),
  nrow(AF1_grid),
  nrow(AF2_grid),
  nrow(AF3_grid),
  nrow(grid_data_MAY),
  nrow(grid_data_JUNE),
  nrow(grid_data_JULY),
  nrow(grid_data_AUG),
  nrow(grid_data_SEPT)
)

reference_keys = grid_pop %>%
  select(province, lon, lat)

key_match = c(
  identical(reference_keys, mort_rt_grid_all %>% select(province, lon, lat)),
  identical(reference_keys, mort_prop_day_grid_all %>% select(province, lon, lat)),
  identical(reference_keys, AF1_grid %>% select(province, lon, lat)),
  identical(reference_keys, AF2_grid %>% select(province, lon, lat)),
  identical(reference_keys, AF3_grid %>% select(province, lon, lat)),
  identical(reference_keys, grid_data_MAY %>% select(province, lon, lat)),
  identical(reference_keys, grid_data_JUNE %>% select(province, lon, lat)),
  identical(reference_keys, grid_data_JULY %>% select(province, lon, lat)),
  identical(reference_keys, grid_data_AUG %>% select(province, lon, lat)),
  identical(reference_keys, grid_data_SEPT %>% select(province, lon, lat))
)


# ==================== 4. ====================
grid_pop_1 = as.matrix(grid_pop[, year_columns])
grid_mort_rt = as.matrix(mort_rt_grid_all[, year_columns])

grid_MAY = as.matrix(grid_data_MAY[, year_columns])
grid_JUNE = as.matrix(grid_data_JUNE[, year_columns])
grid_JULY = as.matrix(grid_data_JULY[, year_columns])
grid_AUG = as.matrix(grid_data_AUG[, year_columns])
grid_SEPT = as.matrix(grid_data_SEPT[, year_columns])

storage.mode(grid_pop_1) = "numeric"
storage.mode(grid_mort_rt) = "numeric"
storage.mode(grid_MAY) = "numeric"
storage.mode(grid_JUNE) = "numeric"
storage.mode(grid_JULY) = "numeric"
storage.mode(grid_AUG) = "numeric"
storage.mode(grid_SEPT) = "numeric"

m5 = as.numeric(mort_prop_day_grid_all$m5)
m6 = as.numeric(mort_prop_day_grid_all$m6)
m7 = as.numeric(mort_prop_day_grid_all$m7)
m8 = as.numeric(mort_prop_day_grid_all$m8)
m9 = as.numeric(mort_prop_day_grid_all$m9)

warm_season_heatwave_death_fraction =
  m5 * grid_MAY +
  m6 * grid_JUNE +
  m7 * grid_JULY +
  m8 * grid_AUG +
  m9 * grid_SEPT

# ==================== 5. attributable number AN ====================
AN_all_grid_values =
  grid_pop_1 *
  (grid_mort_rt * 0.001) *
  warm_season_heatwave_death_fraction *
  as.numeric(AF1_grid$HR)

AN_all_grid_low_values =
  grid_pop_1 *
  (grid_mort_rt * 0.001) *
  warm_season_heatwave_death_fraction *
  as.numeric(AF2_grid$lower)

AN_all_grid_upper_values =
  grid_pop_1 *
  (grid_mort_rt * 0.001) *
  warm_season_heatwave_death_fraction *
  as.numeric(AF3_grid$higher)

colnames(AN_all_grid_values) = 1981:2020
colnames(AN_all_grid_low_values) = 1981:2020
colnames(AN_all_grid_upper_values) = 1981:2020

AN_all_grid = bind_cols(
  reference_keys,
  as.data.frame(AN_all_grid_values)
)

AN_all_grid_low = bind_cols(
  reference_keys,
  as.data.frame(AN_all_grid_low_values)
)

AN_all_grid_upper = bind_cols(
  reference_keys,
  as.data.frame(AN_all_grid_upper_values)
)

# ==================== 6. Provincial and national all-cause AN ====================
AN_all_province = AN_all_grid %>%
  select(-lon, -lat) %>%
  pivot_longer(
    cols = -province,
    names_to = "year",
    values_to = "AN"
  )

AN_all_province_low = AN_all_grid_low %>%
  select(-lon, -lat) %>%
  pivot_longer(
    cols = -province,
    names_to = "year",
    values_to = "AN"
  )

AN_all_province_upper = AN_all_grid_upper %>%
  select(-lon, -lat) %>%
  pivot_longer(
    cols = -province,
    names_to = "year",
    values_to = "AN"
  )

AN_all_nation = AN_all_province %>%
  group_by(year) %>%
  summarise(
    Value = sum(AN, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Year = year)

AN_all_nation_low = AN_all_province_low %>%
  group_by(year) %>%
  summarise(
    Value = sum(AN, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Year = year)

AN_all_nation_upper = AN_all_province_upper %>%
  group_by(year) %>%
  summarise(
    Value = sum(AN, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Year = year)

AN_all_prov = AN_all_province %>%
  group_by(province, year) %>%
  summarise(
    n = n(),
    sum = sum(AN, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = sum
  )

AN_all_prov_lower = AN_all_province_low %>%
  group_by(province, year) %>%
  summarise(
    n = n(),
    sum = sum(AN, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = sum
  )

AN_all_prov_upper = AN_all_province_upper %>%
  group_by(province, year) %>%
  summarise(
    n = n(),
    sum = sum(AN, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = sum
  )

# ==================== 7. Output ====================
write.csv(
  AN_all_grid,
  file.path(AD_output_dir, "AN_all_grid.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  AN_all_grid_low,
  file.path(AD_output_dir, "AN_all_grid_low.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  AN_all_grid_upper,
  file.path(AD_output_dir, "AN_all_grid_upper.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  AN_all_nation,
  file.path(AD_output_dir, "AN_all_nation.csv"),
  row.names = FALSE
)
write.csv(
  AN_all_nation_low,
  file.path(AD_output_dir, "AN_all_nation_low.csv"),
  row.names = FALSE
)
write.csv(
  AN_all_nation_upper,
  file.path(AD_output_dir, "AN_all_nation_upper.csv"),
  row.names = FALSE
)
write.csv(
  AN_all_prov,
  file.path(AD_output_dir, "AN_all_prov.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  AN_all_prov_lower,
  file.path(AD_output_dir, "AN_all_prov_lower.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  AN_all_prov_upper,
  file.path(AD_output_dir, "AN_all_prov_upper.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
