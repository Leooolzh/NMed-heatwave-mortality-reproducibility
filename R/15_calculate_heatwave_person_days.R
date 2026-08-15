############################################################################
# 25. Calculate heatwave person-day（HWD × population）
#。
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)

source("config/config.R")

options(scipen = 999)

# ==================== 1. File paths ====================
grid_HWD_file = file.path(
  intermediate_dir,
  "heatwave",
  "grid_HWdays_data.csv"
)

grid_pop_file = file.path(
  intermediate_dir,
  "population",
  "grid_pop.csv"
)

exposure_output_dir = file.path(
  intermediate_dir,
  "exposure"
)

dir.create(
  exposure_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

required_files = c(
  grid_HWD_file,
  grid_pop_file
)


# ==================== 2. read in data ====================
grid_HWD = read.csv(
  grid_HWD_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_pop = read.csv(
  grid_pop_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

year_columns = paste0("y", 1981:2020)

# ==================== 3. ====================
HWD_matrix = as.matrix(grid_HWD[, year_columns])
population_matrix = as.matrix(grid_pop[, year_columns])

storage.mode(HWD_matrix) = "numeric"
storage.mode(population_matrix) = "numeric"

person_day_matrix = HWD_matrix * population_matrix
colnames(person_day_matrix) = year_columns

grid_heatwave_person_days = bind_cols(
  reference_keys,
  as.data.frame(person_day_matrix)
)

# ==================== 4. provincial and national results ====================
grid_heatwave_person_days_long = grid_heatwave_person_days %>%
  pivot_longer(
    cols = all_of(year_columns),
    names_to = "Year",
    values_to = "heatwave_person_days"
  ) %>%
  mutate(Year = as.numeric(gsub("[^0-9]", "", Year)))

grid_population_long = grid_pop %>%
  pivot_longer(
    cols = all_of(year_columns),
    names_to = "Year",
    values_to = "population"
  ) %>%
  mutate(Year = as.numeric(gsub("[^0-9]", "", Year)))

province_heatwave_person_days = grid_heatwave_person_days_long %>%
  group_by(province, Year) %>%
  summarise(
    heatwave_person_days = sum(heatwave_person_days, na.rm = TRUE),
    .groups = "drop"
  )

nation_heatwave_person_days = grid_heatwave_person_days_long %>%
  group_by(Year) %>%
  summarise(
    heatwave_person_days = sum(heatwave_person_days, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    grid_population_long %>%
      group_by(Year) %>%
      summarise(
        population = sum(population, na.rm = TRUE),
        .groups = "drop"
      ),
    by = "Year"
  ) %>%
  mutate(
    population_weighted_HWD = heatwave_person_days / population
  )

# ==================== 5. Outputs ====================
write.csv(
  grid_heatwave_person_days,
  file.path(exposure_output_dir, "grid_HWexp_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  grid_heatwave_person_days_long,
  file.path(exposure_output_dir, "grid_heatwave_person_days_long.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  province_heatwave_person_days,
  file.path(exposure_output_dir, "province_heatwave_person_days.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  nation_heatwave_person_days,
  file.path(exposure_output_dir, "expo_all_nation.csv"),
  row.names = FALSE
)
