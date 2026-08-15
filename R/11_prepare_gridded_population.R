############################################################################
# 21. Gridded population data.

############################################################################

rm(list = ls())
gc()

library(ncdf4)
library(dplyr)
library(tidyr)

source("config/config.R")

options(scipen = 999)

# ==================== 1. File path ====================
population_file = file.path(
  raw_dir,
  "population",
  "global_demographics_1950_2020_reorder.nc"
)

grid_reference_file = file.path(
  included_dir,
  "national",
  "grid_to_province_reference.csv"
)

na_ditu_file = file.path(
  included_dir,
  "maps",
  "na_ditu.csv"
)

population_output_dir = file.path(
  intermediate_dir,
  "population"
)

dir.create(
  population_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

required_files = c(
  population_file,
  grid_reference_file,
  na_ditu_file
)

missing_files = required_files[!file.exists(required_files)]


# ==================== 2. Read in demographic data ====================
global_pop = nc_open(population_file)

lon = ncvar_get(global_pop, "lon")
lat = ncvar_get(global_pop, "lat")
year = ncvar_get(global_pop, "year")
pop = ncvar_get(global_pop, "demographic_totals")

nc_close(global_pop)

# ==================== 3. Wide format ====================
pop_yr_matrix = matrix(
  pop_array1_new,
  nrow = 141 * 110,
  ncol = 42
)

colnames(pop_yr_matrix) = paste0("y", 1981:2020)

all_lon_lat = expand.grid(
  lon = lon,
  lat = lat,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)

pop_all_grid = bind_cols(
  all_lon_lat,
  as.data.frame(pop_yr_matrix)
)

grid_reference = read.csv(
  grid_reference_file,
  header = TRUE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  transmute(
    province = province,
    lon = as.numeric(lon),
    lat = as.numeric(lat)
  ) %>%
  distinct() %>%
  arrange(province, lon, lat)

na_ditu = read.csv(
  na_ditu_file,
  header = TRUE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  transmute(
    lon = as.numeric(lon),
    lat = as.numeric(lat)
  )

excluded_grid_overlap = grid_reference %>%
  inner_join(na_ditu, by = c("lon", "lat"))

grid_pop = grid_reference %>%
  inner_join(pop_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", 1981:2020)), province) %>%
  arrange(province, lon, lat)

grid_pop[, paste0("y", 1981:2020)] = abs(
  grid_pop[, paste0("y", 1981:2020)]
)

# ==================== 4. Provincial and national population ====================
province_pop_data_temp = grid_pop %>%
  select(province, all_of(paste0("y", 1981:2020))) %>%
  pivot_longer(
    cols = -province,
    names_to = "year",
    values_to = "pop"
  ) %>%
  filter(complete.cases(.))

province_pop_data = province_pop_data_temp %>%
  group_by(province, year) %>%
  summarise(
    n = n(),
    sum = sum(pop, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = sum
  ) %>%
  as.data.frame()

nation_pop_data = province_pop_data_temp %>%
  group_by(year) %>%
  summarise(
    population = sum(pop, na.rm = TRUE),
    .groups = "drop"
  )

# ==================== 5. Output ====================
write.csv(
  grid_pop,
  file.path(population_output_dir, "grid_pop.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  grid_pop,
  file.path(population_output_dir, "grid_pop_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  province_pop_data,
  file.path(population_output_dir, "province_pop_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  nation_pop_data,
  file.path(population_output_dir, "nation_pop_data.csv"),
  row.names = FALSE
)
