############################################################################
#    Calculate Heatwave days (HWD) using CN05.1 data
#
# 1. CN05.1 daily Tmax，1981-2020；
# 2. 1986-2005 May-Sept grid-level 92.5th percentile temperature values；
# 3. Daily Tmax exceeds the threshold in 2. by at least 3 days；
# 4. Use 0.5-degree grid cells.
############################################################################

rm(list = ls())
gc()

library(ncdf4)
library(dplyr)
library(tidyr)

source("config/config.R")

options(scipen = 999)

# ==================== 1. File paths ====================
tmax_file = file.path(
  raw_dir,
  "climate",
  "CN05.1_Tmax_1961-2022_daily_05x05.nc"
)

m2s_file = file.path(
  included_dir,
  "national",
  "m2s_1981_2020.csv"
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

heatwave_output_dir = file.path(
  intermediate_dir,
  "heatwave"
)

dir.create(
  heatwave_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

required_files = c(
  tmax_file,
  m2s_file,
  grid_reference_file,
  na_ditu_file
)

missing_files = required_files[!file.exists(required_files)]


# ==================== 2. Read in CN05.1 data ====================
ncintmax1 = nc_open(tmax_file)

lon = ncvar_get(ncintmax1, "lon")
lat = ncvar_get(ncintmax1, "lat")
time = ncvar_get(ncintmax1, "time")
tmax_array1 = ncvar_get(ncintmax1, "tmax")

nc_close(ncintmax1)

nlon = length(lon)
nlat = length(lat)

tmax_array1_new = tmax_array1[, , 6575:21915]

# ==================== 3. Day index for each month ====================
m2s = read.csv(
  m2s_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)

m2s = as.matrix(m2s[, -1])
storage.mode(m2s) = "numeric"

# ==================== 4. Calculate 1986-2005 grid-level 92.5th percentile threshold ====================
tmax_array_8605 = array(
  NA_real_,
  dim = c(141, 110, 3060),
  dimnames = list(lon, lat, 1:3060)
)

for (p in 1:20) {
  source_index = m2s[1, p + 7]:m2s[2, p + 7]
  target_index = ((p - 1) * 153 + 1):(p * 153)
  tmax_array_8605[, , target_index] = tmax_array1_new[, , source_index]
}

heatwave_threshold = apply(
  tmax_array_8605,
  c(1, 2),
  quantile,
  probs = 0.925,
  na.rm = TRUE,
  names = FALSE
)

# ==================== 5. Identify HWD ====================
exceed_threshold = sweep(
  tmax_array1_new,
  c(1, 2),
  heatwave_threshold,
  FUN = ">"
)

n_time = dim(exceed_threshold)[3]

lag_1 = array(FALSE, dim = dim(exceed_threshold))
lag_2 = array(FALSE, dim = dim(exceed_threshold))

lag_1[, , 2:n_time] = exceed_threshold[, , 1:(n_time - 1)]
lag_2[, , 3:n_time] = exceed_threshold[, , 1:(n_time - 2)]

result = exceed_threshold & lag_1 & lag_2

for (k in 3:n_time) {
  result[, , k - 1] = ifelse(
    result[, , k] == TRUE,
    TRUE,
    result[, , k - 1]
  )

  result[, , k - 2] = ifelse(
    result[, , k] == TRUE,
    TRUE,
    result[, , k - 2]
  )
}

# ==================== 6. Yearly and monthly HWDs ====================
year = 1981:2020

heatwavedays_array = array(
  NA_real_,
  dim = c(141, 110, 42),
  dimnames = list(lon, lat, year)
)

heatwavedays_May_array = heatwavedays_array
heatwavedays_June_array = heatwavedays_array
heatwavedays_July_array = heatwavedays_array
heatwavedays_Aug_array = heatwavedays_array
heatwavedays_Sept_array = heatwavedays_array

for (p in 1:42) {
  may_start = m2s[1, p]
  may_end = may_start + 30
  june_start = may_start + 31
  june_end = may_start + 60
  july_start = may_start + 61
  july_end = may_start + 91
  aug_start = may_start + 92
  aug_end = may_start + 122
  sept_start = may_start + 123
  sept_end = m2s[2, p]

  heatwavedays_May_array[, , p] = apply(
    result[, , may_start:may_end, drop = FALSE],
    c(1, 2),
    sum
  )

  heatwavedays_June_array[, , p] = apply(
    result[, , june_start:june_end, drop = FALSE],
    c(1, 2),
    sum
  )

  heatwavedays_July_array[, , p] = apply(
    result[, , july_start:july_end, drop = FALSE],
    c(1, 2),
    sum
  )

  heatwavedays_Aug_array[, , p] = apply(
    result[, , aug_start:aug_end, drop = FALSE],
    c(1, 2),
    sum
  )

  heatwavedays_Sept_array[, , p] = apply(
    result[, , sept_start:sept_end, drop = FALSE],
    c(1, 2),
    sum
  )

  heatwavedays_array[, , p] =
    heatwavedays_May_array[, , p] +
    heatwavedays_June_array[, , p] +
    heatwavedays_July_array[, , p] +
    heatwavedays_Aug_array[, , p] +
    heatwavedays_Sept_array[, , p]
}

# ==================== 7. Map to province ====================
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

all_lon_lat = expand.grid(
  lon = lon,
  lat = lat,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)

annual_matrix = matrix(
  heatwavedays_array,
  nrow = 141 * 110,
  ncol = 42
)
may_matrix = matrix(
  heatwavedays_May_array,
  nrow = 141 * 110,
  ncol = 42
)
june_matrix = matrix(
  heatwavedays_June_array,
  nrow = 141 * 110,
  ncol = 42
)
july_matrix = matrix(
  heatwavedays_July_array,
  nrow = 141 * 110,
  ncol = 42
)
aug_matrix = matrix(
  heatwavedays_Aug_array,
  nrow = 141 * 110,
  ncol = 42
)
sept_matrix = matrix(
  heatwavedays_Sept_array,
  nrow = 141 * 110,
  ncol = 42
)

colnames(annual_matrix) = paste0("y", year)
colnames(may_matrix) = paste0("y", year)
colnames(june_matrix) = paste0("y", year)
colnames(july_matrix) = paste0("y", year)
colnames(aug_matrix) = paste0("y", year)
colnames(sept_matrix) = paste0("y", year)

annual_all_grid = bind_cols(all_lon_lat, as.data.frame(annual_matrix))
may_all_grid = bind_cols(all_lon_lat, as.data.frame(may_matrix))
june_all_grid = bind_cols(all_lon_lat, as.data.frame(june_matrix))
july_all_grid = bind_cols(all_lon_lat, as.data.frame(july_matrix))
aug_all_grid = bind_cols(all_lon_lat, as.data.frame(aug_matrix))
sept_all_grid = bind_cols(all_lon_lat, as.data.frame(sept_matrix))

grid_HWdays_data = grid_reference %>%
  inner_join(annual_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", year)), province) %>%
  arrange(province, lon, lat)

grid_HWdays_May_data = grid_reference %>%
  inner_join(may_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", year)), province) %>%
  arrange(province, lon, lat)

grid_HWdays_June_data = grid_reference %>%
  inner_join(june_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", year)), province) %>%
  arrange(province, lon, lat)

grid_HWdays_July_data = grid_reference %>%
  inner_join(july_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", year)), province) %>%
  arrange(province, lon, lat)

grid_HWdays_Aug_data = grid_reference %>%
  inner_join(aug_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", year)), province) %>%
  arrange(province, lon, lat)

grid_HWdays_Sept_data = grid_reference %>%
  inner_join(sept_all_grid, by = c("lon", "lat")) %>%
  select(lon, lat, all_of(paste0("y", year)), province) %>%
  arrange(province, lon, lat)

# ==================== 8. Summarize provincial and national HWDs ====================
province_HWdays_data_temp = grid_HWdays_data %>%
  select(province, all_of(paste0("y", year))) %>%
  pivot_longer(
    cols = -province,
    names_to = "year",
    values_to = "days"
  ) %>%
  filter(complete.cases(.))

province_HWdays_data = province_HWdays_data_temp %>%
  group_by(province, year) %>%
  summarise(
    n = n(),
    mean = mean(days, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = year,
    values_from = mean
  ) %>%
  as.data.frame()

nation_HWdays_data = province_HWdays_data_temp %>%
  group_by(province, year) %>%
  summarise(
    n = n(),
    mean = mean(days, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(year) %>%
  summarise(
    mean = mean(mean, na.rm = TRUE),
    .groups = "drop"
  )

# ==================== 9. Output ====================
write.csv(
  grid_HWdays_data,
  file.path(heatwave_output_dir, "grid_HWdays_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  province_HWdays_data,
  file.path(heatwave_output_dir, "province_HWdays_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  nation_HWdays_data,
  file.path(heatwave_output_dir, "nation_HWdays_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  grid_HWdays_May_data,
  file.path(heatwave_output_dir, "grid_HWdays_May.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  grid_HWdays_June_data,
  file.path(heatwave_output_dir, "grid_HWdays_June.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  grid_HWdays_July_data,
  file.path(heatwave_output_dir, "grid_HWdays_July.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  grid_HWdays_Aug_data,
  file.path(heatwave_output_dir, "grid_HWdays_Aug.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  grid_HWdays_Sept_data,
  file.path(heatwave_output_dir, "grid_HWdays_Sept.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
