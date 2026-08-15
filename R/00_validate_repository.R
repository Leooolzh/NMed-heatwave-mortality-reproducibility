############################################################################
# 00. Validate the repository and included reviewer data
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(readxl)
library(ncdf4)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. Necessary Files ====================
included_national_dir = file.path(included_dir, "national")
included_climate_dir = file.path(included_dir, "climate")
included_emissions_dir = file.path(included_dir, "emissions")
included_map_dir = file.path(included_dir, "maps")

required_files = c(
  file.path(included_national_dir, "nation_HWdays_data.csv"),
  file.path(included_national_dir, "AN_all_nation.csv"),
  file.path(included_national_dir, "AN_all_nation_low.csv"),
  file.path(included_national_dir, "AN_all_nation_upper.csv"),
  file.path(included_national_dir, "province_HWdays_data.csv"),
  file.path(included_national_dir, "mort_prop_day_grid_all.csv"),
  file.path(included_climate_dir, "CumCO2_Emission_unit_1000GtCO2_1850-2023.txt"),
  file.path(included_climate_dir, "GSAT_change_of_1850-2023_relative_to_1850-1899.txt"),
  file.path(included_climate_dir, "heatwave_day_avg_China_1981-2020.txt"),
  file.path(included_climate_dir, "co2-related_heatwave_day_avg_China_1981-2020.txt"),
  file.path(included_climate_dir, "co2-related_heatwave_day_lower_China_1981-2020.txt"),
  file.path(included_climate_dir, "co2-related_heatwave_day_upper_China_1981-2020.txt"),
  file.path(included_climate_dir, "Trend_of_heatwave_day_CN05.1_1981-2020.nc"),
  file.path(included_climate_dir, "Trend_of_co2-related_heatwave_day_1981-2020.nc"),
  file.path(included_climate_dir, "heatwave_day_per_1000GtCO2_1981-2020.nc"),
  file.path(included_climate_dir, "scaled_pattern_heatwave_day_CN05.1_1981-2020.nc"),
  file.path(included_climate_dir, "mean_state_heatwave_day_CN05.1_1981-2020.nc"),
  file.path(included_climate_dir, "mean_state_co2-related_heatwave_day_1981-2020.nc"),
  file.path(included_emissions_dir, "co2-fossil-plus-land-useGCB.xlsx"),
  file.path(included_map_dir, "bou2_4l.shp"),
  file.path(included_map_dir, "bou2_4l.shx"),
  file.path(included_map_dir, "bou2_4l.dbf"),
  file.path(included_map_dir, "全国数据.shp"),
  file.path(included_map_dir, "全国数据.shx"),
  file.path(included_map_dir, "全国数据.dbf"),
  file.path(included_map_dir, "na_ditu.csv"),
  file.path(included_national_dir, "grid_to_province_reference.csv"),
  file.path(included_national_dir, "m2s_1979_2020.csv")
)

check_required_files(required_files, "included reviewer-reproduction files")

# ==================== 2. National HWD and AD ====================
nation_hwd = read_csv_flexible(
  file.path(included_national_dir, "nation_HWdays_data.csv")
) %>%
  transmute(
    Year = extract_year(year),
    HWD = as.numeric(mean)
  ) %>%
  filter(Year >= study_start, Year <= study_end)

nation_ad = read_csv_flexible(
  file.path(included_national_dir, "AN_all_nation.csv")
) %>%
  transmute(Year = extract_year(Year), AD = as.numeric(Value)) %>%
  filter(Year >= study_start, Year <= study_end)

nation_ad_low = read_csv_flexible(
  file.path(included_national_dir, "AN_all_nation_low.csv")
) %>%
  transmute(Year = extract_year(Year), AD_low = as.numeric(Value)) %>%
  filter(Year >= study_start, Year <= study_end)

nation_ad_upper = read_csv_flexible(
  file.path(included_national_dir, "AN_all_nation_upper.csv")
) %>%
  transmute(Year = extract_year(Year), AD_upper = as.numeric(Value)) %>%
  filter(Year >= study_start, Year <= study_end)

nation_check = nation_hwd %>%
  left_join(nation_ad, by = "Year") %>%
  left_join(nation_ad_low, by = "Year") %>%
  left_join(nation_ad_upper, by = "Year") %>%
  arrange(Year)

# ==================== 3. Climate data and NetCDF ====================
climate_length_checks = data.frame(
  file = c(
    "Cumulative CO2",
    "GSAT",
    "Observed HWD",
    "Reconstructed HWD",
    "Reconstructed HWD lower",
    "Reconstructed HWD upper"
  ),
  observed_length = c(
    length(scan(file.path(included_climate_dir, "CumCO2_Emission_unit_1000GtCO2_1850-2023.txt"), quiet = TRUE)),
    length(scan(file.path(included_climate_dir, "GSAT_change_of_1850-2023_relative_to_1850-1899.txt"), quiet = TRUE)),
    length(scan(file.path(included_climate_dir, "heatwave_day_avg_China_1981-2020.txt"), quiet = TRUE)),
    length(scan(file.path(included_climate_dir, "co2-related_heatwave_day_avg_China_1981-2020.txt"), quiet = TRUE)),
    length(scan(file.path(included_climate_dir, "co2-related_heatwave_day_lower_China_1981-2020.txt"), quiet = TRUE)),
    length(scan(file.path(included_climate_dir, "co2-related_heatwave_day_upper_China_1981-2020.txt"), quiet = TRUE))
  ),
  expected_length = c(174, 174, 40, 40, 40, 40),
  stringsAsFactors = FALSE
)

if (any(climate_length_checks$observed_length != climate_length_checks$expected_length)) {
  print(climate_length_checks)
  stop("One or more climate time series have unexpected lengths.")
}

nc_files = required_files[grepl("\\.nc$", required_files)]
nc_checks = lapply(nc_files, function(file) {
  nc = nc_open(file)
  on.exit(nc_close(nc), add = TRUE)

  data.frame(
    file = basename(file),
    lon_length = length(ncvar_get(nc, "lon")),
    lat_length = length(ncvar_get(nc, "lat")),
    variables = paste(names(nc$var), collapse = "; "),
    stringsAsFactors = FALSE
  )
}) %>% bind_rows()

# ==================== 4. GCB column names ====================
gcb_file = file.path(included_emissions_dir, "co2-fossil-plus-land-useGCB.xlsx")
gcb_columns = names(read_excel(gcb_file, skip = 1, n_max = 5))

required_gcb_columns = c(
  "Entity",
  "Code",
  "Year",
  "Annual CO₂ emissions",
  "Annual CO₂ emissions from land-use change",
  "Annual CO₂ emissions including land-use change"
)

missing_gcb_columns = setdiff(required_gcb_columns, gcb_columns)

if (length(missing_gcb_columns) > 0) {
  stop(
    "The GCB workbook is missing required columns: ",
    paste(missing_gcb_columns, collapse = ", ")
  )
}

# ==================== 5. China Map files ====================
na_ditu = read.csv(
  file.path(included_map_dir, "na_ditu.csv"),
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)

grid_reference = read.csv(
  file.path(included_national_dir, "grid_to_province_reference.csv"),
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)

map_input_checks = data.frame(
  check = c(
    "Author bou2_4l shapefile exists",
    "Author national-boundary shapefile exists",
    "Author na_ditu exclusion rows",
    "Author grid-to-province rows",
    "Author grid-to-province provinces"
  ),
  value = c(
    file.exists(file.path(included_map_dir, "bou2_4l.shp")),
    file.exists(file.path(included_map_dir, "全国数据.shp")),
    nrow(na_ditu),
    nrow(grid_reference),
    length(unique(grid_reference$province))
  ),
  expected = c(TRUE, TRUE, 13, 3660, 31),
  stringsAsFactors = FALSE
)
