############################################################################
# 22. Convert provincial RR values to gridded AF
#
# Notes：
# 1. Make RR = 1 if RR is less than 1；
# 2. AF = (RR - 1) / RR；
# 3. Upper and lower bounds of AF are derived from the bounds of RRs；

############################################################################

rm(list = ls())
gc()

library(dplyr)

source("config/config.R")

options(scipen = 999)

# ==================== 1. File paths ====================
rr_file = file.path(
  included_dir,
  "national",
  "province_RR_lag0_2.csv"
)

grid_reference_file = file.path(
  included_dir,
  "national",
  "grid_to_province_reference.csv"
)

AF_output_dir = file.path(
  intermediate_dir,
  "AF"
)

dir.create(
  AF_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

required_files = c(
  rr_file,
  grid_reference_file
)

# ==================== 2. Read in RRs and cutoff at 1 ====================
province_RR = read.csv(
  rr_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  transmute(
    province = province,
    province_english = province_english,
    region = region,
    climate_zone = climate_zone,
    RR = as.numeric(RR),
    RR_low = as.numeric(RR_low),
    RR_high = as.numeric(RR_high)
  )

province_RR = province_RR %>%
  mutate(
    RR = ifelse(RR < 1, 1, RR),
    RR_low = ifelse(RR_low < 1, 1, RR_low),
    RR_high = ifelse(RR_high < 1, 1, RR_high),
    HR = (RR - 1) / RR,
    lower = (RR_low - 1) / RR_low,
    higher = (RR_high - 1) / RR_high
  )

# ==================== 3. grid-to-province ====================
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

missing_RR_provinces = setdiff(
  unique(grid_reference$province),
  unique(province_RR$province)
)

# ==================== 4. Gridded AF ====================
AF1_grid = grid_reference %>%
  left_join(
    province_RR %>% select(province, HR),
    by = "province"
  ) %>%
  arrange(province, lon, lat)

AF2_grid = grid_reference %>%
  left_join(
    province_RR %>% select(province, lower),
    by = "province"
  ) %>%
  arrange(province, lon, lat)

AF3_grid = grid_reference %>%
  left_join(
    province_RR %>% select(province, higher),
    by = "province"
  ) %>%
  arrange(province, lon, lat)

grid_RR_AF = grid_reference %>%
  left_join(
    province_RR %>%
      select(
        province,
        province_english,
        region,
        climate_zone,
        RR,
        RR_low,
        RR_high,
        HR,
        lower,
        higher
      ),
    by = "province"
  ) %>%
  arrange(province, lon, lat)

# ==================== 5. Output ====================
write.csv(
  AF1_grid,
  file.path(AF_output_dir, "AF1_grid.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  AF2_grid,
  file.path(AF_output_dir, "AF2_grid.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  AF3_grid,
  file.path(AF_output_dir, "AF3_grid.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  grid_RR_AF,
  file.path(AF_output_dir, "grid_RR_AF_lag0_2.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  province_RR,
  file.path(table_dir, "Table_province_RR_AF_lag0_2.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
