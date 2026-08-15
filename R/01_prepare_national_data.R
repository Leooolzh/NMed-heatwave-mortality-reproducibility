############################################################################
# 01. Prepare national HWD and heatwave-attributable mortality data
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. Path Files ====================
input_dir = file.path(included_dir, "national")

hwd_file = file.path(input_dir, "nation_HWdays_data.csv")
ad_file = file.path(input_dir, "AN_all_nation.csv")
ad_low_file = file.path(input_dir, "AN_all_nation_low.csv")
ad_upper_file = file.path(input_dir, "AN_all_nation_upper.csv")

check_required_files(
  c(hwd_file, ad_file, ad_low_file, ad_upper_file),
  "national HWD and AD files"
)

# ==================== 2. Read HWD files ====================
nation_hwd = read_csv_flexible(hwd_file) %>%
  transmute(
    Year = extract_year(year),
    HWD = as.numeric(mean)
  )

nation_ad = read_csv_flexible(ad_file) %>%
  transmute(
    Year = extract_year(Year),
    AD = as.numeric(Value)
  )

nation_ad_low = read_csv_flexible(ad_low_file) %>%
  transmute(
    Year = extract_year(Year),
    AD_low = as.numeric(Value)
  )

nation_ad_upper = read_csv_flexible(ad_upper_file) %>%
  transmute(
    Year = extract_year(Year),
    AD_upper = as.numeric(Value)
  )

nation_data = nation_hwd %>%
  left_join(nation_ad, by = "Year") %>%
  left_join(nation_ad_low, by = "Year") %>%
  left_join(nation_ad_upper, by = "Year") %>%
  filter(Year >= study_start, Year <= study_end) %>%
  arrange(Year)

# ==================== 3. Changes compared to baseline ====================
baseline_hwd = nation_data %>%
  filter(Year >= map_baseline_start, Year <= map_baseline_end) %>%
  summarise(value = mean(HWD, na.rm = TRUE)) %>%
  pull(value)

nation_data = nation_data %>%
  mutate(
    HWD_change_from_1981_1989 = HWD - baseline_hwd,
    AD_thousand = AD / 1000,
    AD_low_thousand = AD_low / 1000,
    AD_upper_thousand = AD_upper / 1000
  )

# ==================== 4. Decadal means ====================
decadal_summary = lapply(seq_len(nrow(decade_periods)), function(i) {
  period_name = decade_periods$period[i]
  period_start = decade_periods$start_year[i]
  period_end = decade_periods$end_year[i]

  nation_data %>%
    filter(Year >= period_start, Year <= period_end) %>%
    summarise(
      period = period_name,
      start_year = period_start,
      end_year = period_end,
      n_years = n(),
      HWD_mean = mean(HWD),
      AD_annual_mean = mean(AD),
      AD_low_annual_mean = mean(AD_low),
      AD_upper_annual_mean = mean(AD_upper),
      AD_total = sum(AD),
      .groups = "drop"
    )
}) %>% bind_rows()

# ==================== 5. HWD-AD relationship ====================
pearson_all = cor.test(nation_data$HWD, nation_data$AD, method = "pearson")
pearson_without_2020 = cor.test(
  nation_data$HWD[nation_data$Year <= 2019],
  nation_data$AD[nation_data$Year <= 2019],
  method = "pearson"
)

relationship_statistics = data.frame(
  period = c("1981-2020", "1981-2019"),
  n_years = c(nrow(nation_data), sum(nation_data$Year <= 2019)),
  Pearson_r = c(
    unname(pearson_all$estimate),
    unname(pearson_without_2020$estimate)
  ),
  R_squared = c(
    unname(pearson_all$estimate)^2,
    unname(pearson_without_2020$estimate)^2
  ),
  p_value = c(
    pearson_all$p.value,
    pearson_without_2020$p.value
  ),
  AD_total = c(
    sum(nation_data$AD),
    sum(nation_data$AD[nation_data$Year <= 2019])
  ),
  stringsAsFactors = FALSE
)

# ==================== 6. 输出 ====================
write.csv(
  nation_data,
  file.path(source_data_dir, "national_HWD_AD_1981_2020.csv"),
  row.names = FALSE
)

write.csv(
  decadal_summary,
  file.path(table_dir, "Table_national_decadal_HWD_AD.csv"),
  row.names = FALSE
)

write.csv(
  relationship_statistics,
  file.path(table_dir, "Table_national_HWD_AD_relationship.csv"),
  row.names = FALSE
)

message("Prepared national HWD and AD data.")
print(decadal_summary)
print(relationship_statistics)
