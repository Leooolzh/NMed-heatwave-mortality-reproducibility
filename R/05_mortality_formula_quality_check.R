############################################################################
# 05. Quality check for the heatwave-attributable mortality formula
############################################################################

rm(list = ls())
gc()

library(dplyr)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. read in monthly mortality proportion data ====================
input_file = file.path(
  included_dir,
  "national",
  "mort_prop_day_grid_all.csv"
)

check_required_files(input_file, "daily mortality-proportion file")

mortality_proportion = read_csv_flexible(input_file)
check_required_columns(
  mortality_proportion,
  c("province", "lon", "lat", "m5", "m6", "m7", "m8", "m9"),
  "mort_prop_day_grid_all"
)

# m5-m9 are the monthly shares divided by the number of days in that month.
mortality_proportion = mortality_proportion %>%
  mutate(
    May_monthly_share = m5 * 31,
    June_monthly_share = m6 * 30,
    July_monthly_share = m7 * 31,
    August_monthly_share = m8 * 31,
    September_monthly_share = m9 * 30,
    Warm_season_share =
      May_monthly_share +
      June_monthly_share +
      July_monthly_share +
      August_monthly_share +
      September_monthly_share
  )

# ==================== 2. group by province ====================
province_table = mortality_proportion %>%
  group_by(province) %>%
  summarise(
    n_grid_cells = n(),
    m5_daily = mean(m5, na.rm = TRUE),
    m6_daily = mean(m6, na.rm = TRUE),
    m7_daily = mean(m7, na.rm = TRUE),
    m8_daily = mean(m8, na.rm = TRUE),
    m9_daily = mean(m9, na.rm = TRUE),
    May_monthly_share = mean(May_monthly_share, na.rm = TRUE),
    June_monthly_share = mean(June_monthly_share, na.rm = TRUE),
    July_monthly_share = mean(July_monthly_share, na.rm = TRUE),
    August_monthly_share = mean(August_monthly_share, na.rm = TRUE),
    September_monthly_share = mean(September_monthly_share, na.rm = TRUE),
    Warm_season_share = mean(Warm_season_share, na.rm = TRUE),
    .groups = "drop"
  )

# ==================== 3. Quality checks ====================
daily_columns = c("m5", "m6", "m7", "m8", "m9")
monthly_columns = c(
  "May_monthly_share",
  "June_monthly_share",
  "July_monthly_share",
  "August_monthly_share",
  "September_monthly_share"
)

quality_checks = data.frame(
  check = c(
    "Number of grid cells",
    "Minimum daily mortality fraction",
    "Maximum daily mortality fraction",
    "Minimum reconstructed monthly share",
    "Maximum reconstructed monthly share",
    "Minimum May-September share",
    "Maximum May-September share",
    "All daily fractions are non-negative",
    "All reconstructed monthly shares are between 0 and 1"
  ),
  value = c(
    nrow(mortality_proportion),
    min(as.matrix(mortality_proportion[, daily_columns]), na.rm = TRUE),
    max(as.matrix(mortality_proportion[, daily_columns]), na.rm = TRUE),
    min(as.matrix(mortality_proportion[, monthly_columns]), na.rm = TRUE),
    max(as.matrix(mortality_proportion[, monthly_columns]), na.rm = TRUE),
    min(mortality_proportion$Warm_season_share, na.rm = TRUE),
    max(mortality_proportion$Warm_season_share, na.rm = TRUE),
    all(as.matrix(mortality_proportion[, daily_columns]) >= 0, na.rm = TRUE),
    all(
      as.matrix(mortality_proportion[, monthly_columns]) >= 0 &
      as.matrix(mortality_proportion[, monthly_columns]) <= 1,
      na.rm = TRUE
    )
  ),
  stringsAsFactors = FALSE
)


# ==================== 4. Formula clarification ====================
formula_text = c(
  "Heatwave-attributable mortality equation",
  "",
  "AD[g,y] = Pop[g,y] * MR[g,y] * AF[g] * sum[m=5,...,9]{ p_day[g,m] * HWD[g,y,m] }",
  "",
  "Pop[g,y]: population in grid g and year y.",
  "MR[g,y]: annual baseline mortality rate in grid g and year y.",
  "p_day[g,m]: expected daily fraction of annual mortality in month m.",
  "HWD[g,y,m]: number of heatwave days in grid g, year y and month m.",
  "AF[g] = (RR[g] - 1) / RR[g].",
  "",
  "The variables m5-m9 in mort_prop_day_grid_all.csv are p_day[g,m].",
  "They are already monthly mortality proportions divided by the number of days in the month.",
  "Multiplication by HWD applies the daily attributable fraction to the expected baseline deaths occurring on heatwave days."
)
