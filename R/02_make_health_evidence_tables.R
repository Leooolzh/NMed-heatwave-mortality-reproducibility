############################################################################
# 02. Create health-method evidence tables from Yang et al. and Chen et al.
#
# These values document the published epidemiological inputs used by this
# study. The original daily mortality models are not re-fitted here.
############################################################################

rm(list = ls())
gc()

library(openxlsx)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# --------------------------------------------------------------------------
# Table S1. Candidate heatwave definitions and Q-AIC values
# --------------------------------------------------------------------------
Table_S1 <- data.frame(
  Definition_ID = paste0("HW", sprintf("%02d", 1:15)),
  Tmax_threshold_percentile = c(
    90.0, 90.0, 90.0,
    92.5, 92.5, 92.5,
    95.0, 95.0, 95.0,
    97.5, 97.5, 97.5,
    99.0, 99.0, 99.0
  ),
  Minimum_duration_days = rep(c(2, 3, 4), 5),
  Q_AIC = c(
    1893057, 1892853, 1892960,
    1892955, 1892623, 1893024,
    1893082, 1893081, 1893423,
    1893215, 1893496, 1893758,
    1893654, 1893790, 1893981
  ),
  stringsAsFactors = FALSE
)

Table_S1$Delta_Q_AIC <- Table_S1$Q_AIC - min(Table_S1$Q_AIC)
Table_S1$Rank <- rank(Table_S1$Q_AIC, ties.method = "min")
Table_S1$Selected <- ifelse(Table_S1$Definition_ID == "HW05", "Yes", "No")

write.csv(
  Table_S1,
  file.path(table_dir, "Table_S1_heatwave_definition_QAIC.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S2. Main epidemiological model specification
# --------------------------------------------------------------------------
Table_S2 <- data.frame(
  Model_component = c(
    "Outcome",
    "Model family",
    "Primary exposure",
    "Heatwave definition",
    "Seasonality",
    "Long-term trend",
    "Air pollution",
    "Calendar variables",
    "Relative humidity",
    "Atmospheric pressure",
    "Heatwave lag assessment",
    "Meta-analysis",
    "Software"
  ),
  Main_model_specification = c(
    "Daily non-accidental mortality count",
    "Quasi-Poisson time-series model allowing overdispersion",
    "Binary heatwave-day indicator: 1 on heatwave days and 0 otherwise",
    "Daily maximum temperature >=92.5th percentile for >=3 consecutive days",
    "Natural cubic spline of day of season, 4 df",
    "Indicator variable for calendar year",
    "Natural cubic spline of API, 3 df",
    "Day of week and public holiday as categorical variables",
    "DLNM matrix: 5 df exposure spline and 4 df lag spline, lags up to 10 days",
    "DLNM matrix: 5 df exposure spline and 4 df lag spline, lags up to 10 days",
    "Lag 0 through lag 10 evaluated separately; cumulative RRs reported for lag 0, lag 0-2 and lag 0-10",
    "REML random-effects when Cochran Q was significant and I-squared >=50%; otherwise fixed-effect",
    "R 3.0.3; dlnm and metafor packages"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S2,
  file.path(table_dir, "Table_S2_main_epidemiological_model.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S3. Lag-specific pooled RR estimates
# Values are from Table 2 of Yang et al. (2019).
# --------------------------------------------------------------------------
Table_S3 <- data.frame(
  Category = c(
    rep("Causes", 8),
    rep("Sex", 2),
    rep("Age", 3),
    rep("Education", 3)
  ),
  Outcome_or_subgroup = c(
    "Non-accidental mortality",
    "Cardiovascular mortality",
    "Ischemic heart disease",
    "Stroke",
    "Respiratory mortality",
    "COPD",
    "Diabetes mortality",
    "All other mortality",
    "Male",
    "Female",
    "0-64 years",
    "65-74 years",
    ">=75 years",
    "Illiterate",
    "Primary school",
    "Secondary or higher"
  ),
  Lag0_RR = c(1.06,1.08,1.09,1.08,1.06,1.04,1.08,1.03,1.04,1.09,1.04,1.05,1.08,1.11,1.05,1.04),
  Lag0_low = c(1.03,1.05,1.05,1.04,1.03,1.00,1.00,1.00,1.01,1.06,1.00,1.02,1.04,1.07,1.01,1.02),
  Lag0_high = c(1.09,1.12,1.14,1.11,1.10,1.09,1.17,1.05,1.06,1.12,1.07,1.08,1.11,1.16,1.08,1.06),
  Lag0_2_RR = c(1.09,1.13,1.14,1.13,1.12,1.08,1.15,1.03,1.06,1.12,1.04,1.08,1.12,1.14,1.07,1.07),
  Lag0_2_low = c(1.05,1.08,1.08,1.07,1.06,1.03,1.06,1.00,1.03,1.08,1.00,1.05,1.07,1.07,1.03,1.03),
  Lag0_2_high = c(1.13,1.19,1.21,1.19,1.18,1.14,1.26,1.06,1.10,1.17,1.09,1.11,1.17,1.21,1.12,1.10),
  Lag0_10_RR = c(1.10,1.16,1.21,1.17,1.17,1.13,1.16,1.02,1.07,1.14,1.04,1.07,1.17,1.18,1.08,1.08),
  Lag0_10_low = c(1.05,1.08,1.10,1.08,1.07,1.05,1.03,0.99,1.03,1.07,0.99,1.01,1.09,1.07,1.02,1.03),
  Lag0_10_high = c(1.15,1.25,1.32,1.27,1.28,1.21,1.31,1.05,1.13,1.22,1.09,1.14,1.24,1.29,1.14,1.14),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S3,
  file.path(table_dir, "Table_S3_lag_specific_pooled_RR.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S4a. Climate-zone pooled RRs and selected values assigned to grids
# Values are transcribed from Figure S8 of Chen et al. (2022).
# --------------------------------------------------------------------------
Table_S4a <- data.frame(
  Climate_zone = c(
    "Humid monsoon climate with cold winters",
    "Semi-arid monsoon climate",
    "North subtropical monsoon climate",
    "Mid subtropical monsoon climate",
    "South subtropical monsoon climate",
    "Arid and semi-arid continental climate",
    "Plateau climate"
  ),
  Provincial_capital_cities = c(
    "Harbin; Changchun; Shenyang",
    "Beijing; Shijiazhuang; Zhengzhou; Jinan; Taiyuan; Xi'an; Tianjin",
    "Hefei; Wuhan; Nanjing; Shanghai; Hangzhou",
    "Guiyang; Changsha; Nanchang; Kunming; Chongqing",
    "Fuzhou; Guangzhou; Nanning; Haikou",
    "Lanzhou; Hohhot; Yinchuan; Urumqi",
    "Xining; Chengdu; Lhasa"
  ),
  Fixed_RR = c(1.09,1.16,1.05,1.04,1.05,1.13,1.06),
  Fixed_low = c(1.05,1.13,1.03,1.00,0.99,1.04,1.01),
  Fixed_high = c(1.14,1.18,1.08,1.09,1.11,1.23,1.10),
  Random_RR = c(1.09,1.16,1.09,1.03,1.07,1.13,1.04),
  Random_low = c(1.05,1.08,0.99,0.94,0.95,1.04,0.98),
  Random_high = c(1.14,1.23,1.20,1.12,1.19,1.23,1.11),
  I2_percent = c(0,77,90,65,69,0,16),
  Tau2 = c(0,0.0048,0.0101,0.0056,0.0085,0,0.0008),
  Heterogeneity_p = c("0.88","<0.01","<0.01","0.02","0.02","0.54","0.30"),
  Selected_model = c(
    "Fixed effect",
    "Random effects",
    "Random effects",
    "Random effects",
    "Random effects",
    "Fixed effect",
    "Fixed effect"
  ),
  Assigned_RR = c(1.09,1.16,1.09,1.03,1.07,1.13,1.06),
  Assigned_low = c(1.05,1.08,0.99,0.94,0.95,1.04,1.01),
  Assigned_high = c(1.14,1.23,1.20,1.12,1.19,1.23,1.10),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S4a,
  file.path(table_dir, "Table_S4a_climate_zone_pooled_RR.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S4b. City/province estimates entering the seven climate-zone models
# --------------------------------------------------------------------------
Table_S4b <- data.frame(
  Climate_zone = c(
    rep("Humid monsoon climate with cold winters", 3),
    rep("Semi-arid monsoon climate", 7),
    rep("North subtropical monsoon climate", 5),
    rep("Mid subtropical monsoon climate", 5),
    rep("South subtropical monsoon climate", 4),
    rep("Arid and semi-arid continental climate", 4),
    rep("Plateau climate", 3)
  ),
  Province = c(
    "Heilongjiang","Jilin","Liaoning",
    "Beijing","Hebei","Henan","Shandong","Shanxi","Shaanxi","Tianjin",
    "Anhui","Hubei","Jiangsu","Shanghai","Zhejiang",
    "Guizhou","Hunan","Jiangxi","Yunnan","Chongqing",
    "Fujian","Guangdong","Guangxi","Hainan",
    "Gansu","Inner Mongolia","Ningxia","Xinjiang",
    "Qinghai","Sichuan","Tibet"
  ),
  City = c(
    "Harbin","Changchun","Shenyang",
    "Beijing","Shijiazhuang","Zhengzhou","Jinan","Taiyuan","Xi'an","Tianjin",
    "Hefei","Wuhan","Nanjing","Shanghai","Hangzhou",
    "Guiyang","Changsha","Nanchang","Kunming","Chongqing",
    "Fuzhou","Guangzhou","Nanning","Haikou",
    "Lanzhou","Hohhot","Yinchuan","Urumqi",
    "Xining","Chengdu","Lhasa"
  ),
  TE_log_RR = c(
    0.095,0.095,0.068,
    0.131,0.049,0.215,0.293,-0.031,0.122,0.174,
    0.207,0.131,0.122,-0.041,0.030,
    0.068,0.113,0.104,-0.010,-0.094,
    0.199,-0.051,0.113,0.030,
    0.174,0.104,0.039,0.191,
    -0.030,0.068,-0.051
  ),
  SE_TE = c(
    0.028,0.055,0.048,
    0.018,0.134,0.066,0.048,0.050,0.052,0.026,
    0.048,0.049,0.025,0.021,0.045,
    0.097,0.034,0.120,0.039,0.061,
    0.096,0.046,0.043,0.106,
    0.166,0.091,0.078,0.072,
    0.063,0.024,0.211
  ),
  RR = c(
    1.10,1.10,1.07,
    1.14,1.05,1.24,1.34,0.97,1.13,1.19,
    1.23,1.14,1.13,0.96,1.03,
    1.07,1.12,1.11,0.99,0.91,
    1.22,0.95,1.12,1.03,
    1.19,1.11,1.04,1.21,
    0.97,1.07,0.95
  ),
  CI_low = c(
    1.04,0.99,0.97,
    1.10,0.81,1.09,1.22,0.88,1.02,1.13,
    1.12,1.04,1.08,0.92,0.94,
    0.89,1.05,0.88,0.92,0.81,
    1.01,0.87,1.03,0.84,
    0.86,0.93,0.89,1.05,
    0.86,1.02,0.63
  ),
  CI_high = c(
    1.16,1.23,1.18,
    1.18,1.37,1.41,1.47,1.07,1.25,1.25,
    1.35,1.25,1.19,1.00,1.12,
    1.29,1.20,1.41,1.07,1.03,
    1.47,1.04,1.22,1.27,
    1.65,1.33,1.21,1.39,
    1.10,1.12,1.44
  ),
  Weight_fixed_percent = c(
    62.8,15.9,21.3,
    50.9,0.9,3.8,7.2,6.6,6.1,24.6,
    8.5,8.0,31.4,42.5,9.6,
    5.4,43.6,3.5,34.1,13.5,
    9.0,39.6,44.0,7.4,
    7.0,23.3,31.7,38.0,
    12.5,86.4,1.1
  ),
  Weight_random_percent = c(
    62.8,15.9,21.3,
    20.6,4.7,11.6,15.0,14.5,14.1,19.4,
    18.7,18.5,21.6,22.0,19.1,
    13.1,28.8,9.7,27.5,20.9,
    18.9,31.7,32.3,17.1,
    7.0,23.3,31.7,38.0,
    21.9,75.8,2.3
  ),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S4b,
  file.path(table_dir, "Table_S4b_city_inputs_by_climate_zone.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S5. Sensitivity of RR to epidemiological model specification
# --------------------------------------------------------------------------
Table_S5 = data.frame(
  Model_specification = c(
    "Main model",
    "Relative humidity df = 4",
    "Relative humidity df = 6",
    "Relative humidity maximum lag = 14 days",
    "Relative humidity maximum lag = 21 days",
    "Air pressure df = 4",
    "Air pressure df = 6",
    "Air pressure maximum lag = 14 days",
    "Air pressure maximum lag = 21 days",
    "Seasonal time df = 5",
    "Seasonal time df = 7",
    "Seasonal time df = 10",
    "Mean temperature included, 3 df"
  ),
  Lag0_RR = c(1.06,1.06,1.06,1.06,1.06,1.06,1.06,1.06,1.06,1.06,1.05,1.06,1.02),
  Lag0_low = c(1.03,1.03,1.03,1.03,1.04,1.03,1.03,1.03,1.04,1.03,1.03,1.03,0.99),
  Lag0_high = c(1.09,1.08,1.09,1.09,1.09,1.09,1.08,1.09,1.09,1.09,1.08,1.08,1.04),
  Lag0_2_RR = c(1.09,1.09,1.09,1.09,1.09,1.09,1.09,1.09,1.09,1.09,1.08,1.09,1.05),
  Lag0_2_low = c(1.05,1.05,1.06,1.06,1.06,1.06,1.05,1.06,1.06,1.05,1.05,1.05,1.02),
  Lag0_2_high = c(1.13,1.12,1.13,1.13,1.13,1.13,1.12,1.13,1.13,1.13,1.12,1.12,1.08),
  Lag0_10_RR = c(1.10,1.10,1.10,1.11,1.10,1.10,1.10,1.10,1.10,1.10,1.08,1.10,1.04),
  Lag0_10_low = c(1.05,1.05,1.05,1.06,1.05,1.05,1.05,1.05,1.04,1.05,1.04,1.05,1.00),
  Lag0_10_high = c(1.15,1.15,1.15,1.16,1.14,1.15,1.15,1.15,1.16,1.15,1.13,1.14,1.09),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S5,
  file.path(table_dir, "Table_S5_epidemiological_model_sensitivity.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S6. Clear separation of prior work and present-study novelty
# --------------------------------------------------------------------------
Table_S6 <- data.frame(
  Component = c(
    "Heatwave definition selection",
    "City-specific heatwave-mortality RRs",
    "Climate-zone pooling and gridded RR assignment",
    "National gridded HWD and mortality burden, 1981-2020",
    "Cumulative emissions to GSAT to HWD attribution",
    "Emitter-specific contribution to Chinese heatwave mortality"
  ),
  Source = c(
    "Yang et al. (2019)",
    "Yang et al. (2019) and collaborators",
    "Chen et al. (2022)",
    "Chen et al. (2022), recalculated for the present study",
    "Present study and IAP collaborators",
    "Present study"
  ),
  Status_in_present_study = c(
    "Adopted",
    "Adopted",
    "Adapted",
    "Adapted and recalculated",
    "New",
    "New"
  ),
  Description = c(
    "15 candidate intensity-duration definitions; HW05 selected by Q-AIC",
    "31-city exposure-response evidence",
    "Seven-zone meta-analysis and grid matching",
    "CN05.1, gridded population and mortality inputs",
    "TCRE and pattern-scaling chain",
    "End-to-end source attribution"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S6,
  file.path(table_dir, "Table_S6_prior_work_and_present_novelty.csv"),
  row.names = FALSE
)


# --------------------------------------------------------------------------
# Table S7. Heatwave definitions and how intensity/adaptation are represented
# --------------------------------------------------------------------------
Table_S7 <- data.frame(
  Definition = c(
    "China Meteorological Administration",
    "Excess Heat Factor",
    "Health-related definition used in this study"
  ),
  Threshold = c(
    "Daily maximum temperature >=35 degrees C",
    "EHF > 0",
    "Daily maximum temperature >= local 92.5th percentile"
  ),
  Minimum_duration = c(">=3 days", ">=3 days", ">=3 days"),
  Local_climate_reference = c("No", "Yes", "Yes"),
  Short_term_acclimatization = c("No", "Yes: previous 30-day temperature", "Not explicitly"),
  Intensity_information = c(
    "Absolute temperature threshold",
    "Three-day heat intensity and acclimatization components",
    "Selected after comparing five intensity thresholds and three durations"
  ),
  Role_in_present_study = c(
    "Comparison in Chen et al.",
    "Comparison in Chen et al.",
    "Primary health-related heatwave definition"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S7,
  file.path(table_dir, "Table_S7_heatwave_definitions_and_intensity.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Table S8. Scope and interpretation of the health endpoint
# --------------------------------------------------------------------------
Table_S8 <- data.frame(
  Quantity = c(
    "Heatwave-related mortality",
    "Total heat-related mortality from the continuous temperature distribution",
    "Cold-related mortality",
    "Net annual temperature-related mortality",
    "Time-varying adaptation and vulnerability"
  ),
  Included = c("Yes", "No", "No", "No", "No"),
  Interpretation = c(
    "Primary endpoint estimated using a health-related heatwave definition and average heatwave-day RR",
    "Different endpoint requiring a continuous nonlinear temperature-mortality function",
    "Outside the warm-season heatwave endpoint",
    "Cannot be inferred without both heat- and cold-related mortality",
    "Fixed RR is applied over 1981-2020 and is stated as a limitation"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  Table_S8,
  file.path(table_dir, "Table_S8_scope_of_health_endpoint.csv"),
  row.names = FALSE
)

# --------------------------------------------------------------------------
# Write all tables to one workbook
# --------------------------------------------------------------------------
write.xlsx(
  list(
    Table_S1_QAIC = Table_S1,
    Table_S2_model = Table_S2,
    Table_S3_RR = Table_S3,
    Table_S4a_zones = Table_S4a,
    Table_S4b_city_inputs = Table_S4b,
    Table_S5_sensitivity = Table_S5,
    Table_S6_novelty = Table_S6,
    Table_S7_definitions = Table_S7,
    Table_S8_scope = Table_S8
  ),
  file = file.path(table_dir, "Health_side_supplementary_tables.xlsx"),
  overwrite = TRUE
)


# --------------------------------------------------------------------------
# Provenance note
# --------------------------------------------------------------------------
provenance_note = c(
  "Tables S1-S5 reproduce or organize published values from Yang et al. and Chen et al.",
  "The present repository does not contain the original daily mortality records and does not refit the 31 city-specific models.",
  "The primary burden calculation uses the non-accidental mortality RR at lag 0-2 and its published 95% confidence limits."
)
writeLines(provenance_note, file.path(table_dir, "Health_evidence_provenance.txt"))

print(Table_S1)
print(Table_S3)
print(Table_S4a)
