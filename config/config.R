############################################################################
# Analysis configuration
############################################################################

# ==================== 0. ====================
project_root = normalizePath(getwd(), winslash = "/", mustWork = TRUE)

# ==================== 1. Study period and heatwave definition ====================
study_start = 1981
study_end = 2020

heatwave_reference_start = 1986
heatwave_reference_end = 2005
warm_months = 5:9
heatwave_percentile = 0.925
heatwave_min_duration = 3

# Figure 1 maps in the revised manuscript.
map_baseline_start = 1981
map_baseline_end = 1989
map_recent_start = 2011
map_recent_end = 2020

# Ten-year periods used for decadal summaries.
decade_periods = data.frame(
  period = c("1980s", "1990s", "2000s", "2010s"),
  start_year = c(1981, 1991, 2001, 2011),
  end_year = c(1990, 2000, 2010, 2020),
  stringsAsFactors = FALSE
)


# ==================== 2. RR settings ====================
# Published lower RR estimates below 1 were truncated to 1
truncate_rr_below_one = TRUE
mortality_rate_denominator = 1000

# ==================== 3. TCRE ====================
tcre_central_C_per_1000GtCO2 = 0.45
tcre_sd_C_per_1000GtCO2 = 0.18
tcre_intercept_C = -0.08

# ==================== 4. Emissions ====================
emissions_start = 1850
emissions_end = 2020

# Primary accounting:
# GCB pre-computed fossil-fuel + cement + land-use-change CO2 column.
# Missing values in the combined column are replaced by zero
primary_emissions_method = "gcb_combined_column"

# Sensitivity accounting: fossil-fuel combustion + cement production only.
sensitivity_emissions_method = "fossil_only"

# Current territorial treatment used in the manuscript.
china_merged_iso = c("CHN", "HKG", "MAC", "TWN")

# ==================== 5. Political and geographic groups ====================
eu27_iso = c(
  "AUT", "BEL", "BGR", "HRV", "CYP", "CZE", "DNK", "EST", "FIN",
  "FRA", "DEU", "GRC", "HUN", "IRL", "ITA", "LVA", "LTU", "LUX",
  "MLT", "NLD", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE"
)

oecd_iso = c(
  "AUS", "AUT", "BEL", "CAN", "CHL", "COL", "CRI", "CZE", "DNK",
  "EST", "FIN", "FRA", "DEU", "GRC", "HUN", "ISL", "IRL", "ISR",
  "ITA", "JPN", "KOR", "LVA", "LTU", "LUX", "MEX", "NLD", "NZL",
  "NOR", "POL", "PRT", "SVK", "SVN", "ESP", "SWE", "CHE", "TUR",
  "GBR", "USA"
)

g7_iso = c("CAN", "FRA", "DEU", "ITA", "JPN", "GBR", "USA")
brics5_iso = c("BRA", "RUS", "IND", "CHN", "ZAF")

north_america_iso = c(
  "CAN", "USA",
  "BLZ", "CRI", "SLV", "GTM", "HND", "MEX", "NIC", "PAN",
  "ATG", "BHS", "BRB", "CUB", "DMA", "DOM", "GRD", "HTI", "JAM",
  "KNA", "LCA", "VCT", "TTO",
  "ABW", "AIA", "BES", "BMU", "CUW", "CYM", "GLP", "MTQ", "MSR",
  "PRI", "SPM", "SXM", "TCA", "VGB"
)

south_america_iso = c(
  "ARG", "BOL", "BRA", "CHL", "COL", "ECU", "GUY",
  "PRY", "PER", "SUR", "URY", "VEN", "FLK", "GUF"
)

continent_order = c(
  "Asia", "North America", "Europe",
  "South America", "Africa", "Oceania"
)

selected_emitters = c(
  "United States",
  "EU27",
  "China",
  "Russia",
  "Brazil",
  "India",
  "Indonesia",
  "United Kingdom",
  "Canada",
  "Japan"
)

# ==================== 6. Files ====================
included_dir = file.path(project_root, "data", "included")
raw_dir = file.path(project_root, "data", "raw")
private_dir = file.path(project_root, "data", "private")

results_dir = file.path(project_root, "results")
figure_dir = file.path(results_dir, "figures")
table_dir = file.path(results_dir, "tables")
source_data_dir = file.path(results_dir, "source_data")
check_dir = file.path(results_dir, "checks")
intermediate_dir = file.path(results_dir, "intermediate")

dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(source_data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(check_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(intermediate_dir, recursive = TRUE, showWarnings = FALSE)
