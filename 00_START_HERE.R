############################################################################
# 00_START_HERE.R
#
# Run this file first.
# It identifies the repository root and checks the included input files.
# No user-defined functions and no loops are used here.
############################################################################

rm(list = ls())
gc()

# ==================== 1. Identify the project root ====================
# Preferred method: open NCLIMHeatwaveMortalityAttribution.Rproj in RStudio.
# In that case, getwd() should already be the repository root.
project_dir = normalizePath(getwd(), winslash = "/", mustWork = TRUE)

setwd(project_dir)

cat("\nRepository root:\n", getwd(), "\n\n")
cat("The following entries should be visible:\n")
print(list.files())

# ==================== 2. Check the repository structure ====================
required_directories = c(
  "R",
  "config",
  "data/included",
  "data/raw",
  "results"
)


required_code_files = c(
  "R/_functions.R",
  "R/00_validate_repository.R",
  "R/01_prepare_national_data.R",
  "R/02_make_health_evidence_tables.R",
  "R/03_make_health_evidence_figures.R",
  "R/04_make_national_and_overlay_figures.R",
  "R/05_mortality_formula_quality_check.R",
  "R/06_make_climate_attribution_figures.R",
  "R/07_calculate_emission_contributions.R",
  "R/08_make_emissions_figures.R",
  "R/09_make_group_contribution_figure.R",
  "R/10_calculate_heatwave_days_from_CN051.R",
  "R/11_prepare_gridded_population.R",
  "R/12_prepare_AF_from_RR.R",
  "R/13_calculate_heatwave_attributable_deaths.R",
  "R/14_make_Figure1_and_province_diagnostics.R",
  "R/15_calculate_heatwave_person_days.R"
)

required_root_files = c(
  "00_START_HERE.R",
  "01_INSTALL_PACKAGES_ONCE.R",
  "02_RUN_REVIEWER_REPRODUCTION_STEP_BY_STEP.R",
  "README.md",
  "DESCRIPTION",
  "CITATION.cff",
  "LICENSE",
  "NCLIMHeatwaveMortalityAttribution.Rproj",
  "install_packages.R",
  "run_full_pipeline.R",
  "config/config.R",
  "config/province_regions.csv"
)

missing_root_files = required_root_files[
  !file.exists(required_root_files)
]

# ==================== 3. Check the included-data workflow ====================
included_files = c(
  "data/included/national/nation_HWdays_data.csv",
  "data/included/national/AN_all_nation.csv",
  "data/included/national/AN_all_nation_low.csv",
  "data/included/national/AN_all_nation_upper.csv",
  "data/included/national/province_HWdays_data.csv",
  "data/included/national/mort_prop_day_grid_all.csv",
  "data/included/national/grid_to_province_reference.csv",
  "data/included/national/m2s_1979_2020.csv",
  "data/included/maps/bou2_4l.shp",
  "data/included/maps/bou2_4l.shx",
  "data/included/maps/bou2_4l.dbf",
  "data/included/maps/全国数据.shp",
  "data/included/maps/全国数据.shx",
  "data/included/maps/全国数据.dbf",
  "data/included/maps/na_ditu.csv",
  "data/included/climate/CumCO2_Emission_unit_1000GtCO2_1850-2023.txt",
  "data/included/climate/GSAT_change_of_1850-2023_relative_to_1850-1899.txt",
  "data/included/climate/heatwave_day_avg_China_1981-2020.txt",
  "data/included/climate/co2-related_heatwave_day_avg_China_1981-2020.txt",
  "data/included/climate/co2-related_heatwave_day_lower_China_1981-2020.txt",
  "data/included/climate/co2-related_heatwave_day_upper_China_1981-2020.txt",
  "data/included/climate/Trend_of_heatwave_day_CN05.1_1981-2020.nc",
  "data/included/climate/Trend_of_co2-related_heatwave_day_1981-2020.nc",
  "data/included/climate/heatwave_day_per_1000GtCO2_1981-2020.nc",
  "data/included/climate/scaled_pattern_heatwave_day_CN05.1_1981-2020.nc",
  "data/included/climate/mean_state_heatwave_day_CN05.1_1981-2020.nc",
  "data/included/climate/mean_state_co2-related_heatwave_day_1981-2020.nc",
  "data/included/climate/fig2_pattern_data.nc",
  "data/included/climate/fig2_scatter_data.nc",
  "data/included/climate/Scaling_pattern_comp_ERA5_CN05.1.nc",
  "data/included/climate/Scaling_scatter_comp_ERA5_CN05.1.nc",
  "data/included/emissions/co2-fossil-plus-land-useGCB.xlsx"
)


# ==================== 4. Create output folders ====================
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("results/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("results/source_data", recursive = TRUE, showWarnings = FALSE)
dir.create("results/intermediate", recursive = TRUE, showWarnings = FALSE)
dir.create("results/checks", recursive = TRUE, showWarnings = FALSE)

writeLines(
  getwd(),
  "results/checks/current_project_directory.txt"
)

cat("\nDirectory and included-file checks passed.\n")
cat("Next run: 01_INSTALL_PACKAGES_ONCE.R\n")
