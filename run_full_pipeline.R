############################################################################
# # run_full_pipeline.R
#
# Full author-method pipeline. No user-defined runner function is used.
# China map files and the original 3660-grid province mapping are included.
############################################################################

source("00_START_HERE.R", encoding = "UTF-8")

raw_files = c(
  "data/raw/climate/CN05.1_Tmax_1961-2022_daily_05x05.nc",
  "data/raw/population/global_demographics_1950_2020_reorder.nc",
  "data/raw/health/mort_rt_grid_all.csv"
)

missing_raw_files = raw_files[!file.exists(raw_files)]

if (length(missing_raw_files) > 0) {
  stop(
    "The full author-method pipeline cannot run yet. Missing files:\n",
    paste(missing_raw_files, collapse = "\n"),
    "\n\nUse 02_RUN_REVIEWER_REPRODUCTION_STEP_BY_STEP.R for included-data outputs."
  )
}

cat("\n[1/6] Recalculating heatwave days using the author code definition...\n")
source("R/10_calculate_heatwave_days_from_CN051.R", encoding = "UTF-8")

cat("\n[2/6] Preparing population using the author grid mapping...\n")
source("R/11_prepare_gridded_population.R", encoding = "UTF-8")

cat("\n[3/6] Preparing grid-level RR and AF...\n")
source("R/12_prepare_AF_from_RR.R", encoding = "UTF-8")

cat("\n[4/6] Calculating heatwave-attributable deaths using the author matrix formula...\n")
source("R/13_calculate_heatwave_attributable_deaths.R", encoding = "UTF-8")

cat("\n[5/6] Calculating heatwave person-days using HWD multiplied by population...\n")
source("R/15_calculate_heatwave_person_days.R", encoding = "UTF-8")

cat("\n[6/6] Drawing Figure 1 and province diagnostics with the author China map files...\n")
source("R/14_make_Figure1_and_province_diagnostics.R", encoding = "UTF-8")

cat("\nFull author-method raw-data pipeline completed.\n")
cat("China maps used bou2_4l.shp, 全国数据.shp, and na_ditu.csv.\n")
