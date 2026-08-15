############################################################################
# 02_RUN_REVIEWER_REPRODUCTION_STEP_BY_STEP.R
#
# Reviewer-facing workflow using only files distributed in data/included.
# Run 01_INSTALL_PACKAGES_ONCE.R before running this file.
############################################################################

steps <- c(
  "00_START_HERE.R",
  "R/00_validate_repository.R",
  "R/01_prepare_national_data.R",
  "R/02_make_health_evidence_tables.R",
  "R/03_make_health_evidence_figures.R",
  "R/04_make_national_and_overlay_figures.R",
  "R/05_mortality_formula_quality_check.R",
  "R/06_make_climate_attribution_figures.R",
  "R/07_calculate_emission_contributions.R",
  "R/08_make_emissions_figures.R",
  "R/09_make_group_contribution_figure.R"
)

rscript <- file.path(
  R.home("bin"),
  if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
)

for (step in steps) {
  cat("\n============================================================\n")
  cat("Running:", step, "\n")

  status <- system2(
    command = rscript,
    args = c("--vanilla", step)
  )

  if (!identical(status, 0L)) {
    stop(
      "Reviewer reproduction failed while running: ",
      step,
      call. = FALSE
    )
  }
}

cat("\n============================================================\n")
cat("Reviewer-facing reproduction completed successfully.\n")
