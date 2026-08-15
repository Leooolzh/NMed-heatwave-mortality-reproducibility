############################################################################
# Install the R packages used by this repository
############################################################################

rm(list = ls())
gc()

options(repos = c(CRAN = "https://cloud.r-project.org"))

required_packages = c(
  "dplyr",
  "tidyr",
  "readxl",
  "stringr",
  "ggplot2",
  "ggspatial",
  "patchwork",
  "scales",
  "ncdf4",
  "sf",
  "rnaturalearth",
  "rnaturalearthdata",
  "treemapify",
  "openxlsx",
  "countrycode"
)

installed_packages = rownames(installed.packages())
missing_packages = setdiff(required_packages, installed_packages)

if (length(missing_packages) == 0) {
  message("All required packages are already installed.")
} else {
  message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages, dependencies = TRUE)
}

still_missing = setdiff(required_packages, rownames(installed.packages()))

if (length(still_missing) > 0) {
  stop(
    "The following required packages could not be installed: ",
    paste(still_missing, collapse = ", ")
  )
}

message("Package installation step completed.")
