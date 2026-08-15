############################################################################
# Create an renv lockfile in the authors' final analysis environment
############################################################################

if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

renv::init(bare = TRUE)

dependencies = renv::dependencies(
  path = ".",
  progress = TRUE
)

packages = sort(unique(dependencies$Package))
packages = packages[!is.na(packages) & packages != "R"]

if (length(packages) > 0) {
  renv::install(packages)
}

renv::snapshot(prompt = FALSE)

writeLines(
  capture.output(sessionInfo()),
  file.path("results", "checks", "sessionInfo_final_environment.txt")
)

message("renv.lock and session information were created.")
