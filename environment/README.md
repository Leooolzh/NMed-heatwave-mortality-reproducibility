# Computational environment

The repository declares its packages in `DESCRIPTION`. Reviewers can install them by running:

```r
source("install_packages.R")
```

For a version-locked archival release, run `environment/create_renv_lockfile.R` from the exact R environment used to generate the final manuscript. Commit the resulting `renv.lock` and the final `sessionInfo` file before creating the GitHub/Zenodo release.

No lockfile is fabricated in this assembled package because the final analysis environment must be recorded from the authors' actual machine or continuous-integration run.
