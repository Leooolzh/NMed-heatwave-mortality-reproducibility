# Attributing heatwave-related mortality to national CO₂ emissions

Reproducibility materials for the manuscript **“Attributing Heatwave-related Mortality to National CO₂ Emissions: Evidence from China.”**

This repository reorganizes our original analysis scripts into a portable, reviewer-facing workflow. For China-focused maps, heatwave-day identification, population preparation and heatwave-attributable mortality.


## Start here: directory and exact run order

After extracting the ZIP, open `NCLIMHeatwaveMortalityAttribution.Rproj`. The working directory must be the folder that directly contains `DESCRIPTION`, `R/`, `config/`, `data/`, and `results/`. Then run:

```r
source("00_START_HERE.R", encoding = "UTF-8")
source("01_INSTALL_PACKAGES_ONCE.R", encoding = "UTF-8")
```

## Emissions-accounting implementation used in this package

The primary contribution shares are calculated from the GCB column:

```text
Annual CO₂ emissions including land-use change
```

for 1850–2020. Hong Kong, Macao and Taiwan are merged with China, non-country aggregate entities are removed, and missing values are set to zero. The component-wise sum of fossil and LULCC columns is retained only as an audit and does not enter the contribution shares.

The expected primary results include:

| Emitter | Primary share |
|---|---:|
| United States | 21.1667% |
| China | 11.9079% |
| EU27 | 11.8998% |
| Russia | 8.6104% |
| Brazil | 5.1880% |
| India | 3.6426% |

Script `R/07_calculate_emission_contributions.R` compares its selected-emitter outputs against frozen values generated from the supplied reference script and stops if they differ by more than the numerical tolerance.

## Author-method lock for China maps, HWD and mortality

The following parts are fixed to the uploaded author files and code:

- **China maps:** `R/06_make_climate_attribution_figures.R` and `R/14_make_Figure1_and_province_diagnostics.R` use `bou2_4l.shp`, `全国数据.shp`, and `na_ditu.csv`. They do not call `rnaturalearth`. The `rnaturalearth` package is retained only for the global country-emissions map in `R/08_make_emissions_figures.R`.
- **Heatwave days:** `R/10_calculate_heatwave_days_from_CN051.R` follows the original CN05.1 workflow: indices 6575:21915 for 1979–2020; May–September 1986–2005 P92.5 thresholds; strict daily Tmax `>` threshold; at least 3 consecutive days; all days in the qualifying run counted; annual and monthly outputs.
- **Population:** `R/11_prepare_gridded_population.R` extracts layers 30:71 from `demographic_totals`, takes absolute values, and uses the 3,660-grid province mapping.
- **Mortality:** `R/13_calculate_heatwave_attributable_deaths.R` applies the original matrix formula `population × (mortality rate × 0.001) × Σ(monthly daily mortality fraction × monthly HWD) × AF`. Point, lower and upper estimates use the `HR`, `lower` and `higher` AF columns.


### 1. Full raw-data pipeline

This additionally recalculates gridded HWD, population, AF, attributable deaths, rates and province-level diagnostics:

```r
source("install_packages.R")
source("run_full_pipeline.R")
```

The full pipeline requires exactly three external inputs: the author CN05.1 Tmax NetCDF, the author hybrid population NetCDF, and the prepared `mort_rt_grid_all.csv` mortality-rate table. China boundaries, `na_ditu.csv`, calendar indices, RR inputs and the original 3,660-grid province mapping are included. See [`data/raw/README.md`](data/raw/README.md). Some source data may be licensed or restricted and must not be uploaded publicly.

## Directory structure

```text
.
├── R/
│   ├── 00_validate_repository.R
│   ├── 01_prepare_national_data.R
│   ├── 02_make_health_evidence_tables.R
│   ├── 03_make_health_evidence_figures.R
│   ├── 04_make_national_and_overlay_figures.R
│   ├── 05_mortality_formula_quality_check.R
│   ├── 06_make_climate_attribution_figures.R
│   ├── 07_calculate_emission_contributions.R
│   ├── 08_make_emissions_figures.R
│   ├── 09_make_group_contribution_figure.R
│   ├── 10_calculate_heatwave_days_from_CN051.R
│   ├── 11_prepare_gridded_population.R
│   ├── 12_prepare_AF_from_RR.R
│   ├── 13_calculate_heatwave_attributable_deaths.R
│   ├── 14_make_Figure1_and_province_diagnostics.R
│   ├── 15_calculate_heatwave_person_days.R
│   └── _functions.R
├── config/
├── data/
│   ├── included/       # processed/public reviewer-reproduction inputs
│   ├── raw/            # user-supplied raw inputs; ignored by Git
│   └── private/        # restricted data instructions; ignored by Git
├── docs/
├── environment/
├── results/            # generated outputs
├── tests/
├── run_reviewer_reproduction.R
└── run_full_pipeline.R
```

## Expected checks

The included national series should reproduce approximately:

- cumulative AD, 1981–2020: **531,800.11 deaths**;
- cumulative AD, 1981–2019: **516,277.39 deaths**;
- annual HWD–AD Pearson correlation, 1981–2020: **0.94448**;
- corresponding R²: **0.89205**.

The final workflow writes pass/fail checks to `results/checks/` and stops if critical checks fail.

## Data redistribution

The repository includes processed national series, published RR evidence, climate figure source data and the GCB workbook used for review.
