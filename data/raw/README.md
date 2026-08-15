# Raw inputs for the full author-method pipeline

The included-data reviewer workflow does not require these files. The full raw-data workflow reproduces the authors’ original HWD, population and attributable-death calculations and requires exactly three external inputs.

## 1. CN05.1 daily maximum temperature

Place the file at:

```text
data/raw/climate/CN05.1_Tmax_1961-2022_daily_05x05.nc
```

Required variables and dimensions:

- `lon`: 141 values;
- `lat`: 110 values;
- `time`: long enough for indices 6575:21915;
- `tmax`: 141 × 110 × time.

`R/20_calculate_heatwave_days_from_CN051.R` follows the uploaded author script:

- positions 6575:21915 are treated as 1979-01-01 through 2020-12-31;
- the grid-specific threshold is the May–September 92.5th percentile during 1986–2005;
- daily maximum temperature must be strictly greater than the threshold;
- qualifying runs last at least 3 consecutive days;
- every day in a qualifying run is counted;
- annual and May–September monthly HWD are exported.

The file `data/included/national/m2s_1979_2020.csv` reproduces the original calendar indices. The file `data/included/national/grid_to_province_reference.csv` contains the 3,660 mainland grid cells and province assignments used by the original burden inputs.

## 2. Hybrid gridded population

Place the file at:

```text
data/raw/population/global_demographics_1950_2020_reorder.nc
```

Required variables:

- `lon`;
- `lat`;
- `year`;
- `demographic_totals`.

The author script extracts layers 30:71 as 1979–2020, takes absolute population values, assigns the original 3,660 grid cells to provinces, and sums population by province.

## 3. Prepared grid-level annual mortality rates

Place the file at:

```text
data/raw/health/mort_rt_grid_all.csv
```

This must be the author’s prepared wide table, not a newly interpolated substitute. Required columns are:

```text
province, lon, lat, y1979, y1980, ..., y2020
```

Requirements:

- 3,660 rows;
- the same province–longitude–latitude keys as `grid_to_province_reference.csv`;
- annual mortality rates in the same units as the uploaded author code, which multiplies them by `0.001` before calculating deaths;
- UTF-8 CSV encoding for cross-platform review.

The May–September daily fractions of annual mortality are included at:

```text
data/included/national/mort_prop_day_grid_all.csv
```

The published lag 0–2 RR table is included at:

```text
data/included/national/province_RR_lag0_2.csv
```

The burden calculation is exactly:

```text
population × (mortality rate × 0.001) ×
(m5 × May HWD + m6 × June HWD + m7 × July HWD +
 m8 × August HWD + m9 × September HWD) × AF
```

Point, lower and upper results use the `HR`, `lower` and `higher` AF columns, respectively.

## China map files

No external map download is used for China figures. The repository includes the author-provided files:

```text
data/included/maps/bou2_4l.shp
data/included/maps/全国数据.shp
data/included/maps/na_ditu.csv
```

Their shapefile companion files are stored in the same directory. `rnaturalearth` is not used for China maps. It remains a dependency only for the global country-emissions map.

## Running the full workflow

From the repository root:

```r
source("03_RUN_FULL_RAW_PIPELINE_ONLY_AFTER_ADDING_DATA.R", encoding = "UTF-8")
```

The script stops before analysis if any of the three external inputs is missing.
