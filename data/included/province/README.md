# Optional derived province-level data for public reproduction

The current package does not include the province-year AD and population data needed to reproduce the Reviewer 3 spatial diagnostics without the raw pipeline.

After approval by the data owners, the authors can add the following non-identifiable derived files:

- `province_AD_annual_long.csv`
  - columns: `province, Year, AD, AD_low, AD_upper`
- `province_population_annual_long.csv`
  - columns: `province, Year, population`
- `province_HWD_annual_long.csv`
  - columns: `province, Year, area_mean_HWD`
- `province_heatwave_exposure_annual.csv`
  - columns: `province, Year, population_weighted_HWD, heatwave_person_days`

The preferred period comparison is controlled centrally in `config/config.R`. These are aggregate province-year records and contain no individual-level mortality information, but redistribution still requires author and data-owner approval.
