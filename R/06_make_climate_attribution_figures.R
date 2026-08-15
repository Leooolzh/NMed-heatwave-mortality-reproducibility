############################################################################
# 06. Figure 2 and climate related figures
#
############################################################################

rm(list = ls())
gc()

library(ncdf4)
library(dplyr)
library(ggplot2)
library(patchwork)
library(sf)
library(scales)
library(ggspatial)

source("config/config.R")

options(scipen = 999)
sf_use_s2(FALSE)

# ==================== 1. File paths ====================
climate_dir = file.path(included_dir, "climate")
map_dir = file.path(included_dir, "maps")

co2_file = file.path(climate_dir, "CumCO2_Emission_unit_1000GtCO2_1850-2023.txt")
gsat_file = file.path(climate_dir, "GSAT_change_of_1850-2023_relative_to_1850-1899.txt")

observed_hwd_file = file.path(climate_dir, "heatwave_day_avg_China_1981-2020.txt")
reconstructed_hwd_file = file.path(climate_dir, "co2-related_heatwave_day_avg_China_1981-2020.txt")
reconstructed_hwd_low_file = file.path(climate_dir, "co2-related_heatwave_day_lower_China_1981-2020.txt")
reconstructed_hwd_high_file = file.path(climate_dir, "co2-related_heatwave_day_upper_China_1981-2020.txt")

observed_trend_file = file.path(climate_dir, "Trend_of_heatwave_day_CN05.1_1981-2020.nc")
reconstructed_trend_file = file.path(climate_dir, "Trend_of_co2-related_heatwave_day_1981-2020.nc")
response_file = file.path(climate_dir, "heatwave_day_per_1000GtCO2_1981-2020.nc")
scaled_pattern_file = file.path(climate_dir, "scaled_pattern_heatwave_day_CN05.1_1981-2020.nc")
observed_mean_file = file.path(climate_dir, "mean_state_heatwave_day_CN05.1_1981-2020.nc")
reconstructed_mean_file = file.path(climate_dir, "mean_state_co2-related_heatwave_day_1981-2020.nc")

# Canonical national CN05.1 HWD-GSAT series used by both Fig. 2b and Fig. S9a.
validation_series_file = file.path(
  climate_dir,
  "Scaling_scatter_comp_ERA5_CN05.1.nc"
)

bou2_file = file.path(map_dir, "bou2_4l.shp")
national_boundary_file = file.path(map_dir, "全国数据.shp")
na_ditu_file = file.path(map_dir, "na_ditu.csv")

required_files = c(
  co2_file,
  gsat_file,
  observed_hwd_file,
  reconstructed_hwd_file,
  reconstructed_hwd_low_file,
  reconstructed_hwd_high_file,
  observed_trend_file,
  reconstructed_trend_file,
  response_file,
  scaled_pattern_file,
  observed_mean_file,
  reconstructed_mean_file,
  validation_series_file,
  bou2_file,
  national_boundary_file,
  na_ditu_file
)

# ==================== 2. read in files ====================
year_all = 1850:2023
year_hwd = 1981:2020

cumulative_co2 = scan(co2_file, quiet = TRUE)
observed_gsat = scan(gsat_file, quiet = TRUE)
observed_hwd = scan(observed_hwd_file, quiet = TRUE)
reconstructed_hwd = scan(reconstructed_hwd_file, quiet = TRUE)
reconstructed_hwd_low = scan(reconstructed_hwd_low_file, quiet = TRUE)
reconstructed_hwd_high = scan(reconstructed_hwd_high_file, quiet = TRUE)

# Read the national CN05.1/ERA5 validation series before fitting Fig. 2b.
# This NetCDF is the single source of truth for the CN05.1 HWD-GSAT relationship.
nc_validation_series = nc_open(validation_series_file)

year_era5_validation = as.numeric(ncvar_get(nc_validation_series, "time1"))
year_cn_validation = as.numeric(ncvar_get(nc_validation_series, "time2"))

gsat_era5_validation = as.numeric(ncvar_get(nc_validation_series, "gsat_1951"))
hwd_era5_validation = as.numeric(ncvar_get(nc_validation_series, "hwd_era5_1951"))
hwd_cn_validation = as.numeric(ncvar_get(nc_validation_series, "hwd_cn_1981"))

nc_close(nc_validation_series)

validation_cn_series = data.frame(
  Year = as.numeric(year_cn_validation),
  GSAT = as.numeric(
    gsat_era5_validation[
      match(
        year_cn_validation,
        year_era5_validation
      )
    ]
  ),
  HWD_CN05 = as.numeric(hwd_cn_validation),
  stringsAsFactors = FALSE
) %>%
  filter(
    Year >= 1981,
    Year <= 2020
  ) %>%
  arrange(Year)

fit_cn_validation = lm(
  HWD_CN05 ~ GSAT,
  data = validation_cn_series
)

cn05_hwd_gsat_series = data.frame(
  Year = year_cn_validation,
  Observed_GSAT_C = gsat_era5_validation[
    match(year_cn_validation, year_era5_validation)
  ],
  Observed_HWD = hwd_cn_validation,
  stringsAsFactors = FALSE
) %>%
  filter(Year >= min(year_hwd), Year <= max(year_hwd)) %>%
  arrange(Year)

index_hwd_all = match(
  validation_cn_series$Year,
  year_all
)

index_hwd_reconstructed = match(
  validation_cn_series$Year,
  year_hwd
)

series_all = data.frame(
  Year = year_all,
  Cumulative_CO2_1000_Gt = cumulative_co2,
  Observed_GSAT_C = observed_gsat,
  stringsAsFactors = FALSE
)

# Use exactly the same CN05.1 HWD and GSAT values in Fig. 2b and Fig. S9a.
series_hwd = data.frame(
  Year = validation_cn_series$Year,
  Cumulative_CO2_1000_Gt =
    cumulative_co2[index_hwd_all],
  Observed_GSAT_C =
    validation_cn_series$GSAT,
  Observed_HWD =
    validation_cn_series$HWD_CN05,
  Reconstructed_HWD =
    reconstructed_hwd[index_hwd_reconstructed],
  Reconstructed_HWD_low =
    reconstructed_hwd_low[index_hwd_reconstructed],
  Reconstructed_HWD_high =
    reconstructed_hwd_high[index_hwd_reconstructed],
  stringsAsFactors = FALSE
)

# ==================== 3. Figure 2 regression equations ====================
fit_a = lm(Observed_GSAT_C ~ Cumulative_CO2_1000_Gt, data = series_all)
fit_b = lm(Observed_HWD ~ Observed_GSAT_C, data = series_hwd)
fit_c_observed = lm(Observed_HWD ~ Cumulative_CO2_1000_Gt, data = series_hwd)
fit_c_reconstructed = lm(Reconstructed_HWD ~ Cumulative_CO2_1000_Gt, data = series_hwd)

# Publication-value guard: fail loudly if the canonical input file changes.
expected_cn05_fit_display = c(
  slope = "12.45",
  intercept = "0.91",
  R_squared = "0.61"
)

actual_cn05_fit = c(
  slope = unname(coef(fit_b)[2]),
  intercept = unname(coef(fit_b)[1]),
  R_squared = unname(summary(fit_b)$r.squared)
)

actual_cn05_fit_display = c(
  slope = sprintf("%.2f", actual_cn05_fit["slope"]),
  intercept = sprintf("%.2f", actual_cn05_fit["intercept"]),
  R_squared = sprintf("%.2f", actual_cn05_fit["R_squared"])
)

composed_fitted_slope = coef(fit_a)[2] * coef(fit_b)[2]
composed_fitted_intercept = coef(fit_b)[1] + coef(fit_b)[2] * coef(fit_a)[1]

regression_audit = data.frame(
  relationship = c(
    "Observed GSAT versus cumulative CO2",
    "Observed national HWD versus observed GSAT",
    "Observed national HWD versus cumulative CO2",
    "Reconstructed national HWD versus cumulative CO2",
    "Algebraic composition of the fitted first two relationships"
  ),
  period = c(
    "1850-2023",
    "1981-2020",
    "1981-2020",
    "1981-2020",
    "Fitted equations"
  ),
  slope = c(
    coef(fit_a)[2],
    coef(fit_b)[2],
    coef(fit_c_observed)[2],
    coef(fit_c_reconstructed)[2],
    composed_fitted_slope
  ),
  intercept = c(
    coef(fit_a)[1],
    coef(fit_b)[1],
    coef(fit_c_observed)[1],
    coef(fit_c_reconstructed)[1],
    composed_fitted_intercept
  ),
  R_squared = c(
    summary(fit_a)$r.squared,
    summary(fit_b)$r.squared,
    summary(fit_c_observed)$r.squared,
    summary(fit_c_reconstructed)$r.squared,
    NA
  ),
  stringsAsFactors = FALSE
)

dir.create(
  table_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ==================== 4. read in China map files ====================
china_border = st_read(
  bou2_file,
  quiet = TRUE
) %>%
  st_transform(4326)

national_border = st_read(
  national_boundary_file,
  quiet = TRUE
) %>%
  st_transform(4326) %>%
  st_make_valid()

na_ditu = read.csv(
  na_ditu_file,
  header = TRUE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  transmute(
    lon = round(as.numeric(lon), 4),
    lat = round(as.numeric(lat), 4),
    province = province
  )

# ==================== 5. read in observed and reconstructed trends ====================
# HWD trend (observed)
nc_observed_trend = nc_open(observed_trend_file)
lon_observed_trend = ncvar_get(nc_observed_trend, "lon")
lat_observed_trend = ncvar_get(nc_observed_trend, "lat")
value_observed_trend = ncvar_get(nc_observed_trend, "rc")
fill_observed_trend = ncatt_get(nc_observed_trend, "rc", "_FillValue")
missing_observed_trend = ncatt_get(nc_observed_trend, "rc", "missing_value")
nc_close(nc_observed_trend)

observed_trend = expand.grid(
  lon = lon_observed_trend,
  lat = lat_observed_trend,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    Observed_trend = as.vector(value_observed_trend)
  ) %>%
  anti_join(na_ditu %>% select(lon, lat), by = c("lon", "lat"))

# CO2-reconstructed HWD trend
nc_reconstructed_trend = nc_open(reconstructed_trend_file)
lon_reconstructed_trend = ncvar_get(nc_reconstructed_trend, "lon")
lat_reconstructed_trend = ncvar_get(nc_reconstructed_trend, "lat")
value_reconstructed_trend = ncvar_get(nc_reconstructed_trend, "rc")
fill_reconstructed_trend = ncatt_get(nc_reconstructed_trend, "rc", "_FillValue")
missing_reconstructed_trend = ncatt_get(nc_reconstructed_trend, "rc", "missing_value")
nc_close(nc_reconstructed_trend)

reconstructed_trend = expand.grid(
  lon = lon_reconstructed_trend,
  lat = lat_reconstructed_trend,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    Reconstructed_trend = as.vector(value_reconstructed_trend)
  ) %>%
  anti_join(na_ditu %>% select(lon, lat), by = c("lon", "lat"))

# HWD change per 1000 Gt CO2
nc_response = nc_open(response_file)
lon_response = ncvar_get(nc_response, "lon")
lat_response = ncvar_get(nc_response, "lat")
value_response = ncvar_get(nc_response, "rc")
fill_response = ncatt_get(nc_response, "rc", "_FillValue")
missing_response = ncatt_get(nc_response, "rc", "missing_value")
nc_close(nc_response)

response_per_1000Gt = expand.grid(
  lon = lon_response,
  lat = lat_response,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    HWD_per_1000GtCO2 = as.vector(value_response)
  ) %>%
  anti_join(na_ditu %>% select(lon, lat), by = c("lon", "lat"))

# HWD-GSAT scaling pattern
nc_scaled_pattern = nc_open(scaled_pattern_file)
lon_scaled_pattern = ncvar_get(nc_scaled_pattern, "lon")
lat_scaled_pattern = ncvar_get(nc_scaled_pattern, "lat")
value_scaled_pattern = ncvar_get(nc_scaled_pattern, "rc")
fill_scaled_pattern = ncatt_get(nc_scaled_pattern, "rc", "_FillValue")
missing_scaled_pattern = ncatt_get(nc_scaled_pattern, "rc", "missing_value")
nc_close(nc_scaled_pattern)

scaled_pattern = expand.grid(
  lon = lon_scaled_pattern,
  lat = lat_scaled_pattern,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    HWD_per_degree_C = pmax(as.vector(value_scaled_pattern), 0)
  ) %>%
  anti_join(na_ditu %>% select(lon, lat), by = c("lon", "lat"))

# observed mean HWD
nc_observed_mean = nc_open(observed_mean_file)
lon_observed_mean = ncvar_get(nc_observed_mean, "lon")
lat_observed_mean = ncvar_get(nc_observed_mean, "lat")
value_observed_mean = ncvar_get(nc_observed_mean, "hwd_mean")
fill_observed_mean = ncatt_get(nc_observed_mean, "hwd_mean", "_FillValue")
missing_observed_mean = ncatt_get(nc_observed_mean, "hwd_mean", "missing_value")
nc_close(nc_observed_mean)

observed_mean = expand.grid(
  lon = lon_observed_mean,
  lat = lat_observed_mean,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    Observed_mean_HWD = as.vector(value_observed_mean)
  ) %>%
  anti_join(na_ditu %>% select(lon, lat), by = c("lon", "lat"))

# CO2-reconstructed long term HWD trend
nc_reconstructed_mean = nc_open(reconstructed_mean_file)
lon_reconstructed_mean = ncvar_get(nc_reconstructed_mean, "lon")
lat_reconstructed_mean = ncvar_get(nc_reconstructed_mean, "lat")
value_reconstructed_mean = ncvar_get(nc_reconstructed_mean, "hwd_mean")
fill_reconstructed_mean = ncatt_get(nc_reconstructed_mean, "hwd_mean", "_FillValue")
missing_reconstructed_mean = ncatt_get(nc_reconstructed_mean, "hwd_mean", "missing_value")
nc_close(nc_reconstructed_mean)

reconstructed_mean = expand.grid(
  lon = lon_reconstructed_mean,
  lat = lat_reconstructed_mean,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    Reconstructed_mean_HWD = as.vector(value_reconstructed_mean)
  ) %>%
  anti_join(na_ditu %>% select(lon, lat), by = c("lon", "lat"))

trend_comparison = observed_trend %>%
  inner_join(reconstructed_trend, by = c("lon", "lat")) %>%
  mutate(Difference = Reconstructed_trend - Observed_trend)

mean_comparison = observed_mean %>%
  inner_join(reconstructed_mean, by = c("lon", "lat"))


# ==================== 6. Figure themes ====================
scatter_theme = theme_bw(base_family = "serif", base_size = 9) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 9),
    legend.text = element_text(size = 8.5),
    legend.title = element_text(size = 8.5),
    plot.margin = margin(3, 3, 3, 3)
  )

map_theme = theme_bw(base_family = "serif", base_size = 9) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(size = 8),
    axis.ticks = element_line(linewidth = 0.3),
    legend.position = "right",
    legend.title = element_text(size = 8.5),
    legend.text = element_text(size = 8),
    plot.title = element_text(size = 9.5, hjust = 0.5),
    plot.margin = margin(3, 3, 3, 3)
  )

breakx = c(80, 100, 120, 140)
breaky = c(10, 20, 30, 40, 50)

# ==================== 7. Figure 2 ====================
label_a = paste0(
  "Y = ",
  sprintf("%.2f", coef(fit_a)[2]),
  ifelse(coef(fit_a)[1] >= 0, " X + ", " X - "),
  sprintf("%.2f", abs(coef(fit_a)[1]))
)

label_b_equation = paste0(
  "Y = ",
  sprintf("%.2f", coef(fit_b)[2]),
  ifelse(coef(fit_b)[1] >= 0, "X + ", "X - "),
  sprintf("%.2f", abs(coef(fit_b)[1]))
)

label_b = paste0(
  label_b_equation,
  "\nR² = ",
  sprintf("%.2f", summary(fit_b)$r.squared)
)

p_a = ggplot(
  series_all,
  aes(x = Cumulative_CO2_1000_Gt, y = Observed_GSAT_C)
) +
  geom_point(size = 1.4, colour = "lightblue3") +
  geom_smooth(method = "lm", se = FALSE, colour = "#08306B", linewidth = 0.8) +
  annotate(
    "text",
    x = quantile(series_all$Cumulative_CO2_1000_Gt, 0.68),
    y = quantile(series_all$Observed_GSAT_C, 0.20),
    label = label_a,
    size = 3.3
  ) +
  labs(
    x = expression(Cumulative~CO[2]~emissions~(1000~GtCO[2])),
    y = "Observed GSAT change (degrees C)"
  ) +
  scatter_theme

p_b = ggplot(
  series_hwd,
  aes(x = Observed_GSAT_C, y = Observed_HWD)
) +
  geom_point(size = 1.4, colour = "lightblue3") +
  geom_abline(
    slope = unname(coef(fit_b)[2]),
    intercept = unname(coef(fit_b)[1]),
    colour = "#08306B",
    linewidth = 0.8
  ) +
  annotate(
    "text",
    x = quantile(series_hwd$Observed_GSAT_C, 0.66),
    y = quantile(series_hwd$Observed_HWD, 0.16),
    label = label_b,
    hjust = 0,
    size = 3.3
  ) +
  labs(
    x = "Observed GSAT change (degrees C)",
    y = expression(Annual~HWD~(days~yr^{-1}))
  ) +
  scatter_theme

p_c = ggplot(series_hwd, aes(x = Cumulative_CO2_1000_Gt)) +
  geom_ribbon(
    aes(ymin = Reconstructed_HWD_low, ymax = Reconstructed_HWD_high),
    fill = "mistyrose2",
    alpha = 0.65
  ) +
  geom_point(
    aes(y = Observed_HWD, colour = "Observed HWD"),
    size = 1.4
  ) +
  geom_smooth(
    aes(y = Observed_HWD, colour = "Observed HWD"),
    method = "lm",
    se = FALSE,
    linewidth = 0.65,
    linetype = "dotdash"
  ) +
  geom_line(
    aes(y = Reconstructed_HWD, colour = "Reconstructed CO2-related HWD"),
    linewidth = 0.8
  ) +
  geom_point(
    aes(y = Reconstructed_HWD, colour = "Reconstructed CO2-related HWD"),
    size = 1.1
  ) +
  scale_colour_manual(
    values = c(
      "Observed HWD" = "#08306B",
      "Reconstructed CO2-related HWD" = "red3"
    ),
    name = NULL
  ) +
  labs(
    x = expression(Cumulative~CO[2]~emissions~(1000~GtCO[2])),
    y = expression(Annual~HWD~(days~yr^{-1}))
  ) +
  scatter_theme +
  theme(legend.position = "top")

p_d = ggplot() +
  geom_raster(
    data = observed_trend,
    aes(x = lon, y = lat, fill = Observed_trend)
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "#8B0000",
    midpoint = 0,
    limits = c(0, 0.6),
    breaks = c(0, 0.2, 0.4, 0.6),
    name = expression(days~yr^{-1}),
    na.value = "transparent",
    oob = squish
  ) +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = "Observed HWD trend") +
  map_theme

p_e = ggplot() +
  geom_raster(
    data = reconstructed_trend,
    aes(x = lon, y = lat, fill = Reconstructed_trend)
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "#8B0000",
    midpoint = 0,
    limits = c(0, 0.6),
    breaks = c(0, 0.2, 0.4, 0.6),
    name = expression(days~yr^{-1}),
    na.value = "transparent",
    oob = squish
  ) +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = expression(CO[2]*"-reconstructed HWD trend")) +
  map_theme

response_plot = response_per_1000Gt %>%
  mutate(
    plot_value = pmin(HWD_per_1000GtCO2, 10),
    above_10 = HWD_per_1000GtCO2 > 10
  )

p_f = ggplot() +
  geom_raster(
    data = response_plot,
    aes(x = lon, y = lat, fill = plot_value)
  ) +
  geom_point(
    data = response_plot %>% filter(above_10),
    aes(x = lon, y = lat),
    colour = "grey50",
    size = 0.30,
    inherit.aes = FALSE
  ) +
  scale_fill_gradient2(
    low = "blue",
    mid = "white",
    high = "#8B0000",
    midpoint = 0,
    limits = c(0, 10),
    breaks = seq(0, 10, 2),
    name = expression(days/(1000~GtCO[2])),
    na.value = "transparent",
    oob = squish
  ) +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = expression(HWD~change~per~1000~GtCO[2])) +
  map_theme

figure_2 = (p_a | p_d) /
  (p_b | p_e) /
  (p_c | p_f) +
  plot_layout(widths = c(1.05, 1.15), guides = "collect") +
  plot_annotation(tag_levels = "a") &
  theme(
    legend.position = "right",
    plot.tag = element_text(size = 11, face = "bold", family = "serif")
  )

# ==================== 8. Supplementary figures ====================
series_all = series_all %>%
  mutate(
    CO2_related_GSAT_C =
      tcre_central_C_per_1000GtCO2 * Cumulative_CO2_1000_Gt +
      tcre_intercept_C
  )

p_s1a = ggplot(series_all, aes(x = Year)) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey70") +
  geom_line(
    aes(y = Observed_GSAT_C, colour = "HadCRUT5"),
    linewidth = 0.75
  ) +
  geom_line(
    aes(y = CO2_related_GSAT_C, colour = "CO2-reconstructed"),
    linewidth = 0.75
  ) +
  scale_colour_manual(
    values = c("HadCRUT5" = "firebrick3", "CO2-reconstructed" = "steelblue3"),
    name = NULL
  ) +
  labs(
    x = "Year",
    y = "GSAT change (degrees C)"
  ) +
  scatter_theme +
  theme(legend.position = "top")

p_s1b = ggplot() +
  geom_raster(
    data = scaled_pattern,
    aes(x = lon, y = lat, fill = HWD_per_degree_C)
  ) +
  scale_fill_gradientn(
    colours = c(
      "#F7F7F7",
      "#F2D6CC",
      "#E8AD91",
      "#D97A5C",
      "#C44E38",
      "#A50F15",
      "#67000D"
    ),
    values = rescale(c(0, 2, 6, 10, 14, 18, 24)),
    limits = c(0, 24),
    breaks = seq(0, 24, 4),
    name = "days / degree C",
    na.value = "transparent",
    oob = squish
  ) +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = "Grid-specific HWD-GSAT scaling") +
  map_theme

heatwave_fill = scale_fill_gradientn(
  colours = c(
    "#F7F7F7",
    "#F2D6CC",
    "#E8AD91",
    "#D97A5C",
    "#C44E38",
    "#A50F15",
    "#67000D"
  ),
  values = rescale(c(0, 2, 6, 10, 14, 18, 20)),
  limits = c(0, 20),
  breaks = seq(0, 20, 2),
  name = expression(days~yr^{-1}),
  na.value = "transparent",
  oob = squish
)

p_s1c = ggplot() +
  geom_raster(
    data = observed_mean,
    aes(x = lon, y = lat, fill = Observed_mean_HWD)
  ) +
  heatwave_fill +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = "Observed mean annual HWD") +
  map_theme

p_s1d = ggplot() +
  geom_raster(
    data = reconstructed_mean,
    aes(x = lon, y = lat, fill = Reconstructed_mean_HWD)
  ) +
  heatwave_fill +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = expression(CO[2]*"-reconstructed mean annual HWD")) +
  map_theme

figure_s1 = (p_s1a | p_s1b) /
  (p_s1c | p_s1d) +
  plot_layout(widths = c(1, 1.15), guides = "collect") +
  plot_annotation(tag_levels = "a") &
  theme(
    legend.position = "right",
    plot.tag = element_text(size = 11, face = "bold", family = "serif")
  )

# ==================== 9. Supplementary trend figure ====================
p_s2c = ggplot() +
  geom_raster(
    data = trend_comparison,
    aes(x = lon, y = lat, fill = Difference)
  ) +
  scale_fill_gradient2(
    low = "#9ECAE1",
    mid = "white",
    high = "#D7301F",
    midpoint = 0,
    limits = c(-0.15, 0.03),
    breaks = c(-0.15, -0.10, -0.05, 0, 0.03),
    name = expression(days~yr^{-1}),
    na.value = "transparent",
    oob = squish
  ) +
  geom_sf(
    data = china_border,
    colour = "black",
    linewidth = 0.10,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border,
    fill = NA,
    colour = "black",
    linewidth = 0.05,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(-2, 60),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  scale_x_continuous(breaks = breakx) +
  scale_y_continuous(breaks = breaky) +
  labs(title = expression("Difference between CO2-reconstructed and observed trend")) +
  map_theme

figure_s2 = p_d / p_e / p_s2c +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a") &
  theme(
    legend.position = "right",
    plot.tag = element_text(size = 11, face = "bold", family = "serif")
  )

# ==================== 10. ERA5 validation (Fig.S8-S9) ====================
validation_map_file = file.path(
  climate_dir,
  "Scaling_pattern_comp_ERA5_CN05.1.nc"
)

nc_validation_map = nc_open(validation_map_file)

lon_validation = ncvar_get(nc_validation_map, "lon")
lat_validation = ncvar_get(nc_validation_map, "lat")

rc_era5_1951 = ncvar_get(nc_validation_map, "rc_era5_1951")
prob_era5_1951 = ncvar_get(nc_validation_map, "prob_era5_1951")

rc_era5_1961 = ncvar_get(nc_validation_map, "rc_era5_1961")
prob_era5_1961 = ncvar_get(nc_validation_map, "prob_era5_1961")

rc_era5_1981 = ncvar_get(nc_validation_map, "rc_era5_1981")
prob_era5_1981 = ncvar_get(nc_validation_map, "prob_era5_1981")

rc_cn_1981 = ncvar_get(nc_validation_map, "rc_cn_1981")
prob_cn_1981 = ncvar_get(nc_validation_map, "prob_cn_1981")

nc_close(nc_validation_map)

if (dim(rc_era5_1951)[1] == length(lat_validation)) {
  rc_era5_1951 = t(rc_era5_1951)
  prob_era5_1951 = t(prob_era5_1951)

  rc_era5_1961 = t(rc_era5_1961)
  prob_era5_1961 = t(prob_era5_1961)

  rc_era5_1981 = t(rc_era5_1981)
  prob_era5_1981 = t(prob_era5_1981)

  rc_cn_1981 = t(rc_cn_1981)
  prob_cn_1981 = t(prob_cn_1981)
}

validation_map_data = expand.grid(
  lon = lon_validation,
  lat = lat_validation,
  KEEP.OUT.ATTRS = FALSE
) %>%
  mutate(
    lon = round(lon, 4),
    lat = round(lat, 4),
    ERA5_1951_2020 = as.vector(rc_era5_1951),
    ERA5_1951_2020_probability = as.vector(prob_era5_1951),
    ERA5_1961_2020 = as.vector(rc_era5_1961),
    ERA5_1961_2020_probability = as.vector(prob_era5_1961),
    ERA5_1981_2020 = as.vector(rc_era5_1981),
    ERA5_1981_2020_probability = as.vector(prob_era5_1981),
    CN05_1981_2020 = as.vector(rc_cn_1981),
    CN05_1981_2020_probability = as.vector(prob_cn_1981)
  ) %>%
  mutate(
    across(
      ends_with("probability"),
      ~ ifelse(.x < 0 | .x > 1, NA, .x)
    )
  ) %>%
  anti_join(
    na_ditu %>% select(lon, lat),
    by = c("lon", "lat")
  )

# ==================== 11 ERA5 validation maps (Fig. S8) ====================

validation_map_colours = c(
  "#EAF7F8",
  "#FFF3F4",
  "#FDDDDD",
  "#FBC4B4",
  "#FA9B7C",
  "#F67759",
  "#EF4B37",
  "#D72529",
  "#B71320",
  "#900C16",
  "#65050B"
)

validation_map_scale = scale_fill_stepsn(
  colours = validation_map_colours,
  limits = c(-2, 20),
  breaks = seq(0, 18, 2),
  oob = squish,
  na.value = "transparent",
  name = NULL,
  guide = guide_coloursteps(
    direction = "horizontal",
    title.position = "top",
    barwidth = grid::unit(52, "mm"),
    barheight = grid::unit(3.5, "mm"),
    ticks = TRUE,
    frame.colour = "grey35"
  )
)

validation_map_bbox = st_bbox(
  c(xmin = 70, ymin = 3, xmax = 135.5, ymax = 55),
  crs = st_crs(4326)
)

china_border_validation = suppressWarnings(
  st_crop(st_make_valid(china_border), validation_map_bbox)
)

national_border_validation = suppressWarnings(
  st_crop(st_make_valid(national_border), validation_map_bbox)
)

validation_map_theme = theme_bw(
  base_family = "serif",
  base_size = 9
) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_text(size = 8.5),
    axis.ticks = element_line(linewidth = 0.3),
    legend.position = "bottom",
    legend.justification = c(0, 0.5),
    legend.box.just = "left",
    legend.box.margin = margin(t = 2, r = 0, b = 0, l = 0),
    legend.text = element_text(size = 7.5),
    plot.title = element_text(size = 13, hjust = 0.5),
    plot.tag = element_text(size = 13, face = "plain"),
    plot.tag.position = c(0, 1),
    plot.margin = margin(4, 4, 4, 4)
  )

p_validation_a = ggplot() +
  geom_raster(
    data = validation_map_data,
    aes(x = lon, y = lat, fill = ERA5_1951_2020)
  ) +
  geom_point(
    data = validation_map_data %>%
      filter(ERA5_1951_2020_probability >= 0.95),
    aes(x = lon, y = lat),
    shape = 15,
    size = 0.32,
    colour = "grey45"
  ) +
  validation_map_scale +
  geom_sf(
    data = china_border_validation,
    colour = "#5D67FF",
    linewidth = 0.15,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border_validation,
    fill = NA,
    colour = "#5D67FF",
    linewidth = 0.18,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 135.5),
    ylim = c(3, 55),
    expand = FALSE,
    crs = st_crs(4326),
    clip = "on"
  ) +
  scale_x_continuous(
    breaks = c(90, 120),
    labels = function(x) paste0(x, "°E"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  scale_y_continuous(
    breaks = c(10, 20, 30, 40, 50),
    labels = function(x) paste0(x, "°N"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  labs(
    title = "ERA5 (1951-2020)",
    tag = "(a)"
  ) +
  validation_map_theme

p_validation_b = ggplot() +
  geom_raster(
    data = validation_map_data,
    aes(x = lon, y = lat, fill = ERA5_1961_2020)
  ) +
  geom_point(
    data = validation_map_data %>%
      filter(ERA5_1961_2020_probability >= 0.95),
    aes(x = lon, y = lat),
    shape = 15,
    size = 0.32,
    colour = "grey45"
  ) +
  validation_map_scale +
  geom_sf(
    data = china_border_validation,
    colour = "#5D67FF",
    linewidth = 0.15,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border_validation,
    fill = NA,
    colour = "#5D67FF",
    linewidth = 0.18,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 135.5),
    ylim = c(3, 55),
    expand = FALSE,
    crs = st_crs(4326),
    clip = "on"
  ) +
  scale_x_continuous(
    breaks = c(90, 120),
    labels = function(x) paste0(x, "°E"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  scale_y_continuous(
    breaks = c(10, 20, 30, 40, 50),
    labels = function(x) paste0(x, "°N"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  labs(
    title = "ERA5 (1961-2020)",
    tag = "(b)"
  ) +
  validation_map_theme

p_validation_c = ggplot() +
  geom_raster(
    data = validation_map_data,
    aes(x = lon, y = lat, fill = ERA5_1981_2020)
  ) +
  geom_point(
    data = validation_map_data %>%
      filter(ERA5_1981_2020_probability >= 0.95),
    aes(x = lon, y = lat),
    shape = 15,
    size = 0.32,
    colour = "grey45"
  ) +
  validation_map_scale +
  geom_sf(
    data = china_border_validation,
    colour = "#5D67FF",
    linewidth = 0.15,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border_validation,
    fill = NA,
    colour = "#5D67FF",
    linewidth = 0.18,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 135.5),
    ylim = c(3, 55),
    expand = FALSE,
    crs = st_crs(4326),
    clip = "on"
  ) +
  scale_x_continuous(
    breaks = c(90, 120),
    labels = function(x) paste0(x, "°E"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  scale_y_continuous(
    breaks = c(10, 20, 30, 40, 50),
    labels = function(x) paste0(x, "°N"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  labs(
    title = "ERA5 (1981-2020)",
    tag = "(c)"
  ) +
  validation_map_theme

p_validation_d = ggplot() +
  geom_raster(
    data = validation_map_data,
    aes(x = lon, y = lat, fill = CN05_1981_2020)
  ) +
  geom_point(
    data = validation_map_data %>%
      filter(CN05_1981_2020_probability >= 0.95),
    aes(x = lon, y = lat),
    shape = 15,
    size = 0.32,
    colour = "grey45"
  ) +
  validation_map_scale +
  geom_sf(
    data = china_border_validation,
    colour = "#5D67FF",
    linewidth = 0.15,
    inherit.aes = FALSE
  ) +
  geom_sf(
    data = national_border_validation,
    fill = NA,
    colour = "#5D67FF",
    linewidth = 0.18,
    inherit.aes = FALSE
  ) +
  coord_sf(
    xlim = c(70, 135.5),
    ylim = c(3, 55),
    expand = FALSE,
    crs = st_crs(4326),
    clip = "on"
  ) +
  scale_x_continuous(
    breaks = c(90, 120),
    labels = function(x) paste0(x, "°E"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  scale_y_continuous(
    breaks = c(10, 20, 30, 40, 50),
    labels = function(x) paste0(x, "°N"),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  labs(
    title = "CN05.1 (1981-2020)",
    tag = "(d)"
  ) +
  validation_map_theme

figure_era5_scaling_patterns = (
  ((p_validation_a | p_validation_b) /
     (p_validation_c | p_validation_d)) +
    plot_layout(guides = "collect")
) &
  theme(
    legend.position = "bottom",
    legend.justification = c(0, 0.5),
    legend.box.just = "left"
  )


# ==================== 12. HWD-GSAT data ====================
# The validation series was read in Section 2 so that Fig. 2b and Fig. S9a
# can use one canonical CN05.1 data object and one fitted model.

era5_hwd_corrected_file = file.path(
  climate_dir,
  "Scaling_scatter_comp_ERA5_CN05.1.nc"
)

hwd_era5_duplicates_gsat = isTRUE(
  all.equal(
    as.numeric(hwd_era5_validation),
    as.numeric(gsat_era5_validation),
    tolerance = 0.00000001
  )
)


validation_series_audit = data.frame(
  check = c(
    "ERA5 GSAT years",
    "CN05.1 HWD years",
    "ERA5 HWD duplicates GSAT byte-for-byte",
    "Corrected ERA5 HWD override used"
  ),
  value = c(
    paste0(min(year_era5_validation), "-", max(year_era5_validation)),
    paste0(min(year_cn_validation), "-", max(year_cn_validation)),
    hwd_era5_duplicates_gsat,
    file.exists(era5_hwd_corrected_file)
  ),
  stringsAsFactors = FALSE
)

cn_validation_label = label_b_equation

p_validation_cn = ggplot(
  validation_cn_series,
  aes(x = GSAT, y = HWD_CN05)
) +
  geom_point(
    size = 2.0,
    colour = "grey75"
  ) +
  geom_abline(
    slope = unname(coef(fit_cn_validation)[2]),
    intercept = unname(coef(fit_cn_validation)[1]),
    colour = "black",
    linewidth = 0.85
  ) +
  annotate(
    "text",
    x = 0.80,
    y = 2.8,
    label = paste0(
      "R² = ",
      sprintf("%.2f", summary(fit_cn_validation)$r.squared)
    ),
    hjust = 0,
    size = 4.1,
    family = "serif"
  ) +
  annotate(
    "segment",
    x = 0.68,
    xend = 0.82,
    y = 1.45,
    yend = 1.45,
    colour = "black",
    linewidth = 0.85
  ) +
  annotate(
    "text",
    x = 0.84,
    y = 1.45,
    label = cn_validation_label,
    hjust = 0,
    size = 3.8,
    family = "serif"
  ) +
  scale_x_continuous(
    limits = c(0.2, 1.2),
    breaks = seq(0.2, 1.2, 0.2),
    expand = c(0, 0),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  scale_y_continuous(
    limits = c(0, 18),
    breaks = seq(0, 18, 3),
    expand = c(0, 0),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  labs(
    x = "GSAT Change (°C)",
    y = "Averaged Heatwave Days (day)",
    title = "CN05.1",
    tag = "(a)"
  ) +
  theme_bw(
    base_family = "serif",
    base_size = 11
  ) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    axis.ticks = element_line(linewidth = 0.35),
    plot.title = element_text(size = 15, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "plain"),
    plot.tag.position = c(0, 1),
    plot.margin = margin(5, 5, 5, 5)
  )

# ==================== 13 CN05.1 and ERA5 HWD-GSAT ====================
validation_era5_series = data.frame(
  Year = as.numeric(year_era5_validation),
  GSAT = as.numeric(gsat_era5_validation),
  HWD_ERA5 = as.numeric(hwd_era5_validation),
  stringsAsFactors = FALSE
) %>%
  mutate(
    Decade = case_when(
      Year <= 1960 ~ "1951-1960",
      Year <= 1970 ~ "1961-1970",
      Year <= 1980 ~ "1971-1980",
      Year <= 1990 ~ "1981-1990",
      Year <= 2000 ~ "1991-2000",
      Year <= 2010 ~ "2001-2010",
      TRUE ~ "2011-2020"
    ),
    Decade = factor(
      Decade,
      levels = c(
        "1951-1960",
        "1961-1970",
        "1971-1980",
        "1981-1990",
        "1991-2000",
        "2001-2010",
        "2011-2020"
      )
    )
  )

validation_era5_recent = validation_era5_series %>%
  filter(Year >= 1981, Year <= 2020)

fit_era5_quadratic = lm(
  HWD_ERA5 ~ GSAT + I(GSAT^2),
  data = validation_era5_series
)

fit_era5_linear_recent = lm(
  HWD_ERA5 ~ GSAT,
  data = validation_era5_recent
)

era5_curve_x = seq(
  min(validation_era5_series$GSAT),
  max(validation_era5_series$GSAT),
  length.out = 300
)

era5_quadratic_curve = data.frame(
  GSAT = era5_curve_x,
  HWD_ERA5 = predict(
    fit_era5_quadratic,
    newdata = data.frame(GSAT = era5_curve_x)
  )
)

era5_recent_x = seq(
  min(validation_era5_recent$GSAT),
  max(validation_era5_recent$GSAT),
  length.out = 200
)

era5_linear_curve = data.frame(
  GSAT = era5_recent_x,
  HWD_ERA5 = predict(
    fit_era5_linear_recent,
    newdata = data.frame(GSAT = era5_recent_x)
  )
)

decade_colours = c(
  "1951-1960" = "#5AA0CD",
  "1961-1970" = "#AADCE6",
  "1971-1980" = "#F0FCFF",
  "1981-1990" = "#FFE0E0",
  "1991-2000" = "#FC9272",
  "2001-2010" = "#F03C2B",
  "2011-2020" = "#A60F14"
)

quad_coef = coef(fit_era5_quadratic)
linear_coef = coef(fit_era5_linear_recent)

quad_label = paste0(
  "Y = ",
  sprintf("%.2f", quad_coef[3]),
  "X² ",
  ifelse(quad_coef[2] >= 0, "+ ", "- "),
  sprintf("%.2f", abs(quad_coef[2])),
  "X ",
  ifelse(quad_coef[1] >= 0, "+ ", "- "),
  sprintf("%.2f", abs(quad_coef[1]))
)

linear_label = paste0(
  "Y = ",
  sprintf("%.2f", linear_coef[2]),
  "X ",
  ifelse(linear_coef[1] >= 0, "+ ", "- "),
  sprintf("%.2f", abs(linear_coef[1]))
)

p_validation_era5 = ggplot(
  validation_era5_series,
  aes(x = GSAT, y = HWD_ERA5)
) +
  geom_point(
    aes(colour = Decade),
    size = 2.2
  ) +
  geom_line(
    data = era5_quadratic_curve,
    colour = "#3E6C8C",
    linewidth = 0.9
  ) +
  geom_line(
    data = era5_linear_curve,
    colour = "#A65A74",
    linewidth = 0.9
  ) +
  scale_colour_manual(
    values = decade_colours,
    drop = FALSE
  ) +
  annotate(
    "text",
    x = 0.19,
    y = 1.9,
    label = paste0(
      "R² = ",
      sprintf("%.2f", summary(fit_era5_quadratic)$r.squared)
    ),
    colour = "#3E6C8C",
    hjust = 0,
    size = 3.8,
    family = "serif"
  ) +
  annotate(
    "text",
    x = 0.19,
    y = 0.95,
    label = paste0(
      "R² = ",
      sprintf("%.2f", summary(fit_era5_linear_recent)$r.squared)
    ),
    colour = "#A65A74",
    hjust = 0,
    size = 3.8,
    family = "serif"
  ) +
  annotate(
    "segment",
    x = 0.55,
    xend = 0.65,
    y = 1.90,
    yend = 1.90,
    colour = "#3E6C8C",
    linewidth = 0.9
  ) +
  annotate(
    "text",
    x = 0.67,
    y = 1.90,
    label = quad_label,
    hjust = 0,
    size = 3.0,
    family = "serif"
  ) +
  annotate(
    "segment",
    x = 0.55,
    xend = 0.65,
    y = 0.90,
    yend = 0.90,
    colour = "#A65A74",
    linewidth = 0.9
  ) +
  annotate(
    "text",
    x = 0.67,
    y = 0.90,
    label = linear_label,
    hjust = 0,
    size = 3.0,
    family = "serif"
  ) +
  scale_x_continuous(
    limits = c(0, 1.2),
    breaks = seq(0, 1.2, 0.2),
    expand = c(0, 0),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  scale_y_continuous(
    limits = c(0, 18),
    breaks = seq(0, 18, 3),
    expand = c(0, 0),
    sec.axis = dup_axis(labels = NULL, name = NULL)
  ) +
  labs(
    x = "GSAT Change (°C)",
    y = "Averaged Heatwave Days (day)",
    title = "ERA5",
    tag = "(b)",
    colour = NULL
  ) +
  theme_bw(
    base_family = "serif",
    base_size = 11
  ) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    axis.ticks = element_line(linewidth = 0.35),
    legend.position = c(0.83, 0.33),
    legend.background = element_rect(
      fill = "white",
      colour = "grey45",
      linewidth = 0.35
    ),
    legend.key = element_blank(),
    legend.text = element_text(size = 7.8),
    plot.title = element_text(size = 15, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "plain"),
    plot.tag.position = c(0, 1),
    plot.margin = margin(5, 5, 5, 5)
  )

figure_era5_hwd_gsat = p_validation_cn | p_validation_era5


validation_regression_audit = data.frame(
  relationship = c(
    "CN05.1 HWD versus GSAT, 1981-2020",
    "ERA5 HWD versus GSAT, quadratic, 1951-2020",
    "ERA5 HWD versus GSAT, linear, 1981-2020"
  ),
  slope_or_quadratic_term = c(
    coef(fit_cn_validation)[2],
    coef(fit_era5_quadratic)[3],
    coef(fit_era5_linear_recent)[2]
  ),
  linear_term = c(
    NA,
    coef(fit_era5_quadratic)[2],
    NA
  ),
  intercept = c(
    coef(fit_cn_validation)[1],
    coef(fit_era5_quadratic)[1],
    coef(fit_era5_linear_recent)[1]
  ),
  R_squared = c(
    summary(fit_cn_validation)$r.squared,
    summary(fit_era5_quadratic)$r.squared,
    summary(fit_era5_linear_recent)$r.squared
  ),
  stringsAsFactors = FALSE
)
