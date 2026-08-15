############################################################################
# 24. Figure 1.
#
# data from：
# 1. data/included/maps/bou2_4l.shp；
# 2. data/included/maps/全国数据.shp；
# 3. data/included/maps/na_ditu.csv。

############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(ggspatial)
library(patchwork)

source("config/config.R")

options(scipen = 999)
sf_use_s2(FALSE)

# ==================== 1. File paths ====================
heatwave_dir = file.path(intermediate_dir, "heatwave")
population_dir = file.path(intermediate_dir, "population")
AD_dir = file.path(intermediate_dir, "AN")
exposure_dir = file.path(intermediate_dir, "exposure")
map_dir = file.path(included_dir, "maps")

nation_HWD_file = file.path(heatwave_dir, "nation_HWdays_data.csv")
grid_HWD_file = file.path(heatwave_dir, "grid_HWdays_data.csv")
province_HWD_file = file.path(heatwave_dir, "province_HWdays_data.csv")

grid_AD_file = file.path(AD_dir, "AN_all_grid.csv")
grid_AD_low_file = file.path(AD_dir, "AN_all_grid_low.csv")
grid_AD_upper_file = file.path(AD_dir, "AN_all_grid_upper.csv")
province_AD_file = file.path(AD_dir, "AN_all_prov.csv")
nation_AD_file = file.path(AD_dir, "AN_all_nation.csv")
nation_AD_low_file = file.path(AD_dir, "AN_all_nation_low.csv")
nation_AD_upper_file = file.path(AD_dir, "AN_all_nation_upper.csv")

grid_pop_file = file.path(population_dir, "grid_pop.csv")
province_pop_file = file.path(population_dir, "province_pop_data.csv")
province_exposure_file = file.path(exposure_dir, "province_heatwave_person_days.csv")

bou2_file = file.path(map_dir, "bou2_4l.shp")
national_boundary_file = file.path(map_dir, "全国数据.shp")
na_ditu_file = file.path(map_dir, "na_ditu.csv")

province_info_file = file.path(
  included_dir,
  "national",
  "province_RR_lag0_2.csv"
)

required_files = c(
  nation_HWD_file,
  grid_HWD_file,
  province_HWD_file,
  grid_AD_file,
  grid_AD_low_file,
  grid_AD_upper_file,
  province_AD_file,
  nation_AD_file,
  nation_AD_low_file,
  nation_AD_upper_file,
  grid_pop_file,
  province_pop_file,
  province_exposure_file,
  bou2_file,
  national_boundary_file,
  na_ditu_file,
  province_info_file
)

# ==================== 2. Map and border data ====================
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

# ==================== 3. Read in HWD, AD and population data ====================
year_columns_HWD = paste0("y", 1981:2020)
year_columns_AD = as.character(1981:2020)

grid_HWD = read.csv(
  grid_HWD_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_AD = read.csv(
  grid_AD_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_AD_low = read.csv(
  grid_AD_low_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_AD_upper = read.csv(
  grid_AD_upper_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_pop = read.csv(
  grid_pop_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  arrange(province, lon, lat)

grid_HWD_long = grid_HWD %>%
  pivot_longer(
    cols = all_of(year_columns_HWD),
    names_to = "Year",
    values_to = "HWD"
  ) %>%
  mutate(
    Year = as.numeric(gsub("[^0-9]", "", Year)),
    lon = round(as.numeric(lon), 4),
    lat = round(as.numeric(lat), 4)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

grid_AD_long = grid_AD %>%
  pivot_longer(
    cols = all_of(year_columns_AD),
    names_to = "Year",
    values_to = "AD"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    lon = round(as.numeric(lon), 4),
    lat = round(as.numeric(lat), 4)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

grid_AD_low_long = grid_AD_low %>%
  pivot_longer(
    cols = all_of(year_columns_AD),
    names_to = "Year",
    values_to = "AD_low"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    lon = round(as.numeric(lon), 4),
    lat = round(as.numeric(lat), 4)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

grid_AD_upper_long = grid_AD_upper %>%
  pivot_longer(
    cols = all_of(year_columns_AD),
    names_to = "Year",
    values_to = "AD_upper"
  ) %>%
  mutate(
    Year = as.numeric(Year),
    lon = round(as.numeric(lon), 4),
    lat = round(as.numeric(lat), 4)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

grid_pop_long = grid_pop %>%
  pivot_longer(
    cols = all_of(year_columns_HWD),
    names_to = "Year",
    values_to = "population"
  ) %>%
  mutate(
    Year = as.numeric(gsub("[^0-9]", "", Year)),
    lon = round(as.numeric(lon), 4),
    lat = round(as.numeric(lat), 4)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

# ==================== 4. ====================
nation_HWD = read.csv(
  nation_HWD_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  transmute(
    Year = as.numeric(gsub("[^0-9]", "", year)),
    HWD = as.numeric(mean)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

nation_AD = read.csv(
  nation_AD_file,
  header = TRUE,
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    Year = as.numeric(Year),
    AD = as.numeric(Value)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

nation_AD_low = read.csv(
  nation_AD_low_file,
  header = TRUE,
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    Year = as.numeric(Year),
    AD_low = as.numeric(Value)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

nation_AD_upper = read.csv(
  nation_AD_upper_file,
  header = TRUE,
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(
    Year = as.numeric(Year),
    AD_upper = as.numeric(Value)
  ) %>%
  filter(Year >= 1981, Year <= 2020)

national = nation_HWD %>%
  left_join(nation_AD, by = "Year") %>%
  left_join(nation_AD_low, by = "Year") %>%
  left_join(nation_AD_upper, by = "Year") %>%
  arrange(Year)

# ==================== 5. Figure 1 ====================
grid_change = grid_HWD_long %>%
  group_by(province, lon, lat) %>%
  summarise(
    HWD_baseline = mean(
      HWD[Year >= map_baseline_start & Year <= map_baseline_end],
      na.rm = TRUE
    ),
    HWD_recent = mean(
      HWD[Year >= map_recent_start & Year <= map_recent_end],
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  left_join(
    grid_AD_long %>%
      group_by(province, lon, lat) %>%
      summarise(
        AD_baseline = mean(
          AD[Year >= map_baseline_start & Year <= map_baseline_end],
          na.rm = TRUE
        ),
        AD_recent = mean(
          AD[Year >= map_recent_start & Year <= map_recent_end],
          na.rm = TRUE
        ),
        .groups = "drop"
      ),
    by = c("province", "lon", "lat")
  ) %>%
  mutate(
    HWD_change = HWD_recent - HWD_baseline,
    AD_change = AD_recent - AD_baseline
  ) %>%
  anti_join(
    na_ditu %>% select(lon, lat),
    by = c("lon", "lat")
  )

# ==================== 6. Calculate mortality rate/100,000, HWD, AD, and person-day ====================
province_info = read.csv(
  province_info_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  select(province, province_english, region)

province_exposure_year = read.csv(
  province_exposure_file,
  header = TRUE,
  check.names = FALSE,
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
) %>%
  transmute(
    province = province,
    Year = as.numeric(Year),
    heatwave_person_days = as.numeric(heatwave_person_days)
  )

province_HWD_year = grid_HWD_long %>%
  group_by(province, Year) %>%
  summarise(
    HWD = mean(HWD, na.rm = TRUE),
    .groups = "drop"
  )

province_AD_year = grid_AD_long %>%
  group_by(province, Year) %>%
  summarise(
    AD = sum(AD, na.rm = TRUE),
    .groups = "drop"
  )

province_pop_year = grid_pop_long %>%
  group_by(province, Year) %>%
  summarise(
    population = sum(population, na.rm = TRUE),
    .groups = "drop"
  )

province_year = province_HWD_year %>%
  left_join(province_AD_year, by = c("province", "Year")) %>%
  left_join(province_pop_year, by = c("province", "Year")) %>%
  left_join(province_exposure_year, by = c("province", "Year")) %>%
  mutate(
    AD_rate_per_100000 = AD / population * 100000,
    population_weighted_HWD = heatwave_person_days / population
  )

province_period = province_year %>%
  group_by(province) %>%
  summarise(
    HWD_baseline = mean(
      HWD[Year >= map_baseline_start & Year <= map_baseline_end],
      na.rm = TRUE
    ),
    HWD_recent = mean(
      HWD[Year >= map_recent_start & Year <= map_recent_end],
      na.rm = TRUE
    ),
    AD_baseline = mean(
      AD[Year >= map_baseline_start & Year <= map_baseline_end],
      na.rm = TRUE
    ),
    AD_recent = mean(
      AD[Year >= map_recent_start & Year <= map_recent_end],
      na.rm = TRUE
    ),
    AD_rate_baseline_per_100000 =
      sum(
        AD[Year >= map_baseline_start & Year <= map_baseline_end],
        na.rm = TRUE
      ) /
      sum(
        population[Year >= map_baseline_start & Year <= map_baseline_end],
        na.rm = TRUE
      ) * 100000,
    AD_rate_recent_per_100000 =
      sum(
        AD[Year >= map_recent_start & Year <= map_recent_end],
        na.rm = TRUE
      ) /
      sum(
        population[Year >= map_recent_start & Year <= map_recent_end],
        na.rm = TRUE
      ) * 100000,
    population_weighted_HWD_baseline =
      sum(
        heatwave_person_days[Year >= map_baseline_start & Year <= map_baseline_end],
        na.rm = TRUE
      ) /
      sum(
        population[Year >= map_baseline_start & Year <= map_baseline_end],
        na.rm = TRUE
      ),
    population_weighted_HWD_recent =
      sum(
        heatwave_person_days[Year >= map_recent_start & Year <= map_recent_end],
        na.rm = TRUE
      ) /
      sum(
        population[Year >= map_recent_start & Year <= map_recent_end],
        na.rm = TRUE
      ),
    recent_population_million = mean(
      population[Year >= map_recent_start & Year <= map_recent_end],
      na.rm = TRUE
    ) / 1000000,
    cumulative_AD = sum(AD, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    HWD_change = HWD_recent - HWD_baseline,
    AD_change = AD_recent - AD_baseline,
    AD_rate_change_per_100000 =
      AD_rate_recent_per_100000 -
      AD_rate_baseline_per_100000,
    population_weighted_HWD_change =
      population_weighted_HWD_recent -
      population_weighted_HWD_baseline
  ) %>%
  left_join(province_info, by = "province")

province_rate_map = grid_change %>%
  select(province, lon, lat) %>%
  distinct() %>%
  left_join(
    province_period %>%
      select(province, AD_rate_change_per_100000),
    by = "province"
  ) %>%
  anti_join(
    na_ditu %>% select(lon, lat),
    by = c("lon", "lat")
  )

# ==================== 7. Figure 1a, 1c ====================
line_theme = theme_classic(
  base_family = "serif",
  base_size = 10
) +
  theme(
    plot.tag = element_text(face = "bold"),
    plot.margin = margin(5, 5, 5, 5)
  )

p_1a = ggplot(
  national,
  aes(x = Year, y = HWD)
) +
  geom_line(
    linewidth = 0.65,
    colour = "black"
  ) +
  scale_x_continuous(
    limits = c(1981, 2020),
    breaks = c(1981, 1990, 2000, 2010, 2020),
    expand = c(0, 0)
  ) +
  labs(
    x = "Year",
    y = "Annual HWD (days)",
    tag = "(a)"
  ) +
  line_theme

p_1c = ggplot(
  national,
  aes(x = Year, y = AD / 1000)
) +
  geom_ribbon(
    aes(
      ymin = AD_low / 1000,
      ymax = AD_upper / 1000
    ),
    fill = "grey80"
  ) +
  geom_line(
    linewidth = 0.65,
    colour = "black"
  ) +
  scale_x_continuous(
    limits = c(1981, 2020),
    breaks = c(1981, 1990, 2000, 2010, 2020),
    expand = c(0, 0)
  ) +
  labs(
    x = "Year",
    y = "AD (thousand deaths)",
    tag = "(c)"
  ) +
  line_theme

# ==================== 8. Figure 1b,1d ====================
hwd_breaks = c(-Inf, 0, 2.5, 5, 7.5, 10, Inf)
hwd_labels = c("<0", "0-2.5", "2.5-5", "5-7.5", "7.5-10", ">10")

ad_breaks = c(-Inf, 0, 1, 10, 25, 50, Inf)
ad_labels = c("<0", "0-1", "1-10", "10-25", "25-50", ">50")

map_grid = grid_change %>%
  mutate(
    HWD_class = cut(
      HWD_change,
      breaks = hwd_breaks,
      labels = hwd_labels,
      right = FALSE
    ),
    AD_class = cut(
      AD_change,
      breaks = ad_breaks,
      labels = ad_labels,
      right = FALSE
    )
  )

map_colours = c(
  "#B7E3E7",
  "#FFF7BC",
  "#FEC44F",
  "#FE9929",
  "#D95F0E",
  "#8C2D04"
)

map_theme = theme_void(base_family = "serif") +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 8),
    plot.tag = element_text(face = "bold"),
    plot.margin = margin(4, 4, 4, 4)
  )

p_1b = ggplot() +
  geom_tile(
    data = map_grid,
    aes(x = lon, y = lat, fill = HWD_class),
    width = 0.5,
    height = 0.5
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
  scale_fill_manual(
    values = setNames(map_colours, hwd_labels),
    drop = FALSE,
    na.value = "transparent",
    name = "HWD increase\n(days)"
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(0, 54),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  labs(tag = "(b)") +
  map_theme

p_1d = ggplot() +
  geom_tile(
    data = map_grid,
    aes(x = lon, y = lat, fill = AD_class),
    width = 0.5,
    height = 0.5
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
  scale_fill_manual(
    values = setNames(map_colours, ad_labels),
    drop = FALSE,
    na.value = "transparent",
    name = "AD increase\n(deaths yr-1)"
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(0, 54),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  labs(tag = "(d)") +
  map_theme

# ==================== 9. Figure 1e ====================
region_colours = c(
  "Central China" = "#C84B3C",
  "East China" = "#1685B8",
  "North China" = "#E69F00",
  "Northeast China" = "#009E73",
  "Northwest China" = "#7B61A8",
  "South China" = "#6B8E9B",
  "Southwest China" = "#E5B82E"
)

province_rank = province_period %>%
  arrange(desc(cumulative_AD)) %>%
  mutate(
    province_english = factor(
      province_english,
      levels = province_english
    ),
    cumulative_AD_thousand = cumulative_AD / 1000
  )

p_1e = ggplot(
  province_rank,
  aes(x = province_english, y = cumulative_AD_thousand)
) +
  geom_segment(
    aes(
      xend = province_english,
      y = 0,
      yend = cumulative_AD_thousand
    ),
    colour = "grey75",
    linewidth = 0.5
  ) +
  geom_point(
    aes(colour = region),
    size = 2.2
  ) +
  scale_colour_manual(
    values = region_colours,
    drop = FALSE
  ) +
  labs(
    x = NULL,
    y = "Cumulative AD (thousand deaths)",
    colour = NULL,
    tag = "(e)"
  ) +
  theme_classic(
    base_family = "serif",
    base_size = 9
  ) +
  theme(
    axis.text.x = element_text(
      angle = 55,
      hjust = 1
    ),
    legend.position = "top",
    plot.tag = element_text(face = "bold")
  )

figure_1 = (p_1a | p_1b) /
  (p_1c | p_1d) /
  p_1e +
  plot_layout(heights = c(1, 1, 0.9))

# ==================== 10. Provincial diagnostics ====================
absolute_cor = cor.test(
  province_period$HWD_change,
  province_period$AD_change,
  method = "pearson"
)

rate_cor = cor.test(
  province_period$HWD_change,
  province_period$AD_rate_change_per_100000,
  method = "pearson"
)

person_day_cor = cor.test(
  province_period$population_weighted_HWD_change,
  province_period$AD_rate_change_per_100000,
  method = "pearson"
)

p_diag_absolute = ggplot(
  province_period,
  aes(
    x = HWD_change,
    y = AD_change / 1000,
    colour = region,
    size = recent_population_million
  )
) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey70") +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey70") +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    se = TRUE,
    colour = "grey35",
    fill = "grey85",
    linetype = 2,
    linewidth = 0.7
  ) +
  geom_point(alpha = 0.95) +
  geom_text(
    aes(label = province_english),
    size = 2.7,
    check_overlap = TRUE,
    vjust = -0.7,
    show.legend = FALSE
  ) +
  scale_colour_manual(values = region_colours) +
  scale_size_continuous(
    range = c(2.2, 7.0),
    name = paste0(
      "Mean population in\n",
      map_recent_start,
      "-",
      map_recent_end,
      " (million)"
    )
  ) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.05,
    vjust = 1.2,
    label = paste0(
      "Pearson r = ",
      round(unname(absolute_cor$estimate), 2),
      "\nR² = ",
      round(unname(absolute_cor$estimate)^2, 2)
    ),
    size = 3.3
  ) +
  labs(
    x = paste0(
      "Change in mean annual HWD\n(",
      map_recent_start, "-", map_recent_end,
      " minus ",
      map_baseline_start, "-", map_baseline_end,
      ", days)"
    ),
    y = "Change in mean annual AD\n(thousand deaths)",
    colour = NULL,
    tag = "(a)"
  ) +
  theme_classic(base_family = "serif", base_size = 10) +
  theme(
    legend.position = "right",
    plot.tag = element_text(face = "bold")
  )

p_diag_rate = ggplot(
  province_period,
  aes(
    x = HWD_change,
    y = AD_rate_change_per_100000,
    colour = region
  )
) +
  geom_hline(yintercept = 0, linetype = 2, colour = "grey70") +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey70") +
  geom_smooth(
    aes(group = 1),
    method = "lm",
    se = TRUE,
    colour = "grey35",
    fill = "grey85",
    linetype = 2,
    linewidth = 0.7
  ) +
  geom_point(size = 3.0) +
  geom_text(
    aes(label = province_english),
    size = 2.7,
    check_overlap = TRUE,
    vjust = -0.7,
    show.legend = FALSE
  ) +
  scale_colour_manual(values = region_colours) +
  annotate(
    "text",
    x = -Inf,
    y = Inf,
    hjust = -0.05,
    vjust = 1.2,
    label = paste0(
      "Pearson r = ",
      round(unname(rate_cor$estimate), 2),
      "\nR² = ",
      round(unname(rate_cor$estimate)^2, 2)
    ),
    size = 3.3
  ) +
  labs(
    x = paste0(
      "Change in mean annual HWD\n(",
      map_recent_start, "-", map_recent_end,
      " minus ",
      map_baseline_start, "-", map_baseline_end,
      ", days)"
    ),
    y = "Change in crude annual AD rate\n(deaths per 100,000 population)",
    colour = NULL,
    tag = "(b)"
  ) +
  theme_classic(base_family = "serif", base_size = 10) +
  theme(
    legend.position = "none",
    plot.tag = element_text(face = "bold")
  )

province_diagnostic = p_diag_absolute | p_diag_rate

# ==================== 11. Change in mortality rate per 100,000 ====================
rate_limit = max(
  abs(province_rate_map$AD_rate_change_per_100000),
  na.rm = TRUE
)

p_rate_map = ggplot() +
  geom_tile(
    data = province_rate_map,
    aes(
      x = lon,
      y = lat,
      fill = AD_rate_change_per_100000
    ),
    width = 0.5,
    height = 0.5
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
  scale_fill_gradient2(
    low = "#3B8BC2",
    mid = "white",
    high = "#D7301F",
    midpoint = 0,
    limits = c(-rate_limit, rate_limit),
    name = "Change in AD rate\nper 100,000",
    na.value = "transparent"
  ) +
  coord_sf(
    xlim = c(70, 140),
    ylim = c(0, 54),
    expand = FALSE,
    crs = st_crs(4326)
  ) +
  annotation_scale(style = "ticks") +
  labs(
    title = "Change in provincial heatwave-attributable mortality rate"
  ) +
  map_theme +
  theme(
    plot.title = element_text(hjust = 0.5, size = 10)
  )

# ==================== 12. Output ===================
write.csv(
  national,
  file.path(source_data_dir, "Figure1_national_HWD_AD_source_data.csv"),
  row.names = FALSE
)

write.csv(
  map_grid,
  file.path(source_data_dir, "Figure1_grid_HWD_AD_change_source_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  province_period,
  file.path(source_data_dir, "Figure_R3_province_diagnostic_source_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  province_year,
  file.path(table_dir, "Table_province_annual_heatwave_mortality_rate_per100000.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

province_statistics = data.frame(
  comparison = c(
    "Province area-mean HWD change versus absolute AD change",
    "Province area-mean HWD change versus crude AD-rate change",
    "Province population-weighted HWD change versus crude AD-rate change"
  ),
  pearson_r = c(
    unname(absolute_cor$estimate),
    unname(rate_cor$estimate),
    unname(person_day_cor$estimate)
  ),
  p_value = c(
    absolute_cor$p.value,
    rate_cor$p.value,
    person_day_cor$p.value
  ),
  R_squared = c(
    unname(absolute_cor$estimate)^2,
    unname(rate_cor$estimate)^2,
    unname(person_day_cor$estimate)^2
  ),
  stringsAsFactors = FALSE
)

write.csv(
  province_statistics,
  file.path(table_dir, "Table_R3_province_HWD_AD_statistics.csv"),
  row.names = FALSE
)
