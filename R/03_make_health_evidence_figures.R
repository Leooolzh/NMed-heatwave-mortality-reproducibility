############################################################################
# 03. Make health-method evidence figures
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(ggplot2)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. Files ====================
required_files = c(
  file.path(table_dir, "Table_S1_heatwave_definition_QAIC.csv"),
  file.path(table_dir, "Table_S4a_climate_zone_pooled_RR.csv"),
  file.path(table_dir, "Table_S4b_city_inputs_by_climate_zone.csv")
)

# ==================== 2. pooled RR by climate zone ====================
zone_RR = read.csv(
  file.path(table_dir, "Table_S4a_climate_zone_pooled_RR.csv"),
  stringsAsFactors = FALSE
) %>%
  arrange(Assigned_RR)

zone_RR$Climate_zone = factor(
  zone_RR$Climate_zone,
  levels = zone_RR$Climate_zone
)

p_zone = ggplot(zone_RR, aes(x = Assigned_RR, y = Climate_zone)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey45") +
  geom_errorbarh(
    aes(xmin = Assigned_low, xmax = Assigned_high),
    height = 0.18,
    colour = "black"
  ) +
  geom_point(shape = 18, size = 3.2, colour = "#C43C2B") +
  labs(
    x = "Climate-zone pooled RR (95% CI)",
    y = NULL
  ) +
  theme_classic(base_family = "serif", base_size = 10)


# ==================== 4. City-specific values ====================
city_RR = read.csv(
  file.path(table_dir, "Table_S4b_city_inputs_by_climate_zone.csv"),
  stringsAsFactors = FALSE
)

p_city = ggplot(
  city_RR,
  aes(x = RR, y = reorder(City, RR))
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey45"
  ) +
  geom_errorbarh(
    aes(
      xmin = CI_low,
      xmax = CI_high
    ),
    height = 0.15,
    colour = "black"
  ) +
  geom_point(
    size = 2.0,
    colour = "#9CC6D4"
  ) +
  facet_wrap(
    ~ Climate_zone,
    scales = "free_y",
    ncol = 2,
    axes = "all_x",
    axis.labels = "all_x"
  ) +
  labs(
    x = "City-specific RR (95% CI)",
    y = NULL
  ) +
  theme_classic(
    base_family = "serif",
    base_size = 8
  ) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"),

    # Ensure that the repeated x-axes remain visible
    axis.line.x = element_line(
      colour = "black",
      linewidth = 0.35
    ),
    axis.ticks.x = element_line(
      colour = "black",
      linewidth = 0.35
    ),
    axis.text.x = element_text(
      colour = "black",
      size = 7
    ),

    # Keep the overall x-axis title only once
    axis.title.x = element_text(
      size = 8,
      margin = margin(t = 5)
    )
  )
