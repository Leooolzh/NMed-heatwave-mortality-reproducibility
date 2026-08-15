############################################################################
# 09. Make the emissions-accounting figures
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(sf)
library(rnaturalearth)
library(treemapify)
library(scales)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. Read emission files ====================
input_file = file.path(intermediate_dir, "emissions_objects.rds")
check_required_files(input_file, "calculated emissions objects")

objects = readRDS(input_file)

country_cumulative = objects$country_cumulative
treemap_data = objects$treemap_data
selected_emitter_cumulative = objects$selected_emitter_cumulative
selected_emitter_trajectory = objects$selected_emitter_trajectory
continent_cumulative = objects$continent_cumulative
continent_trajectory = objects$continent_trajectory
political_group_cumulative = objects$political_group_cumulative
income_cumulative = objects$income_cumulative

# ==================== 2. Coloring ====================
continent_colours = c(
  "Africa" = "#7B95C6",
  "North America" = "#C85E62",
  "Asia" = "#67A583",
  "Europe" = "#F47254",
  "South America" = "#49C2D9",
  "Oceania" = "#A6A6A6"
)

# ==================== 3. Figure 3a ====================
world = rnaturalearth::ne_countries(
  scale = "medium",
  returnclass = "sf"
) %>%
  st_make_valid() %>%
  mutate(
    join_iso3 = case_when(
      !is.na(iso_a3) & iso_a3 != "-99" ~ iso_a3,
      !is.na(adm0_a3) & adm0_a3 != "-99" ~ adm0_a3,
      TRUE ~ NA_character_
    )
  )

map_data = country_cumulative %>%
  select(iso3c, primary_share_percent)

world_map = world %>%
  left_join(map_data, by = c("join_iso3" = "iso3c"))

p_3a = ggplot(world_map) +
  geom_sf(
    aes(fill = primary_share_percent),
    colour = "grey55",
    linewidth = 0.08
  ) +
  scale_fill_gradient(
    low = "#FEE8E5",
    high = "#8B0000",
    limits = c(0, 30),
    oob = squish,
    na.value = "grey90",
    name = "Contribution (%)"
  ) +
  coord_sf(
    xlim = c(-180, 180),
    ylim = c(-60, 85),
    expand = FALSE
  ) +
  labs(tag = "(a)") +
  theme_void(base_family = "serif") +
  theme(
    legend.position = "right",
    plot.tag = element_text(face = "bold", size = 11)
  )

# ==================== 4. Figure 3b ====================
income_bar = income_cumulative %>%
  mutate(
    label = case_when(
      income_group == "High-income countries" ~ "High-income",
      income_group == "Upper-middle-income countries" ~ "Upper-middle-\nincome",
      income_group == "Lower-middle-income countries" ~ "Lower-middle-\nincome",
      income_group == "Low-income countries" ~ "Low-income",
      TRUE ~ income_group
    ),
    block = case_when(
      income_group %in% c(
        "High-income countries",
        "Upper-middle-income countries"
      ) ~ "Higher-income group",
      TRUE ~ "Lower-income group"
    )
  ) %>%
  select(
    label,
    block,
    primary_share_percent,
    accounting_range_low,
    accounting_range_high
  )

group_bar = political_group_cumulative %>%
  filter(group %in% c("OECD", "G7", "BRICS-5")) %>%
  transmute(
    label = group,
    block = case_when(
      group %in% c("OECD", "G7") ~ "Higher-income group",
      TRUE ~ "Lower-income group"
    ),
    primary_share_percent,
    accounting_range_low,
    accounting_range_high
  )

panel_b_order = c(
  "High-income",
  "OECD",
  "G7",
  "Upper-middle-\nincome",
  "BRICS-5",
  "Lower-middle-\nincome",
  "Low-income"
)

panel_b_data = bind_rows(income_bar, group_bar) %>%
  filter(label %in% panel_b_order) %>%
  mutate(label = factor(label, levels = panel_b_order)) %>%
  arrange(label)

p_3b = ggplot(
  panel_b_data,
  aes(x = label, y = primary_share_percent, fill = block)
) +
  geom_col(width = 0.72) +
  geom_errorbar(
    aes(
      ymin = accounting_range_low,
      ymax = accounting_range_high
    ),
    width = 0.22,
    linewidth = 0.6,
    colour = "black"
  ) +
  scale_fill_manual(
    values = c(
      "Higher-income group" = "#8B0000",
      "Lower-income group" = "#F4A261"
    ),
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = c(0, 25, 50, 75, 100),
    expand = c(0, 0)
  ) +
  labs(
    x = NULL,
    y = "Contribution (%)",
    tag = "(b)"
  ) +
  theme_classic(base_family = "serif", base_size = 10) +
  theme(
    axis.text.x = element_text(angle = 50, hjust = 1),
    plot.tag = element_text(face = "bold")
  )

# ==================== 5. Figure 3c ====================
donut_data = continent_cumulative %>%
  mutate(
    continent = as.character(continent_final)
  ) %>%
  select(continent, primary_share_percent) %>%
  tidyr::uncount(2, .id = "slice") %>%
  mutate(
    category = ifelse(slice == 1, continent, "Rest of world"),
    value = ifelse(
      slice == 1,
      primary_share_percent,
      100 - primary_share_percent
    )
  )

donut_labels = continent_cumulative %>%
  transmute(
    continent = as.character(continent_final),
    label = paste0(round(primary_share_percent, 1), "%")
  )

p_3c = ggplot(
  donut_data,
  aes(x = 2, y = value, fill = category)
) +
  geom_col(width = 0.85, colour = "white", linewidth = 0.25) +
  coord_polar(theta = "y") +
  xlim(0.5, 2.5) +
  facet_wrap(
    ~ continent,
    ncol = 3
  ) +
  geom_text(
    data = donut_labels,
    aes(x = 0.5, y = 0, label = label),
    inherit.aes = FALSE,
    family = "serif",
    size = 3.6
  ) +
  scale_fill_manual(
    values = c(
      continent_colours,
      "Rest of world" = "grey85"
    ),
    guide = "none"
  ) +
  labs(tag = "(c)") +
  theme_void(base_family = "serif") +
  theme(
    strip.text = element_text(size = 9.5),
    plot.tag = element_text(face = "bold", size = 11)
  )

# ==================== 6. Figure 3d ====================
p_3d = ggplot(
  continent_trajectory,
  aes(
    x = Year,
    y = contribution_primary_through_t,
    colour = continent_final
  )
) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(
    values = continent_colours,
    name = NULL
  ) +
  scale_x_continuous(
    limits = c(emissions_start, emissions_end),
    breaks = c(1850, 1900, 1950, 2000, 2020),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 40),
    breaks = c(0, 10, 20, 30, 40),
    expand = c(0, 0)
  ) +
  labs(
    x = "Year",
    y = "Cumulative contribution through year t (%)",
    tag = "(d)"
  ) +
  theme_classic(base_family = "serif", base_size = 9.5) +
  theme(
    legend.position = c(0.04, 0.97),
    legend.justification = c(0, 1),
    legend.background = element_blank(),
    plot.tag = element_text(face = "bold")
  )

figure_3 = p_3a /
  p_3b /
  (p_3c | p_3d) +
  plot_layout(heights = c(1.05, 0.85, 1.0))

# ==================== 7. Figure 4a ====================
treemap_plot_data = treemap_data %>%
  mutate(
    Emitter = Nation,
    label = ifelse(
      primary_share_percent >= 2,
      paste0(
        Emitter,
        "\n",
        round(primary_share_percent, 1),
        "%"
      ),
      ""
    )
  )

p_4a = ggplot(
  treemap_plot_data,
  aes(
    area = primary_share_percent,
    fill = continent_final,
    label = label
  )
) +
  geom_treemap(colour = "white", linewidth = 0.25) +
  geom_treemap_text(
    colour = "white",
    place = "centre",
    grow = FALSE,
    reflow = TRUE,
    min.size = 7,
    family = "serif"
  ) +
  scale_fill_manual(
    values = continent_colours,
    name = NULL
  ) +
  labs(tag = "(a)") +
  theme_void(base_family = "serif") +
  theme(
    legend.position = "bottom",
    plot.tag = element_text(face = "bold", size = 11)
  )

# ==================== 8. Figure 4b ====================
emitter_colours = c(
  "United States" = "#9E0142",
  "EU27" = "#7B3294",
  "China" = "#08519C",
  "Russia" = "#FDAE91",
  "Brazil" = "#E31A1C",
  "India" = "#008C95",
  "Indonesia" = "#66A61E",
  "United Kingdom" = "#4D4D4D",
  "Canada" = "#969696",
  "Japan" = "#7F8C8D"
)

p_4b = ggplot(
  selected_emitter_trajectory,
  aes(
    x = Year,
    y = contribution_primary_through_t,
    colour = Emitter
  )
) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(
    values = emitter_colours,
    breaks = selected_emitters,
    name = NULL
  ) +
  scale_x_continuous(
    limits = c(emissions_start, emissions_end),
    breaks = c(1850, 1900, 1950, 2000, 2020),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 30),
    breaks = c(0, 10, 20, 30),
    expand = c(0, 0)
  ) +
  labs(
    x = "Year",
    y = "Cumulative contribution (%)",
    tag = "(b)"
  ) +
  theme_classic(base_family = "serif", base_size = 9.5) +
  theme(
    legend.position = "right",
    plot.tag = element_text(face = "bold")
  )

figure_4 = p_4a | p_4b

# ==================== 9. Supplementary emission sensitivity ====================
comparison_long = bind_rows(
  selected_emitter_cumulative %>%
    transmute(
      Emitter,
      accounting = "GCB fossil + cement + LULCC",
      contribution = primary_share_percent
    ),
  selected_emitter_cumulative %>%
    transmute(
      Emitter,
      accounting = "GCB fossil + cement only",
      contribution = fossil_share_percent
    )
) %>%
  mutate(
    Emitter = factor(
      Emitter,
      levels = rev(selected_emitters)
    ),
    accounting = factor(
      accounting,
      levels = c(
        "GCB fossil + cement + LULCC",
        "GCB fossil + cement only"
      )
    )
  )

p_sensitivity = ggplot(
  comparison_long,
  aes(x = contribution, y = Emitter)
) +
  geom_point(
    data = comparison_long %>%
      filter(accounting == "GCB fossil + cement + LULCC"),
    shape = 16,
    size = 3.0,
    colour = "#D2472F"
  ) +
  geom_point(
    data = comparison_long %>%
      filter(accounting == "GCB fossil + cement only"),
    shape = 1,
    size = 3.0,
    stroke = 1.0,
    colour = "#D2472F"
  ) +
  scale_x_continuous(
    limits = c(0, 26),
    breaks = seq(0, 25, 5),
    expand = c(0.01, 0.01)
  ) +
  labs(
    x = "Contribution to heatwave-attributable deaths (%)",
    y = NULL
  ) +
  annotate(
    "point",
    x = 19.0,
    y = 2.2,
    shape = 16,
    size = 3.0,
    colour = "#D2472F"
  ) +
  annotate(
    "text",
    x = 19.7,
    y = 2.2,
    label = "GCB fossil + cement + LULCC",
    hjust = 0,
    family = "serif",
    size = 3.4
  ) +
  annotate(
    "point",
    x = 19.0,
    y = 1.6,
    shape = 1,
    size = 3.0,
    colour = "#D2472F"
  ) +
  annotate(
    "text",
    x = 19.7,
    y = 1.6,
    label = "GCB fossil + cement only",
    hjust = 0,
    family = "serif",
    size = 3.4
  ) +
  coord_cartesian(clip = "off") +
  theme_classic(base_family = "serif", base_size = 10) +
  theme(
    plot.margin = margin(5, 10, 5, 5)
  )
