############################################################################
# 10. Reproduce the grouped-contribution Supplementary Figures
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. read in data ====================
input_file = file.path(intermediate_dir, "emissions_objects.rds")
check_required_files(input_file, "calculated emissions objects")

objects = readRDS(input_file)

income_cumulative = objects$income_cumulative
income_trajectory = objects$income_trajectory
political_group_cumulative = objects$political_group_cumulative
oecd_trajectory = objects$oecd_trajectory
g7_trajectory = objects$g7_trajectory
brics5_trajectory = objects$brics5_trajectory

# ==================== 2. Panel a data ====================
income_bar = income_cumulative %>%
  mutate(
    label = case_when(
      income_group == "High-income countries" ~ "H-Income",
      income_group == "Upper-middle-income countries" ~ "U-M-Income",
      income_group == "Lower-middle-income countries" ~ "L-M-Income",
      income_group == "Low-income countries" ~ "L-Income"
    ),
    x = case_when(
      label == "H-Income" ~ 1,
      label == "U-M-Income" ~ 2,
      label == "L-M-Income" ~ 3,
      label == "L-Income" ~ 4
    ),
    block = "Income",
    contribution = primary_share_percent,
    lower = accounting_range_low,
    upper = accounting_range_high
  ) %>%
  select(label, x, block, contribution, lower, upper)

oecd_rows = political_group_cumulative %>%
  filter(group %in% c("OECD", "Non-OECD")) %>%
  mutate(
    x = ifelse(group == "OECD", 6, 7),
    block = "OECD"
  )

g7_rows = political_group_cumulative %>%
  filter(group %in% c("G7", "Non-G7")) %>%
  mutate(
    x = ifelse(group == "G7", 9, 10),
    block = "G7"
  )

brics_rows = political_group_cumulative %>%
  filter(group %in% c("BRICS-5", "Non-BRICS-5")) %>%
  mutate(
    x = ifelse(group == "BRICS-5", 12, 13),
    block = "BRICS-5"
  )

group_bar = bind_rows(oecd_rows, g7_rows, brics_rows) %>%
  transmute(
    label = group,
    x,
    block,
    contribution = primary_share_percent,
    lower = accounting_range_low,
    upper = accounting_range_high
  )

panel_a_data = bind_rows(income_bar, group_bar) %>%
  arrange(x)


p_a = ggplot(
  panel_a_data,
  aes(x = x, y = contribution, fill = block)
) +
  geom_col(width = 0.76) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.28,
    linewidth = 0.65,
    colour = "#333333"
  ) +
  scale_fill_manual(
    values = c(
      "Income" = "#D9A08A",
      "OECD" = "#4F8F99",
      "G7" = "#C75A56",
      "BRICS-5" = "#4F6D9A"
    ),
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = panel_a_data$x,
    labels = panel_a_data$label,
    expand = expansion(mult = c(0.03, 0.03))
  ) +
  scale_y_continuous(
    limits = c(0, 80),
    breaks = c(0, 25, 50, 75),
    expand = c(0, 0)
  ) +
  labs(
    x = NULL,
    y = "Contribution (%)",
    tag = "(a)"
  ) +
  theme_classic(base_family = "serif", base_size = 10) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.tag = element_text(face = "bold")
  )

# ==================== 3. Panel b-e ====================
income_line = income_trajectory %>%
  transmute(
    Year,
    group = case_when(
      income_group == "High-income countries" ~ "H-Income",
      income_group == "Upper-middle-income countries" ~ "U-M Income",
      income_group == "Lower-middle-income countries" ~ "L-M Income",
      income_group == "Low-income countries" ~ "L-Income"
    ),
    contribution = contribution_primary_through_t
  )

line_theme = theme_classic(base_family = "serif", base_size = 9.5) +
  theme(
    legend.position = c(0.03, 0.97),
    legend.justification = c(0, 1),
    legend.title = element_blank(),
    legend.background = element_blank(),
    legend.key = element_blank(),
    plot.tag = element_text(face = "bold"),
    plot.margin = margin(4, 5, 4, 4)
  )

common_x = scale_x_continuous(
  limits = c(emissions_start, emissions_end),
  breaks = c(1850, 1900, 1950, 2000, 2020),
  expand = c(0, 0)
)

common_y = scale_y_continuous(
  limits = c(0, 80),
  breaks = c(0, 20, 40, 60, 80),
  expand = c(0, 0)
)

p_b = ggplot(
  income_line,
  aes(x = Year, y = contribution, colour = group)
) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(
    values = c(
      "H-Income" = "red",
      "L-Income" = "#34A853",
      "L-M Income" = "#08519C",
      "U-M Income" = "#FDAE91"
    ),
    breaks = c("H-Income", "L-Income", "L-M Income", "U-M Income")
  ) +
  common_x +
  common_y +
  labs(x = NULL, y = "Cumulative contribution (%)", tag = "(b)") +
  line_theme

p_c = ggplot(
  oecd_trajectory,
  aes(x = Year, y = contribution, colour = group)
) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(
    values = c("OECD" = "red", "Non-OECD" = "#08519C")
  ) +
  common_x +
  common_y +
  labs(x = NULL, y = "Cumulative contribution (%)", tag = "(c)") +
  line_theme

p_d = ggplot(
  g7_trajectory,
  aes(x = Year, y = contribution, colour = group)
) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(
    values = c("G7" = "red", "Non-G7" = "#08519C")
  ) +
  common_x +
  common_y +
  labs(x = "Year", y = "Cumulative contribution (%)", tag = "(d)") +
  line_theme

p_e = ggplot(
  brics5_trajectory,
  aes(x = Year, y = contribution, colour = group)
) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(
    values = c("BRICS-5" = "red", "Non-BRICS-5" = "#08519C")
  ) +
  common_x +
  common_y +
  labs(x = "Year", y = "Cumulative contribution (%)", tag = "(e)") +
  line_theme

figure = p_a /
  ((p_b | p_c) / (p_d | p_e)) +
  plot_layout(heights = c(1.0, 1.35))
