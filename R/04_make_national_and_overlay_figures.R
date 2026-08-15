############################################################################
# 04. Make national HWD-AD figures
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(ggplot2)
library(patchwork)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. read files ====================
input_file = file.path(source_data_dir, "national_HWD_AD_1981_2020.csv")
check_required_files(input_file, "prepared national HWD-AD data")

data = read.csv(input_file, stringsAsFactors = FALSE)

# ==================== 2. Figure 1a：annual HWD ====================
p_hwd = ggplot(data, aes(x = Year, y = HWD)) +
  geom_line(linewidth = 0.75, colour = "black") +
  scale_x_continuous(
    breaks = c(1981, 1990, 2000, 2010, 2020),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(
    x = "Year",
    y = expression(Annual~HWD~(days~yr^{-1})),
    tag = "(a)"
  ) +
  theme_classic(base_family = "serif", base_size = 11) +
  theme(plot.tag = element_text(face = "bold"))

# ==================== 3. Figure 1c：annual AD ====================
p_ad = ggplot(data, aes(x = Year)) +
  geom_ribbon(
    aes(ymin = AD_low_thousand, ymax = AD_upper_thousand),
    fill = "grey80",
    alpha = 0.85
  ) +
  geom_line(aes(y = AD_thousand), linewidth = 0.75, colour = "black") +
  scale_x_continuous(
    breaks = c(1981, 1990, 2000, 2010, 2020),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.04))
  ) +
  labs(
    x = "Year",
    y = "Heatwave-attributable deaths\n(thousand deaths)",
    tag = "(c)"
  ) +
  theme_classic(base_family = "serif", base_size = 11) +
  theme(plot.tag = element_text(face = "bold"))

# ==================== 4. HWD and AD overlay ====================
hwd_min = floor(min(data$HWD_change_from_1981_1989, na.rm = TRUE))
hwd_max = ceiling(max(data$HWD_change_from_1981_1989, na.rm = TRUE))
ad_min = 0
ad_max = ceiling(max(data$AD_upper_thousand, na.rm = TRUE) / 10) * 10

scale_factor = (hwd_max - hwd_min) / (ad_max - ad_min)

data = data %>%
  mutate(
    AD_scaled = (AD_thousand - ad_min) * scale_factor + hwd_min,
    AD_low_scaled = (AD_low_thousand - ad_min) * scale_factor + hwd_min,
    AD_upper_scaled = (AD_upper_thousand - ad_min) * scale_factor + hwd_min
  )

p_overlay = ggplot(data, aes(x = Year)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey55") +
  geom_ribbon(
    aes(ymin = AD_low_scaled, ymax = AD_upper_scaled),
    fill = "grey80",
    alpha = 0.85
  ) +
  geom_line(
    aes(y = AD_scaled, colour = "Heatwave-attributable deaths"),
    linewidth = 0.8
  ) +
  geom_line(
    aes(y = HWD_change_from_1981_1989, colour = "HWD change relative to 1981-1989"),
    linewidth = 0.8
  ) +
  scale_colour_manual(
    values = c(
      "Heatwave-attributable deaths" = "#D7301F",
      "HWD change relative to 1981-1989" = "black"
    ),
    name = NULL
  ) +
  scale_x_continuous(
    breaks = c(1981, 1990, 2000, 2010, 2020),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(hwd_min, hwd_max),
    breaks = pretty(c(hwd_min, hwd_max), n = 5),
    name = "HWD change relative to 1981-1989 (days)",
    sec.axis = sec_axis(
      ~ (. - hwd_min) / scale_factor + ad_min,
      name = "Annual AD (thousand deaths)"
    )
  ) +
  labs(x = "Year") +
  theme_classic(base_family = "serif", base_size = 11) +
  theme(
    legend.position = c(0.04, 0.96),
    legend.justification = c(0, 1),
    legend.background = element_blank(),
    axis.title.y.right = element_text(colour = "#D7301F"),
    axis.text.y.right = element_text(colour = "#D7301F"),
    axis.ticks.y.right = element_line(colour = "#D7301F")
  )

# ==================== 5. Annual HWD-AD scatter plot ====================
correlation = cor.test(data$HWD, data$AD, method = "pearson")
correlation_label = paste0(
  "Pearson r = ", sprintf("%.3f", unname(correlation$estimate)),
  "\nR² = ", sprintf("%.3f", unname(correlation$estimate)^2),
  "\nP ", ifelse(correlation$p.value < 0.001, "< 0.001", paste0("= ", signif(correlation$p.value, 3)))
)

p_scatter = ggplot(data, aes(x = HWD, y = AD_thousand)) +
  geom_point(size = 2.2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.7) +
  annotate(
    "text",
    x = min(data$HWD),
    y = max(data$AD_thousand),
    hjust = 0,
    vjust = 1,
    label = correlation_label,
    size = 3.6
  ) +
  labs(
    x = expression(Annual~HWD~(days~yr^{-1})),
    y = "Annual AD (thousand deaths)"
  ) +
  theme_classic(base_family = "serif", base_size = 11)

# ==================== 6. 2020 sensitivity due to Covid. ====================
data_2019 = data %>% filter(Year <= 2019)
data_2020 = data %>% filter(Year <= 2020)

fit_2019 = lm(AD_thousand ~ HWD, data = data_2019)
fit_2020 = lm(AD_thousand ~ HWD, data = data_2020)

p_covid = ggplot(data, aes(x = HWD, y = AD_thousand)) +
  geom_point(
    data = data %>% filter(Year < 2020),
    size = 2.0
  ) +
  geom_point(
    data = data %>% filter(Year == 2020),
    shape = 21,
    size = 3.2,
    stroke = 0.9,
    fill = "white"
  ) +
  geom_smooth(
    data = data_2019,
    method = "lm",
    se = FALSE,
    linetype = "dashed",
    linewidth = 0.7,
    aes(colour = "1981-2019")
  ) +
  geom_smooth(
    data = data_2020,
    method = "lm",
    se = FALSE,
    linewidth = 0.7,
    aes(colour = "1981-2020")
  ) +
  scale_colour_manual(
    values = c("1981-2019" = "grey35", "1981-2020" = "#D7301F"),
    name = NULL
  ) +
  labs(
    x = expression(Annual~HWD~(days~yr^{-1})),
    y = "Annual AD (thousand deaths)"
  ) +
  theme_classic(base_family = "serif", base_size = 11) +
  theme(legend.position = "top")


cor_2019 = cor.test(data_2019$HWD, data_2019$AD, method = "pearson")
cor_2020 = cor.test(data_2020$HWD, data_2020$AD, method = "pearson")

covid_table = data.frame(
  period = c("1981-2019", "1981-2020"),
  n_years = c(nrow(data_2019), nrow(data_2020)),
  HWD_mean = c(mean(data_2019$HWD), mean(data_2020$HWD)),
  AD_total = c(sum(data_2019$AD), sum(data_2020$AD)),
  AD_annual_mean = c(mean(data_2019$AD), mean(data_2020$AD)),
  Pearson_r = c(
    unname(cor_2019$estimate),
    unname(cor_2020$estimate)
  ),
  R_squared = c(summary(fit_2019)$r.squared, summary(fit_2020)$r.squared),
  P_value = c(cor_2019$p.value, cor_2020$p.value),
  stringsAsFactors = FALSE
)

covid_table$AD_in_2020 = c(NA, data$AD[data$Year == 2020])
covid_table$Share_of_1981_2020_AD_in_2020_percent = c(
  NA,
  data$AD[data$Year == 2020] / sum(data_2020$AD) * 100
)

write.csv(
  covid_table,
  file.path(table_dir, "Table_COVID_2020_sensitivity.csv"),
  row.names = FALSE
)
