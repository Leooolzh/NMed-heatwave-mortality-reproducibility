############################################################################
# 08. Calculate GCB emissions and emitter contribution shares

# Primary accounting:
# the GCB column "Annual CO₂ emissions including land-use change".
# Missing values in this pre-computed combined column are replaced by zero.
#
# Sensitivity accounting:
# the GCB column "Annual CO₂ emissions" (fossil fuel + cement only).
############################################################################

rm(list = ls())
gc()

library(dplyr)
library(tidyr)
library(readxl)
library(stringr)
library(countrycode)

source("config/config.R")
source("R/_functions.R")

options(scipen = 999)

# ==================== 1. Files ====================
gcb_file = file.path(
  included_dir,
  "emissions",
  "co2-fossil-plus-land-useGCB.xlsx"
)

check_required_files(gcb_file, "Global Carbon Budget workbook")

gcb_raw = read_excel(gcb_file, skip = 1)

required_columns = c(
  "Entity",
  "Code",
  "Year",
  "Annual CO₂ emissions",
  "Annual CO₂ emissions from land-use change",
  "Annual CO₂ emissions including land-use change"
)

check_required_columns(gcb_raw, required_columns, "GCB workbook")

# ==================== 2. Remove non-country entities ====================
exclude_entities = c(
  "Africa", "Africa (GCP)", "Asia", "Asia (GCP)",
  "Asia (excl. China and India)", "Central America (GCP)",
  "Europe", "Europe (GCP)", "Europe (excl. EU-27)",
  "Europe (excl. EU-28)", "Middle East (GCP)",
  "North America", "North America (GCP)",
  "North America (excl. USA)", "Oceania", "Oceania (GCP)",
  "South America", "South America (GCP)",
  "European Union (27)", "European Union (28)",
  "OECD (GCP)", "Non-OECD (GCP)",
  "High-income countries", "Upper-middle-income countries",
  "Lower-middle-income countries", "Low-income countries",
  "World", "International aviation", "International shipping",
  "Kuwaiti Oil Fires (GCP)", "Ryukyu Islands (GCP)", "Antarctica"
)

# ==================== 3. National annual emissions ====================
country_raw = gcb_raw %>%
  filter(Year >= emissions_start, Year <= emissions_end) %>%
  filter(!(Entity %in% exclude_entities)) %>%
  filter(
    !is.na(Code),
    Code != "",
    Code != "OWID_WRL",
    Code != "ATA"
  ) %>%
  transmute(
    Nation_raw = str_trim(Entity),
    iso3c_raw = Code,
    Year = as.numeric(Year),

    # Merge Hongkong, Macao and Taiwan into China.
    iso3c = case_when(
      Code %in% c("HKG", "MAC", "TWN") ~ "CHN",
      Code == "OWID_KOS" ~ "XKX",
      TRUE ~ Code
    ),

    emissions_primary_raw = as.numeric(
      `Annual CO₂ emissions including land-use change`
    ),
    emissions_fossil_raw = as.numeric(`Annual CO₂ emissions`),
    emissions_lulcc_raw = as.numeric(
      `Annual CO₂ emissions from land-use change`
    )
  ) %>%
  mutate(
    primary_missing = is.na(emissions_primary_raw),
    fossil_missing = is.na(emissions_fossil_raw),
    lulcc_missing = is.na(emissions_lulcc_raw),

    # primary: fossil, cement and land-use changes
    emissions_primary = replace_na(emissions_primary_raw, 0),

    # sensitivity：fossil + cement
    emissions_fossil = replace_na(emissions_fossil_raw, 0),
    emissions_lulcc = replace_na(emissions_lulcc_raw, 0),
    emissions_component_sum_audit =
      emissions_fossil + emissions_lulcc,
    emissions_fossil_fallback_audit = case_when(
      !is.na(emissions_primary_raw) ~ emissions_primary_raw,
      TRUE ~ emissions_fossil
    )
  )

country_annual = country_raw %>%
  group_by(iso3c, Year) %>%
  summarise(
    emissions_primary = sum(emissions_primary, na.rm = TRUE),
    emissions_fossil = sum(emissions_fossil, na.rm = TRUE),
    emissions_lulcc = sum(emissions_lulcc, na.rm = TRUE),
    emissions_component_sum_audit =
      sum(emissions_component_sum_audit, na.rm = TRUE),
    emissions_fossil_fallback_audit =
      sum(emissions_fossil_fallback_audit, na.rm = TRUE),
    n_source_rows = n(),
    .groups = "drop"
  )

# ==================== 4. Naming countreis and continents ====================
country_lookup = data.frame(
  iso3c = sort(unique(country_annual$iso3c)),
  stringsAsFactors = FALSE
) %>%
  mutate(
    Nation = countrycode(
      iso3c,
      origin = "iso3c",
      destination = "country.name",
      custom_match = c("XKX" = "Kosovo")
    ),
    continent = countrycode(
      iso3c,
      origin = "iso3c",
      destination = "continent",
      custom_match = c("XKX" = "Europe")
    )
  ) %>%
  mutate(
    continent_final = case_when(
      iso3c %in% north_america_iso ~ "North America",
      iso3c %in% south_america_iso ~ "South America",
      iso3c %in% c("FRO", "GRL", "XKX") ~ "Europe",
      iso3c %in% c("PYF", "NCL", "WLF", "COK", "NIU") ~ "Oceania",
      iso3c == "SHN" ~ "Africa",
      iso3c == "CXR" ~ "Asia",
      continent %in% c("Asia", "Europe", "Africa", "Oceania") ~
        continent,
      TRUE ~ NA_character_
    ),
    is_eu27 = iso3c %in% eu27_iso,
    is_oecd = iso3c %in% oecd_iso,
    is_g7 = iso3c %in% g7_iso,
    is_brics5 = iso3c %in% brics5_iso
  )

# ==================== 5. Cumulative emissions ====================
country_year = expand_grid(
  iso3c = country_lookup$iso3c,
  Year = emissions_start:emissions_end
) %>%
  left_join(country_annual, by = c("iso3c", "Year")) %>%
  mutate(
    emissions_primary = replace_na(emissions_primary, 0),
    emissions_fossil = replace_na(emissions_fossil, 0),
    emissions_lulcc = replace_na(emissions_lulcc, 0),
    emissions_component_sum_audit =
      replace_na(emissions_component_sum_audit, 0),
    emissions_fossil_fallback_audit =
      replace_na(emissions_fossil_fallback_audit, 0),
    n_source_rows = replace_na(n_source_rows, 0)
  ) %>%
  left_join(country_lookup, by = "iso3c") %>%
  arrange(iso3c, Year) %>%
  group_by(
    iso3c,
    Nation,
    continent_final,
    is_eu27,
    is_oecd,
    is_g7,
    is_brics5
  ) %>%
  mutate(
    cumulative_primary = cumsum(emissions_primary),
    cumulative_fossil = cumsum(emissions_fossil),
    cumulative_lulcc = cumsum(emissions_lulcc),
    cumulative_component_sum_audit =
      cumsum(emissions_component_sum_audit),
    cumulative_fallback_audit =
      cumsum(emissions_fossil_fallback_audit)
  ) %>%
  ungroup()

world_year = country_year %>%
  group_by(Year) %>%
  summarise(
    global_cumulative_primary = sum(cumulative_primary),
    global_cumulative_fossil = sum(cumulative_fossil),
    global_cumulative_lulcc = sum(cumulative_lulcc),
    global_cumulative_component_sum_audit =
      sum(cumulative_component_sum_audit),
    global_cumulative_fallback_audit =
      sum(cumulative_fallback_audit),
    .groups = "drop"
  )

global_primary = world_year %>%
  filter(Year == emissions_end) %>%
  pull(global_cumulative_primary)

global_fossil = world_year %>%
  filter(Year == emissions_end) %>%
  pull(global_cumulative_fossil)

global_lulcc = world_year %>%
  filter(Year == emissions_end) %>%
  pull(global_cumulative_lulcc)

global_component_sum_audit = world_year %>%
  filter(Year == emissions_end) %>%
  pull(global_cumulative_component_sum_audit)

global_fallback = world_year %>%
  filter(Year == emissions_end) %>%
  pull(global_cumulative_fallback_audit)

# Kept as a compatibility alias for downstream code from the earlier package.
global_legacy = global_primary

country_year = country_year %>%
  left_join(world_year, by = "Year") %>%
  mutate(
    contribution_primary_through_t =
      cumulative_primary / global_primary * 100,
    contribution_fossil_through_t =
      cumulative_fossil / global_fossil * 100,
    contribution_primary_same_year =
      cumulative_primary / global_cumulative_primary * 100,
    contribution_fossil_same_year =
      cumulative_fossil / global_cumulative_fossil * 100
  )

country_cumulative = country_year %>%
  filter(Year == emissions_end) %>%
  transmute(
    iso3c,
    Nation,
    continent_final,
    is_eu27,
    is_oecd,
    is_g7,
    is_brics5,
    cumulative_primary_GtCO2 = cumulative_primary / 1000000000,
    cumulative_fossil_GtCO2 = cumulative_fossil / 1000000000,
    cumulative_lulcc_GtCO2 = cumulative_lulcc / 1000000000,
    primary_share_percent = contribution_primary_through_t,
    fossil_share_percent = contribution_fossil_through_t,
    accounting_range_low = pmin(
      contribution_primary_through_t,
      contribution_fossil_through_t
    ),
    accounting_range_high = pmax(
      contribution_primary_through_t,
      contribution_fossil_through_t
    )
  ) %>%
  arrange(desc(primary_share_percent))

# ==================== 6. Allocate ADs ====================
national_ad_file = file.path(
  source_data_dir,
  "national_HWD_AD_1981_2020.csv"
)

if (file.exists(national_ad_file)) {
  national_ad = read.csv(
    national_ad_file,
    stringsAsFactors = FALSE
  )

  AD_point_total = sum(national_ad$AD, na.rm = TRUE)
  AD_low_total = sum(national_ad$AD_low, na.rm = TRUE)
  AD_upper_total = sum(national_ad$AD_upper, na.rm = TRUE)
} else {
  AD_point_data = read_csv_flexible(
    file.path(included_dir, "national", "AN_all_nation.csv")
  ) %>%
    transmute(
      Year = extract_year(Year),
      Value = as.numeric(Value)
    ) %>%
    filter(Year >= study_start, Year <= study_end)

  AD_low_data = read_csv_flexible(
    file.path(included_dir, "national", "AN_all_nation_low.csv")
  ) %>%
    transmute(
      Year = extract_year(Year),
      Value = as.numeric(Value)
    ) %>%
    filter(Year >= study_start, Year <= study_end)

  AD_upper_data = read_csv_flexible(
    file.path(included_dir, "national", "AN_all_nation_upper.csv")
  ) %>%
    transmute(
      Year = extract_year(Year),
      Value = as.numeric(Value)
    ) %>%
    filter(Year >= study_start, Year <= study_end)

  AD_point_total = sum(AD_point_data$Value, na.rm = TRUE)
  AD_low_total = sum(AD_low_data$Value, na.rm = TRUE)
  AD_upper_total = sum(AD_upper_data$Value, na.rm = TRUE)
}

country_cumulative = country_cumulative %>%
  mutate(
    allocated_AD_point =
      primary_share_percent / 100 * AD_point_total,
    allocated_AD_RR_low =
      primary_share_percent / 100 * AD_low_total,
    allocated_AD_RR_upper =
      primary_share_percent / 100 * AD_upper_total
  )

# ==================== 7. EU27 ====================
missing_eu27 = setdiff(eu27_iso, country_cumulative$iso3c)

eu27_member_detail = country_cumulative %>%
  filter(iso3c %in% eu27_iso) %>%
  arrange(desc(primary_share_percent))

eu27_row = eu27_member_detail %>%
  summarise(
    cumulative_primary_GtCO2 = sum(cumulative_primary_GtCO2),
    cumulative_fossil_GtCO2 = sum(cumulative_fossil_GtCO2),
    cumulative_lulcc_GtCO2 = sum(cumulative_lulcc_GtCO2),
    primary_share_percent = sum(primary_share_percent),
    fossil_share_percent = sum(fossil_share_percent),
    allocated_AD_point = sum(allocated_AD_point),
    allocated_AD_RR_low = sum(allocated_AD_RR_low),
    allocated_AD_RR_upper = sum(allocated_AD_RR_upper),
    .groups = "drop"
  ) %>%
  mutate(
    iso3c = "EU27",
    Nation = "EU27",
    continent_final = "Europe",
    is_eu27 = TRUE,
    is_oecd = NA,
    is_g7 = NA,
    is_brics5 = FALSE,
    accounting_range_low = pmin(
      primary_share_percent,
      fossil_share_percent
    ),
    accounting_range_high = pmax(
      primary_share_percent,
      fossil_share_percent
    )
  ) %>%
  select(
    iso3c,
    Nation,
    continent_final,
    is_eu27,
    is_oecd,
    is_g7,
    is_brics5,
    cumulative_primary_GtCO2,
    cumulative_fossil_GtCO2,
    cumulative_lulcc_GtCO2,
    primary_share_percent,
    fossil_share_percent,
    accounting_range_low,
    accounting_range_high,
    allocated_AD_point,
    allocated_AD_RR_low,
    allocated_AD_RR_upper
  )

# Aggregate EU27 once and remove its individual member tiles.
treemap_all = bind_rows(
  country_cumulative %>%
    filter(!(iso3c %in% eu27_iso)),
  eu27_row
) %>%
  arrange(desc(primary_share_percent))

treemap_omitted = treemap_all %>%
  filter(primary_share_percent <= 0)

treemap_data = treemap_all %>%
  filter(primary_share_percent > 0)

# ==================== 8. Emission trajectories for Eu27 and other countries ====================
eu27_year = country_year %>%
  filter(iso3c %in% eu27_iso) %>%
  group_by(Year) %>%
  summarise(
    Emitter = "EU27",
    contribution_primary_through_t =
      sum(contribution_primary_through_t),
    contribution_fossil_through_t =
      sum(contribution_fossil_through_t),
    .groups = "drop"
  )

country_trajectory = country_year %>%
  filter(!(iso3c %in% eu27_iso)) %>%
  transmute(
    Year,
    Emitter = Nation,
    contribution_primary_through_t,
    contribution_fossil_through_t
  )

emitter_trajectory = bind_rows(
  country_trajectory,
  eu27_year
)

selected_emitter_trajectory = emitter_trajectory %>%
  filter(Emitter %in% selected_emitters) %>%
  mutate(
    Emitter = factor(Emitter, levels = selected_emitters)
  )

selected_emitter_cumulative = bind_rows(
  country_cumulative %>%
    filter(!(iso3c %in% eu27_iso)) %>%
    transmute(
      Emitter = Nation,
      cumulative_primary_GtCO2,
      cumulative_fossil_GtCO2,
      primary_share_percent,
      fossil_share_percent,
      accounting_range_low,
      accounting_range_high,
      allocated_AD_point,
      allocated_AD_RR_low,
      allocated_AD_RR_upper
    ),
  eu27_row %>%
    transmute(
      Emitter = Nation,
      cumulative_primary_GtCO2,
      cumulative_fossil_GtCO2,
      primary_share_percent,
      fossil_share_percent,
      accounting_range_low,
      accounting_range_high,
      allocated_AD_point,
      allocated_AD_RR_low,
      allocated_AD_RR_upper
    )
) %>%
  filter(Emitter %in% selected_emitters) %>%
  mutate(
    Emitter = factor(Emitter, levels = selected_emitters)
  ) %>%
  arrange(Emitter)

# ==================== 9. continents ====================
continent_cumulative = country_cumulative %>%
  group_by(continent_final) %>%
  summarise(
    cumulative_primary_GtCO2 = sum(cumulative_primary_GtCO2),
    cumulative_fossil_GtCO2 = sum(cumulative_fossil_GtCO2),
    primary_share_percent = sum(primary_share_percent),
    fossil_share_percent = sum(fossil_share_percent),
    .groups = "drop"
  ) %>%
  mutate(
    continent_final = factor(
      continent_final,
      levels = continent_order
    ),
    accounting_range_low = pmin(
      primary_share_percent,
      fossil_share_percent
    ),
    accounting_range_high = pmax(
      primary_share_percent,
      fossil_share_percent
    )
  ) %>%
  arrange(continent_final)

continent_trajectory = country_year %>%
  group_by(Year, continent_final) %>%
  summarise(
    contribution_primary_through_t =
      sum(contribution_primary_through_t),
    contribution_fossil_through_t =
      sum(contribution_fossil_through_t),
    .groups = "drop"
  ) %>%
  mutate(
    continent_final = factor(
      continent_final,
      levels = continent_order
    )
  )

# ==================== 10. OECD G7 and BRICS-5 ====================
oecd_primary = sum(
  country_cumulative$primary_share_percent[country_cumulative$is_oecd],
  na.rm = TRUE
)
oecd_fossil = sum(
  country_cumulative$fossil_share_percent[country_cumulative$is_oecd],
  na.rm = TRUE
)

g7_primary = sum(
  country_cumulative$primary_share_percent[country_cumulative$is_g7],
  na.rm = TRUE
)
g7_fossil = sum(
  country_cumulative$fossil_share_percent[country_cumulative$is_g7],
  na.rm = TRUE
)

brics5_primary = sum(
  country_cumulative$primary_share_percent[country_cumulative$is_brics5],
  na.rm = TRUE
)
brics5_fossil = sum(
  country_cumulative$fossil_share_percent[country_cumulative$is_brics5],
  na.rm = TRUE
)

political_group_cumulative = data.frame(
  group = c(
    "OECD", "Non-OECD",
    "G7", "Non-G7",
    "BRICS-5", "Non-BRICS-5"
  ),
  primary_share_percent = c(
    oecd_primary, 100 - oecd_primary,
    g7_primary, 100 - g7_primary,
    brics5_primary, 100 - brics5_primary
  ),
  fossil_share_percent = c(
    oecd_fossil, 100 - oecd_fossil,
    g7_fossil, 100 - g7_fossil,
    brics5_fossil, 100 - brics5_fossil
  ),
  stringsAsFactors = FALSE
) %>%
  mutate(
    accounting_range_low = pmin(
      primary_share_percent,
      fossil_share_percent
    ),
    accounting_range_high = pmax(
      primary_share_percent,
      fossil_share_percent
    )
  )

oecd_trajectory = country_year %>%
  mutate(group = ifelse(is_oecd, "OECD", "Non-OECD")) %>%
  group_by(Year, group) %>%
  summarise(
    contribution = sum(contribution_primary_through_t, na.rm = TRUE),
    .groups = "drop"
  )

g7_trajectory = country_year %>%
  mutate(group = ifelse(is_g7, "G7", "Non-G7")) %>%
  group_by(Year, group) %>%
  summarise(
    contribution = sum(contribution_primary_through_t, na.rm = TRUE),
    .groups = "drop"
  )

brics5_trajectory = country_year %>%
  mutate(
    group = ifelse(is_brics5, "BRICS-5", "Non-BRICS-5")
  ) %>%
  group_by(Year, group) %>%
  summarise(
    contribution = sum(contribution_primary_through_t, na.rm = TRUE),
    .groups = "drop"
  )

# ==================== 11. By income groups ====================

income_entities = c(
  "High-income countries",
  "Upper-middle-income countries",
  "Lower-middle-income countries",
  "Low-income countries"
)

income_raw = gcb_raw %>%
  filter(
    Entity %in% income_entities,
    Year >= emissions_start,
    Year <= emissions_end
  ) %>%
  transmute(
    income_group = Entity,
    Year = as.numeric(Year),
    emissions_primary = replace_na(
      as.numeric(`Annual CO₂ emissions including land-use change`),
      0
    ),
    emissions_fossil = replace_na(
      as.numeric(`Annual CO₂ emissions`),
      0
    )
  ) %>%
  arrange(income_group, Year) %>%
  group_by(income_group) %>%
  mutate(
    cumulative_primary = cumsum(emissions_primary),
    cumulative_fossil = cumsum(emissions_fossil)
  ) %>%
  ungroup() %>%
  mutate(
    contribution_primary_through_t =
      cumulative_primary / global_primary * 100,
    contribution_fossil_through_t =
      cumulative_fossil / global_fossil * 100
  )

income_order = c(
  "High-income countries",
  "Upper-middle-income countries",
  "Lower-middle-income countries",
  "Low-income countries"
)

income_cumulative = income_raw %>%
  filter(Year == emissions_end) %>%
  transmute(
    income_group,
    cumulative_primary_GtCO2 =
      cumulative_primary / 1000000000,
    cumulative_fossil_GtCO2 =
      cumulative_fossil / 1000000000,
    primary_share_percent =
      contribution_primary_through_t,
    fossil_share_percent =
      contribution_fossil_through_t,
    accounting_range_low = pmin(
      contribution_primary_through_t,
      contribution_fossil_through_t
    ),
    accounting_range_high = pmax(
      contribution_primary_through_t,
      contribution_fossil_through_t
    )
  ) %>%
  mutate(
    income_group = factor(income_group, levels = income_order)
  ) %>%
  arrange(income_group)

income_trajectory = income_raw %>%
  select(
    Year,
    income_group,
    contribution_primary_through_t,
    contribution_fossil_through_t
  ) %>%
  mutate(
    income_group = factor(income_group, levels = income_order)
  )

# ==================== 12. Output ====================
write_csv_utf8(
  country_annual,
  file.path(source_data_dir, "country_annual_emissions_1850_2020.csv")
)

write_csv_utf8(
  country_cumulative,
  file.path(table_dir, "Table_country_cumulative_emissions_and_contributions.csv")
)

write_csv_utf8(
  eu27_member_detail,
  file.path(table_dir, "Table_EU27_member_emissions_and_contributions.csv")
)

write_csv_utf8(
  selected_emitter_cumulative,
  file.path(table_dir, "Table_selected_emitter_contributions.csv")
)

write_csv_utf8(
  selected_emitter_trajectory,
  file.path(source_data_dir, "selected_emitter_contribution_trajectories.csv")
)

write_csv_utf8(
  treemap_data,
  file.path(source_data_dir, "treemap_input_EU27_aggregated.csv")
)

write_csv_utf8(
  treemap_omitted,
  file.path(check_dir, "treemap_omitted_non_positive_emitters.csv")
)

write_csv_utf8(
  continent_cumulative,
  file.path(table_dir, "Table_continent_contributions.csv")
)

write_csv_utf8(
  continent_trajectory,
  file.path(source_data_dir, "continent_contribution_trajectories.csv")
)

write_csv_utf8(
  political_group_cumulative,
  file.path(table_dir, "Table_political_group_contributions.csv")
)

write_csv_utf8(
  oecd_trajectory,
  file.path(source_data_dir, "OECD_contribution_trajectories.csv")
)

write_csv_utf8(
  g7_trajectory,
  file.path(source_data_dir, "G7_contribution_trajectories.csv")
)

write_csv_utf8(
  brics5_trajectory,
  file.path(source_data_dir, "BRICS5_contribution_trajectories.csv")
)

write_csv_utf8(
  income_cumulative,
  file.path(table_dir, "Table_income_group_contributions.csv")
)

write_csv_utf8(
  income_trajectory,
  file.path(source_data_dir, "income_group_contribution_trajectories.csv")
)

income_definition_note = c(
  "Income-group trajectories and final shares use the four aggregate income-group entities supplied in the GCB/OWID workbook.",
  "With the active combined-column accounting, these values match the income-group shares produced by the supplied reference script.",
  "The sensitivity values use fossil-fuel and cement emissions only."
)

writeLines(
  income_definition_note,
  file.path(check_dir, "income_group_definition_note.txt")
)

saveRDS(
  list(
    country_year = country_year,
    country_cumulative = country_cumulative,
    eu27_row = eu27_row,
    eu27_member_detail = eu27_member_detail,
    treemap_data = treemap_data,
    selected_emitter_cumulative = selected_emitter_cumulative,
    selected_emitter_trajectory = selected_emitter_trajectory,
    continent_cumulative = continent_cumulative,
    continent_trajectory = continent_trajectory,
    political_group_cumulative = political_group_cumulative,
    oecd_trajectory = oecd_trajectory,
    g7_trajectory = g7_trajectory,
    brics5_trajectory = brics5_trajectory,
    income_cumulative = income_cumulative,
    income_trajectory = income_trajectory,
    global_primary = global_primary,
    global_fossil = global_fossil,
    global_lulcc = global_lulcc,
    global_legacy = global_legacy,
    global_component_sum_audit = global_component_sum_audit,
    global_fallback = global_fallback,
    AD_point_total = AD_point_total,
    AD_low_total = AD_low_total,
    AD_upper_total = AD_upper_total
  ),
  file.path(intermediate_dir, "emissions_objects.rds")
)
