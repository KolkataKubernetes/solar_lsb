library(tidyverse)
library(ggplot2)
library(scales)
library(did)
# ---------------------------
# Load Data, Data Transformations
# ---------------------------

PLSS_solar <- read_csv('/Volumes/aae/users/imajumdar/solar/plss.csv') |>
  select(-c(PERIMETER, DTRS_, DTRS_ID, DTRS, DIR, TWP, RNG, SEC, DIR_ALPHA, SHAPE_Length, SHAPE_Area))

# Load Transaction Data
PLSS_transact <- read_csv('/Volumes/aae/users/imajumdar/farmlandpreservation_data/2_processed_data/2_5_match_outputs/final_output/PLSS_FP_AEA_transact.csv')

PLSS_transact |>
  select(concat, origin_table, mean_ppa, transact_count, county, in_aea, in_fp,AEA_NAME) -> PLSS_transact

# MERGE DATA

PLSS_transact |>
  left_join(PLSS_solar, by = 'concat') -> PLSS_transact_solar


# Solar information

solar_installs <- read_csv('/Volumes/aae/users/imajumdar/solar/solar_installs.csv') |>
  filter(p_state == 'WI')


# Growth by Cumulative # of Installations

solar_installs |>
  group_by(p_year) |>
  summarise(n_sites = n_distinct(case_id), .groups = "drop") |>
  complete(p_year = seq(min(p_year), max(p_year), by = 1),
           fill = list(n_sites = 0)) |>
  arrange(p_year) |> 
  mutate(cum_sites = cumsum(n_sites)) -> installs_year

# Growth by Cumulative Area of Installations (acres)

solar_installs |>
  mutate(p_area_acres = p_area / 4046.8564224) |>
  group_by(p_year) |>
  summarise(acres = sum(p_area_acres, na.rm = TRUE), .groups = "drop") |>
  complete(p_year = seq(min(p_year), max(p_year), by = 1), 
           fill = list(acres = 0)) |>
  arrange(p_year) |>
  mutate(cum_acres = cumsum(acres)) -> acres_year

# ---------------------------
# Shared theme + helpers
# ---------------------------
theme_econ <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      plot.title.position = "plot",
      legend.position = "top",
      legend.title = element_blank()
    )
}

fmt_dollar <- label_dollar(accuracy = 1, big.mark = ",") # USD axis formatter

# ---------------------------
# 1) SOLAR GROWTH (two separate slides)
# ---------------------------

# Cumulative installs
p_installs <- ggplot(installs_year, aes(x = p_year, y = cum_sites)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.03))) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Wisconsin: Cumulative Number of Solar Installations",
    x = "Year",
    y = "Cumulative installs (sites)"
  ) +
  theme_econ()

# Cumulative acres
p_acres <- ggplot(acres_year, aes(x = p_year, y = cum_acres)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.03))) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Wisconsin: Cumulative Solar Footprint",
    x = "Year",
    y = "Cumulative acres"
  ) +
  theme_econ()

# Faceted

cum_long <- installs_year %>%
  select(p_year, cum_sites) %>%
  left_join(acres_year %>% select(p_year, cum_acres), by = "p_year") %>%
  pivot_longer(-p_year, names_to = "series", values_to = "value") %>%
  mutate(series = recode(series,
                         cum_sites = "Cumulative installs",
                         cum_acres = "Cumulative acres"))

p_growth_facet <- ggplot(cum_long, aes(p_year, value)) +
  geom_line(linewidth = 1) +
  facet_wrap(~ series, scales = "free_y", ncol = 1) +
  scale_x_continuous(breaks = pretty_breaks(),
                     expand = expansion(mult = c(0.01, 0.03))) +
  scale_y_continuous(labels = label_comma()) +
  labs(
    title = "Wisconsin Solar Growth",
    x = "Year", y = NULL
  ) +
  theme_econ()

# Print when you knit/run:
# p_installs; p_acres

# ---------------------------
# 2) LAND VALUE TRENDS (two separate slides)
# ---------------------------

# --- Aggregate series for ALL counties (median/mean + IQR band)
ts <- PLSS_transact_solar |>
  transmute(
    year = readr::parse_number(origin_table),
    ppa  = suppressWarnings(as.numeric(mean_ppa))
  ) |>
  group_by(year) |>
  summarise(
    n = n(),
    mean   = mean(ppa, na.rm = TRUE),
    median = median(ppa, na.rm = TRUE),
    p25    = quantile(ppa, 0.25, na.rm = TRUE),
    p75    = quantile(ppa, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(year)

# Plot A: All counties — median/mean with IQR ribbon
p_lv_all <- ggplot(ts, aes(x = year)) +
  geom_ribbon(aes(ymin = p25, ymax = p75), alpha = 0.18, fill = "grey70") +
  geom_line(aes(y = median, linetype = "Median"), linewidth = 1) +
  geom_line(aes(y = mean,   linetype = "Mean"),   linewidth = 1) +
  scale_linetype_manual(values = c("Median" = "longdash", "Mean" = "solid")) +
  scale_x_continuous(breaks = pretty_breaks()) +
  scale_y_continuous(labels = fmt_dollar) +
  labs(
    title = "Wisconsin Land Price per Acre",
    subtitle = "Median and mean; shaded band shows interquartile range",
    x = "Year",
    y = "USD per acre"
  ) +
  theme_econ()

# --- Solar vs Non-solar counties (means)
solar_counties <- unique(solar_installs$p_county)

ts_solar_flag <- PLSS_transact_solar |>
  transmute(
    year   = readr::parse_number(origin_table),
    ppa    = suppressWarnings(as.numeric(mean_ppa)),
    county = county,
    group  = if_else(county %in% solar_counties, "Solar counties", "Non-solar counties")
  ) |>
  filter(!is.na(year)) |>
  group_by(year, group) |>
  summarise(mean_ppa = mean(ppa, na.rm = TRUE), n = n(), .groups = "drop") |>
  complete(year = seq(min(year), max(year), 1), group, fill = list(mean_ppa = NA_real_, n = 0)) |>
  arrange(year, group)

# Compute differences at 2014 and 2024
diffs <- ts_solar_flag %>%
  filter(year %in% c(2014, 2024)) %>%
  select(year, group, mean_ppa) %>%
  pivot_wider(names_from = group, values_from = mean_ppa) %>%
  mutate(diff = `Solar counties` - `Non-solar counties`)

# Plot B: Solar vs Non-solar county means (no facets)
p_lv_groups <- ggplot(ts_solar_flag, aes(x = year, y = mean_ppa, color = group)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Solar counties" = "#1b9e77",
                                "Non-solar counties" = "#7570b3")) +
  scale_x_continuous(breaks = pretty_breaks()) +
  scale_y_continuous(labels = fmt_dollar) +
  labs(
    title = "Average Land Price per Acre: Solar vs Non-solar Counties",
    subtitle = "County classification based on presence of any utility-scale solar site",
    x = "Year", y = "USD per acre"
  ) +
  theme_econ() +
  # dotted line to show the vertical gap at each year
  geom_segment(
    data = diffs,
    aes(x = year, xend = year,
        y = `Non-solar counties`, yend = `Solar counties`),
    inherit.aes = FALSE,
    color = "black", linetype = "dotted"
  ) +
  # label the difference
  geom_text(
    data = diffs,
    aes(x = year,
        y = (`Solar counties` + `Non-solar counties`) / 2,
        label = paste0("Δ = ", scales::dollar(diff, accuracy = 1))),
    inherit.aes = FALSE,
    vjust = -1.4, size = 4.2, color = "black"
  )

# Print when you knit/run:
# p_lv_all; p_lv_groups

# ---------------------------
# 3) SOLAR VERSUS NONSOLAR DIST
# ---------------------------

# Flag solar vs non-solar counties
solar_counties <- unique(solar_installs$p_county)

dist_base <- PLSS_transact_solar %>%
  transmute(
    year   = readr::parse_number(origin_table),
    ppa    = suppressWarnings(as.numeric(mean_ppa)),
    group  = if_else(county %in% solar_counties, "Solar counties", "Non-solar counties")
  ) %>%
  filter(!is.na(ppa), ppa > 0)

# Light trimming to avoid crazy tails (adjust if you want)
q <- quantile(dist_base$ppa, probs = c(0.01, 0.99), na.rm = TRUE)
dist_trim <- dist_base %>% filter(ppa >= q[1], ppa <= q[2])



## (B) Density overlay (optional)
p_dens_solar_vs_non <- ggplot(dist_trim, aes(ppa, fill = group, color = group)) +
  geom_density(alpha = 0.25, linewidth = 1) +
  scale_x_continuous(labels = fmt_dollar) +
  labs(
    title = "Distribution of Land Prices",
    subtitle = "Solar vs Non-solar counties, Price per Acre (trimmed 1–99%)",
    x = "USD per acre", y = "Density", fill = NULL, color = NULL
  ) +
  theme_econ()

## (A) ECDF overlay (recommended)
p_ecdf_solar_vs_non <- ggplot(dist_trim, aes(ppa, color = group)) +
  stat_ecdf(geom = "step", linewidth = 1) +
  scale_x_continuous(labels = fmt_dollar) +
  labs(
    title = "Distribution of Farmland Prices per Acre",
    subtitle = "Solar vs Non-solar counties (ECDF; trimmed 1–99%)",
    x = "USD per acre", y = "Cumulative share of transactions", color = NULL
  ) +
  theme_econ()

# ---------------------------
# 4) SOLAR Effect - Pre versus Post
# ---------------------------

# First install year by county (WI)
first_install <- solar_installs %>%
  filter(p_state == "WI", !is.na(p_year)) %>%
  group_by(p_county) %>%
  summarise(first_year = min(as.integer(p_year)), .groups = "drop")

solar_before_after <- PLSS_transact_solar %>%
  transmute(
    county,
    year = readr::parse_number(origin_table),
    ppa  = suppressWarnings(as.numeric(mean_ppa))
  ) %>%
  inner_join(first_install, by = c("county" = "p_county")) %>%  # keep only solar counties
  mutate(period = case_when(
    !is.na(year) & year <  first_year ~ "Before first local install",
    !is.na(year) & year >= first_year ~ "After first local install",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(ppa), ppa > 0, !is.na(period))

# Trim within solar counties
q2 <- quantile(solar_before_after$ppa, probs = c(0.01, 0.99), na.rm = TRUE)
solar_ba_trim <- solar_before_after %>% filter(ppa >= q2[1], ppa <= q2[2])

## (B) Density overlay (optional)
p_dens_before_after <- ggplot(solar_ba_trim, aes(ppa, fill = period, color = period)) +
  geom_density(alpha = 0.25, linewidth = 1) +
  scale_x_continuous(labels = fmt_dollar) +
  labs(
    title = "Distribution of Land Prices",
    subtitle = "Before vs After first local installation, Price Per Acre (trimmed 1–99%)",
    x = "USD per acre", y = "Density", fill = NULL, color = NULL
  ) +
  theme_econ()














# ---------------------------
# 3) GRAVEYARD
# ---------------------------

# Define treatment
treatment_distance = 5000

PLSS_solar <- PLSS_solar |>
  transmute(concat,
    across(starts_with("solar_"),
           ~ if_else(.x < treatment_distance, 1L, 0L),
           .names = "treat_{.col}")
  )

#Merge with land values

left_join(PLSS_transact, PLSS_solar, by = 'concat') -> PLSS_intensive

# Assign treatment


treatment_distance <- 2000

treatyear <- PLSS_transact_solar %>%
  pivot_longer(
    starts_with("solar_"),
    names_to = "year",
    names_pattern = "solar_(\\d{4})",
    values_to = "solar"
  ) %>%
  mutate(year = as.integer(year),
         treat = if_else(solar < treatment_distance, 1L, 0L)) %>%
  group_by(concat) %>%
  summarise(
    treatyear = if (any(treat == 1L)) min(year[treat == 1L]) else 0L,
    .groups = "drop"
  )

PLSS_transact_solar |> 
  left_join(treatyear, by = 'concat') |>
  select(concat,origin_table, mean_ppa, transact_count, county, treatyear) |>
  mutate(year = readr::parse_number(origin_table),
  ) |>
  mutate(year_c = year - median(year, na.rm = TRUE)) |>
  mutate(mean_ppa_detrend = resid(lm(mean_ppa ~ county*year_c, data = PLSS_transact_solar))) |>
  mutate(id_num = as.integer(factor(concat, levels = unique(concat))))-> intensive

att_gt(
  yname   = "mean_ppa",        # your outcome
  tname   = "year",            # time variable (numeric)
  idname  = "id_num",          # unit id
  gname   = "treatyear",       # first year treated (0 if never treated)
  data    = intensive,   # your long panel with treatyear attached
  xformla = ~1,                # covariates (can change later)
  est_method = "dr", # efficient doubly-robust estimator
  panel = FALSE
) -> att



es <- aggte(att, type = "dynamic", na.rm = TRUE, min_e = -5, max_e = 5)  # window optional  

ggdid(es)  




