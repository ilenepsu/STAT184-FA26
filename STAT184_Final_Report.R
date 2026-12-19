
# Final Report - Stat 184

library(tidyverse)
library(knitr)
library(gridExtra)

# -------
# Scientific question: Which wintering region has the highest survivl rate for monarh butterflies?
#   Setup
# I downloaded two datasets, on that tracked monarchs that migrated to coastal California for the winter 
# and the other tracks monarchs that migrate to Mexico

# -------
# Description
# |Dataset                               |Fields used                                                                                                            |Role in analysis
# |Western Monarch Count[1]               |'SITE ID', 'COUNTY or REGION', annual mid-season ('1997'–'2025'), and late-season ('LS 2016-17'–'LS 2025-2026') counts | Supplies Western overwintering counts and within-season survival ('LS / Mid-season')
# Eastern migratory monarch butterfly[2] |'year', 'overwinter[ha]', 'lag(overwinter)', 'returnrate'                                                              | Supplies Eastern sanctuary area (hectares) and inter-annual population retention 

# -------
# Variable Meaning

# One observation is one overwintering season in a specific region (Western vs. Eastern). Joining the cleaned regional summaries gives 29 total region-year observations (17 Eastern seasons from 2006–2022; 12 Western seasons from 2014–2025, including 9 seasons with paired Late-Season survival counts).
# In order to evaluate survival within and across regions on comparable scales, define two metrics:
  
  # Within-Season Survival Rate (%) = 100 × (Late-Season Count / Mid-Season Count)
  # Annual Retention Ratio = Population(t) / Population(t - 1)   (where t is the year and t-1 is the previous yr)

# Note: Because the Eastern dataset measures total occupied forest area in hectares rather than separate mid/late-winter counts, Within-Season Survival (%) can only be directly measured in the West, while Annual Retention Ratio compares population persistence across both regions.)

# -------
# Data Wrangling

# Check Working Directory
list.files()

# Load datasets
west_raw <- read_csv("western_monarchs.csv", show_col_types = FALSE)
east_raw <- read_csv("eastern_monarchs.csv", show_col_types = FALSE)

# Clean Western site-level data (exclude summary rows where SITE ID is NA)
west_sites <- west_raw |>
  filter(!is.na('SITE ID')) |>
  mutate(across(-c('SITE ID', 'SITE NAME', 'COUNTY or REGION'), 
                ~ as.numeric(str_remove_all(as.character(.), ","))))

# Summarize Western totals by season (Mid-season vs. Late-season)
years_ls <- 2016:2025
ls_cols  <- c("LS 2016-17", "LS 2017-2018", "LS 2018-2019", "LS 2019-2020",
              "LS 2020-2021", "LS 2021-2022", "LS 2022-2023", "LS 2023-2024",
              "LS 2024-2025", "LS 2025-2026")

west_annual <- tibble(
  year = 1997:2025,
  region = "Western",
  abundance = map_dbl(as.character(1997:2025), ~ sum(west_sites[[.x]], na.rm = TRUE)),
  late_season = map_dbl(as.character(1997:2025), function(yr) {
    idx <- match(as.integer(yr), years_ls)
    if (is.na(idx)) return(NA_real_)
    sum(west_sites[[ls_cols[idx]]], na.rm = TRUE)
  })
) |>
  arrange(year) |>
  mutate(
    lag_abundance = lag(abundance),
    retention_ratio = abundance / lag_abundance,
    within_winter_survival = 100 * (late_season / abundance)
  ) |>
  filter(year >= 2006) # Align timeframe with Eastern dataset

# Clean Eastern data
east_annual <- east_raw |>
  arrange(as.integer(year)) |>
  transmute(
    year = as.integer(year),
    region = "Eastern",
    abundance = as.numeric(`overwinter[ha]`),
    late_season = NA_real_,
    lag_abundance = lag(abundance),
    retention_ratio = abundance / lag_abundance,
    within_winter_survival = NA_real_
  )
 
# -------
# Matching & Data Audit

# Stack the cleaned regional tables into a single dataset ('monarchs') keyed by 'region' and 'year', and audit for duplicate keys or invalid ratios.

monarchs <- bind_rows(west_annual, east_annual) |>
  filter(!is.na(retention_ratio))

# Data audit checks
audit_tbl <- tibble(
  Check = c("Missing retention values",
            "Duplicate region-year keys",
            "Western seasons retained",
            "Eastern seasons retained",
            "Total region-seasons retained"),
  Result = c(
    sum(is.na(monarchs$retention_ratio)),
    nrow(monarchs) - nrow(distinct(monarchs, region, year)),
    sum(monarchs$region == "Western"),
    sum(monarchs$region == "Eastern"),
    nrow(monarchs)
  )
)

print(kable(audit_tbl, caption = "Summary of the data audit"))
 
# -------
# Data Transformation

# In the Western dataset, raw sums across all sites include sites monitored in mid-season but missed in late-season. To ensure an apples-to-apples within-winter survival rate, also computed a paired-site survival rate using only sites surveyed in both mid-season and late-season for a given winter.

paired_west <- map2_dfr(as.character(years_ls), ls_cols, function(mid_col, ls_col) {
  df <- west_sites |>
    filter(!is.na(.data[[mid_col]]) & !is.na(.data[[ls_col]]) & .data[[mid_col]] > 0)
  tibble(
    year = as.integer(mid_col),
    paired_sites = nrow(df),
    mid_total = sum(df[[mid_col]]),
    ls_total = sum(df[[ls_col]]),
    paired_survival_pct = 100 * (ls_total / mid_total)
  )
})

print(kable(paired_west, digits = 1, caption = "Western Paired-Site Survival"))

# -------
# Exploratory Data Analysis (EDA)
  
# The summaries below compare annual population retention ratios across both regions (2007–2025) alongside paired within-winter survival percentages for Western sites (2016–2025).

eda_summary <- monarchs |>
  group_by(region) |>
  summarise(
    Seasons = n(),
    Minimum = round(min(retention_ratio, na.rm = TRUE), 2),
    Median  = round(median(retention_ratio, na.rm = TRUE), 2),
    Mean    = round(mean(retention_ratio, na.rm = TRUE), 2),
    Maximum = round(max(retention_ratio, na.rm = TRUE), 2)
  )

print(kable(eda_summary, caption = "Annual Retention Ratio (Pop_t / Pop_t-1) by Region"))

# Plot 1: Boxplot of Annual Retention Ratio
p1 <- ggplot(monarchs, aes(x = region, y = retention_ratio, fill = region)) +
  geom_boxplot(alpha = 0.75, width = 0.45, outlier.shape = NA) +
  geom_jitter(width = 0.12, size = 2, alpha = 0.8) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray40") +
  scale_fill_manual(values = c("Eastern" = "#2b5c8f", "Western" = "#d95f02")) +
  labs(title = "Annual Retention Ratio by Region",
       subtitle = "Dashed line = 1.0 (stable population)",
       x = "Wintering Region", y = "Retention Ratio (Year t / Year t-1)") +
  theme_minimal() +
  theme(legend.position = "none")

# Plot 2: Western Within-Winter Survival (%)
p2 <- ggplot(paired_west, aes(x = year, y = paired_survival_pct)) +
  geom_line(color = "#d95f02", linewidth = 1) +
  geom_point(size = 2.5, color = "#d95f02") +
  geom_hline(yintercept = mean(paired_west$paired_survival_pct), 
             linetype = "dashed", color = "gray40") +
  ylim(0, 100) +
  labs(title = "Western Within-Winter Survival (%)",
       subtitle = "Paired sites (Mid-Season to Late-Season)",
       x = "Season Year", y = "Survival Rate (%)") +
  theme_minimal()

# Display both EDA plots side by side
grid.arrange(p1, p2, ncol = 2)

# -------
# Modeling
  
# To formally test whether region predicts population persistence without extreme rebound outliers distorting the mean, fit a linear model on the log-transformed retention ratio  ('log(retention_ratio)') as the outcome and 'region' as the predictor.
monarchs <- monarchs |>
  mutate(log_retention = log(retention_ratio))

fit_region <- lm(log_retention ~ region, data = monarchs)
print(summary(fit_region))

# Plot 3: Log Annual Retention Ratio Over Time
p3 <- ggplot(monarchs, aes(x = year, y = log_retention, color = region)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(size = 2.5) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_color_manual(values = c("Eastern" = "#2b5c8f", "Western" = "#d95f02")) +
  labs(title = "Log Annual Retention Ratio Over Time by Region",
       subtitle = "Values above 0 indicate population growth; below 0 indicate decline",
       x = "Year", y = "Log Retention Ratio") +
  theme_minimal()

print(p3)

# -------
# Model Diagnostics & Outliers

par(mfrow = c(1, 2))
plot(fit_region, which = 1, main = "Residuals vs Fitted")
plot(fit_region, which = 2, main = "Normal Q-Q")
par(mfrow = c(1, 1)) # Reset plotting layout

outliers_tbl <- monarchs |>
  mutate(fitted_log = fitted(fit_region),
         resid_log = resid(fit_region)) |>
  arrange(desc(abs(resid_log))) |>
  slice(1:3) |>
  select(region, year, abundance, retention_ratio, log_retention, resid_log)

print(kable(outliers_tbl, digits = 2, caption = "Largest model residuals across regions"))

# -------
# Findings & Conclusions

# Based on the two datasets, the Eastern wintering region shows a higher and much more stable year-over-year survival/retention rate than the Western wintering region, although extreme swings in the Western population make the statistical difference between the two regions small.
# When comparing year-over-year population retention (how much of the population returns the following winter), the Eastern monarch sanctuaries in Mexico stay far more consistent from year to year than Western coastal sites. From 2006 to 2022, the Eastern population’s annual retention ratio stayed within a relatively tight range of 0.38 to 3.55, with a geometric mean retention of 0.93 (meaning about 93% of the previous year's forest area was maintained on average). 
# In contrast, the Western population experienced dramatic up-and-down cycles between 2006 and 2025, with annual retention ratios ranging from a severe crash of 0.04 in 2020 (dropping from 29,429 to just 1,901 butterflies) to a massive rebound of 130.06 in 2021 (jumping back to 247,246 butterflies). Despite these huge rebounds, the Western region’s geometric mean retention was lower at 0.86.
# Looking closer at survival within a single winter in the West, the paired mid-season (Thanksgiving) and late-season (New Year’s) counts show substantial winter loss. Across the nine winters from 2016–17 to 2025–26, Western overwintering sites lost between 28% and 58% of their counted butterflies over just a few weeks—leaving an average within-winter survival rate of roughly 57%. Overall, while Western monarchs can bounce back quickly in good years, Eastern monarchs experience noticeably steadier overwintering survival.

# Other factors
# Different ways of measuring population size: The Eastern dataset measures occupied forest area in hectares (overwinter[ha]), while the Western dataset counts individual butterflies at specific sites. Because butterfly density per hectare can vary, comparing hectares to raw headcounts is only an approximation.
# Missing late-winter data for the East: The Western dataset tracks monarchs at both the middle and end of winter, whereas the Eastern dataset only reports one overall winter measurement per year. Because of this, we cannot directly compare six-week mid-to-late winter survival rates between the two regions.
# Year-over-year retention ratios do not account for spring and summer breeding conditions, weather, and fall migration mortality before the butterflies ever reach their winter sites, which could affect data