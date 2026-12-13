library(tidyverse)
library(councilcount)
library(sf)

# Load EMS incident dispatch data
ems_data <- read_csv("data/EMS_Incident_Dispatch_Data_20261201.csv")

# ACS 2018–2022 five-year estimates (latest supported by councilcount).
acs_year <- "2022"

vars <- c(
  population = "DP02_0088E",
  under_18 = "DP05_0019E",
  age_65_plus = "DP05_0024E",
  white = "DP05_0079E",
  black = "DP05_0080E",
  asian = "DP05_0082E",
  hispanic = "DP05_0073E",
  unemployment_rate = "DP03_0009PE",
  households = "DP02_0001E",
  snap = "DP03_0074E",
  bachelors = "DP02_0068E",
  population_25_plus = "DP02_0059E",
  disabled = "DP02_0072E",
  civilian_population = "DP02_0071E",
  uninsured = "DP03_0099E",
  insured = "DP03_0096E",
  limited_english = "DP02_0115E",
  population_5_plus = "DP02_0112E",
  public_transit = "DP03_0021E",
  workers = "DP03_0018E"
)

vars <- c(
  vars,
  income_under_10k = "DP03_0052E",
  income_10k_15k = "DP03_0053E",
  income_15k_25k = "DP03_0054E",
  income_25k_35k = "DP03_0055E",
  income_35k_50k = "DP03_0056E"
)

demographic_raw <- get_geo_estimates(
  acs_year = acs_year,
  geo = "communitydist",
  var_codes = unname(vars)
)

demographic_data <- demographic_raw |>
  st_drop_geometry() |>
  transmute(
    community_district = communitydist,

    # Population
    population = DP02_0088E,

    # Age
    pct_under_18 = DP05_0019PE,
    pct_65_plus = DP05_0024PE,

    # Race and ethnicity
    pct_white = DP05_0079PE,
    pct_black = DP05_0080PE,
    pct_asian = DP05_0082PE,
    pct_hispanic = DP05_0073PE,

    # Socioeconomic characteristics
    pct_unemployed = DP03_0009PE,
    pct_snap = DP03_0074PE,
    pct_bachelors = DP02_0068PE,

    # Health
    pct_disabled = DP02_0072PE,
    pct_uninsured = DP03_0099PE,

    # Language
    pct_limited_english = DP02_0115PE,

    # Transportation
    pct_public_transit = DP03_0021PE,

    # Household income
    pct_income_under_25k = (DP03_0052PE +
      DP03_0053PE +
      DP03_0054PE),

    pct_income_under_50k = (DP03_0052PE +
      DP03_0053PE +
      DP03_0054PE +
      DP03_0055PE +
      DP03_0056PE)
  )

stopifnot(
  nrow(demographic_data) > 0,
  !anyNA(demographic_data$community_district),
  !anyDuplicated(demographic_data$community_district)
)
metrics <- demographic_data |>
  select(-community_district) |>
  names()
stopifnot(every(select(demographic_data, all_of(metrics)), is.numeric))

# Replace invalid ACS estimates with missing values.
standard_codes <- c(101:112, 201:212, 301:318, 401:414, 501:503)
demographic_data <- demographic_data |>
  mutate(
    across(all_of(metrics), ~ case_when(
      !is.finite(.x) | .x < 0 ~ NA_real_,
      TRUE ~ .x
    )),
    across(starts_with("pct_"), ~ if_else(.x > 100, NA_real_, .x)),
    borough = case_when(
      str_sub(as.character(community_district), 1, 1) == "1" ~ "Manhattan",
      str_sub(as.character(community_district), 1, 1) == "2" ~ "Bronx",
      str_sub(as.character(community_district), 1, 1) == "3" ~ "Brooklyn",
      str_sub(as.character(community_district), 1, 1) == "4" ~ "Queens",
      str_sub(as.character(community_district), 1, 1) == "5" ~ "Staten Island"
    ),
    is_standard_district = community_district %in% standard_codes
  ) |>
  relocate(borough, is_standard_district, .after = community_district) |>
  arrange(community_district)

# Keep a complete district-level demographics table for the delay analysis.
write_csv(
  demographic_data,
  "data/district_profiles.csv",
  na = ""
)

# Ensure community district identifiers have the same data type
ems_data <- ems_data |>
  mutate(COMMUNITYDISTRICT = as.integer(COMMUNITYDISTRICT))

# Join demographic characteristics by community district
ems_enriched <- ems_data |>
  left_join(
    demographic_data |> select(community_district, all_of(metrics)),
    by = c("COMMUNITYDISTRICT" = "community_district"),
    relationship = "many-to-one",
    na_matches = "never"
  )

# Verify that the join preserves the number of observations
stopifnot(nrow(ems_data) == nrow(ems_enriched))

# Check the matching rate
ems_enriched |>
  summarise(
    total_incidents = n(),
    matched = sum(!is.na(population)),
    unmatched = sum(is.na(population)),
    pct_matched = mean(!is.na(population)) * 100
  )

# Identify unmatched community districts
ems_enriched |>
  filter(is.na(population)) |>
  count(COMMUNITYDISTRICT, sort = TRUE)

# Save the enriched dataset
write_csv(
  ems_enriched,
  "data/ems_incident_dispatch_enriched.csv"
)
