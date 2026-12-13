library(tidyverse)

profiles <- read_csv("data/district_profiles.csv", show_col_types = FALSE)
ems <- read_csv("data/ems_community_district_census_summary.csv", show_col_types = FALSE)
out <- "data"
codes <- c(101:112, 201:212, 301:318, 401:414, 501:503)
profiles <- profiles |> filter(community_district %in% codes)
stopifnot(
  nrow(profiles) == 59L,
  !anyDuplicated(profiles$community_district),
  !anyDuplicated(ems$community_district_id),
  all(codes %in% ems$community_district_id)
)
d <- profiles |>
  left_join(
    ems,
    by = c("community_district" = "community_district_id"),
    relationship = "one-to-one",
    na_matches = "never"
  )
count_fields <- c(
  "total_calls", "total_life_threatening_calls", "total_life_threatening_delays"
)
stopifnot(
  nrow(d) == 59L,
  all(map_lgl(select(d, all_of(count_fields)),
              ~ all(is.finite(.x) & .x >= 0 & .x == floor(.x)))),
  all(d$total_life_threatening_calls > 0),
  all(d$total_life_threatening_delays <= d$total_life_threatening_calls),
  all(d$total_life_threatening_calls <= d$total_calls)
)

# Rank by percentage; keep the count and denominator alongside it.
d <- d |>
  mutate(
    delay_pct = 100 * total_life_threatening_delays / total_life_threatening_calls,
    delay_pct_rank = min_rank(desc(delay_pct))
  ) |>
  arrange(desc(delay_pct), community_district) |>
  select(
    community_district, borough, delay_pct_rank, delay_pct,
    total_life_threatening_delays, total_life_threatening_calls, total_calls,
    everything(), -is_standard_district
  )

# Compute rates from borough totals, covering only the 59 standard districts.
boroughs <- d |>
  group_by(borough) |>
  summarise(
    n_districts = n(),
    life_threatening_calls = sum(total_life_threatening_calls),
    delays = sum(total_life_threatening_delays),
    delay_pct = 100 * delays / life_threatening_calls,
    .groups = "drop"
  )

dir.create(out, recursive = TRUE, showWarnings = FALSE)
write_csv(d, file.path(out, "district_profiles_with_ems.csv"), na = "")
write_csv(boroughs, file.path(out, "borough_delay_summary.csv"), na = "")
