# Run from the project root: Rscript src/04_analyze_district_delays.R
# Outputs: 59 district profiles with EMS counts/rates, plus borough totals.
# delay_pct = 100 * reported life-threatening delays / life-threatening calls.
# Confirm the EMS summary's period, delay definition, and missing-time handling.
# District demographics describe areas, not the individual callers.

profiles <- read.csv("data/district_profiles.csv")
ems <- read.csv("data/ems_community_district_census_summary.csv")
out <- "data"
codes <- c(101:112, 201:212, 301:318, 401:414, 501:503)
profiles <- profiles[profiles$community_district %in% codes, ]
stopifnot(
  nrow(profiles) == 59L,
  !anyDuplicated(profiles$community_district),
  !anyDuplicated(ems$community_district_id),
  all(codes %in% ems$community_district_id)
)
d <- merge(
  profiles,
  ems,
  by.x = "community_district",
  by.y = "community_district_id",
  all.x = TRUE,
  sort = TRUE
)
count_fields <- c(
  "total_calls",
  "total_life_threatening_calls",
  "total_life_threatening_delays"
)
stopifnot(
  nrow(d) == 59L,
  all(vapply(
    d[count_fields],
    function(x) {
      all(is.finite(x) & x >= 0 & x == floor(x))
    },
    logical(1)
  )),
  all(d$total_life_threatening_calls > 0),
  all(d$total_life_threatening_delays <= d$total_life_threatening_calls),
  all(d$total_life_threatening_calls <= d$total_calls)
)
d$delay_pct <- 100 *
  d$total_life_threatening_delays /
  d$total_life_threatening_calls

# Rank by percentage; keep the count and denominator next to it for context.
d$delay_pct_rank <- rank(-d$delay_pct, ties.method = "min")
d <- d[order(-d$delay_pct, d$community_district), ]
first <- c("community_district", "borough", "delay_pct_rank", "delay_pct",
           "total_life_threatening_delays", "total_life_threatening_calls", "total_calls")
d <- d[c(first, setdiff(names(d), c(first, "is_standard_district")))]

# delay_pct uses borough totals: 100 * delays / life-threatening calls.
# Borough totals cover the 59 community districts, excluding joint interest areas.
boroughs <- do.call(
  rbind,
  lapply(split(d, d$borough), function(z) {
    data.frame(
      borough = z$borough[1L],
      n_districts = nrow(z),
      life_threatening_calls = sum(z$total_life_threatening_calls),
      delays = sum(z$total_life_threatening_delays),
      delay_pct = 100 *
        sum(z$total_life_threatening_delays) /
        sum(z$total_life_threatening_calls)
    )
  })
)

dir.create(out, recursive = TRUE, showWarnings = FALSE)
write.csv(d, file.path(out, "district_profiles_with_ems.csv"), row.names = FALSE)
write.csv(boroughs, file.path(out, "borough_delay_summary.csv"), row.names = FALSE)
message(sprintf("Saved 59 district profiles and 5 borough summaries to %s.", out))
