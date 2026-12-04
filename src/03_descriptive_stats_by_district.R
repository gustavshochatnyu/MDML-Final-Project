# Run from the project root:
# Rscript src/03_descriptive_stats_by_district.R [input_csv] [output_directory]
# Uses base R only. Defaults to the district-level ACS file, so districts
# are not weighted by the number of EMS incidents in the enriched file.
args <- commandArgs(trailingOnly = TRUE)
input_path <- if (length(args) >= 1L) args[1L] else
  "data/community_district_demographics_2022.csv"
output_dir <- if (length(args) >= 2L) args[2L] else
  "data/descriptive_stats"

demographics <- read.csv(input_path, stringsAsFactors = FALSE,
                         na.strings = c("", "NA", "NaN"))
if (!"community_district" %in% names(demographics) || nrow(demographics) == 0L) {
  stop("Input must contain community_district and at least one row.")
}
district <- as.character(demographics$community_district)
if (anyNA(district) || anyDuplicated(district)) {
  stop("Expected one row per district with no missing district codes.")
}
metrics <- setdiff(names(demographics), "community_district")
if (!length(metrics) || !all(vapply(demographics[metrics], is.numeric, logical(1)))) {
  stop("All demographic columns must be numeric.")
}
# Treat negative ACS sentinel values and nonfinite estimates as missing.
for (metric in metrics) {
  x <- demographics[[metric]]
  invalid <- !is.na(x) & (!is.finite(x) | x < 0 |
    (startsWith(metric, "pct_") & x > 100))
  if (any(invalid)) {
    warning(sprintf("%s: treating %d invalid estimates as missing.",
                    metric, sum(invalid)))
    demographics[[metric]][invalid] <- NA_real_
  }
}

borough_names <- c("1" = "Manhattan", "2" = "Bronx", "3" = "Brooklyn",
                   "4" = "Queens", "5" = "Staten Island")
standard_codes <- c(101:112, 201:212, 301:318, 401:414, 501:503)
profiles <- data.frame(
  community_district = district,
  borough = unname(borough_names[substr(district, 1L, 1L)]),
  is_standard_district = district %in% as.character(standard_codes),
  demographics[metrics],
  check.names = FALSE
)
profiles <- profiles[order(profiles$community_district), ]
rownames(profiles) <- NULL

# A district has one estimate per characteristic; within-district SDs and
# quantiles cannot be calculated from this aggregated input.
long_profiles <- do.call(rbind, lapply(metrics, function(metric) {
  data.frame(
    profiles[c("community_district", "borough", "is_standard_district")],
    characteristic = metric,
    unit = if (startsWith(metric, "pct_")) "percent (0-100)" else "count",
    value = profiles[[metric]],
    row.names = NULL
  )
}))

# Unweighted distribution of district estimates, using standard districts.
# These means are not citywide population percentages. ACS denominators
# differ by characteristic, so population-weighting all columns is invalid.
standard <- profiles[profiles$is_standard_district, ]
if (!nrow(standard)) stop("Input contains no standard community districts.")
summary_stats <- do.call(rbind, lapply(metrics, function(metric) {
  x <- standard[[metric]]
  observed <- x[!is.na(x)]
  q <- if (length(observed)) {
    as.numeric(quantile(observed, c(0, 0.25, 0.5, 0.75, 1)))
  } else rep(NA_real_, 5L)
  data.frame(
    characteristic = metric,
    unit = if (startsWith(metric, "pct_")) "percent (0-100)" else "count",
    n_districts = length(x), n_observed = length(observed),
    n_missing = sum(is.na(x)),
    mean = if (length(observed)) mean(observed) else NA_real_,
    sd = if (length(observed) > 1L) sd(observed) else NA_real_,
    min = q[1L], q25 = q[2L], median = q[3L], q75 = q[4L], max = q[5L]
  )
}))

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(profiles, file.path(output_dir, "district_profiles.csv"),
          row.names = FALSE, na = "")
write.csv(long_profiles, file.path(output_dir, "district_profiles_long.csv"),
          row.names = FALSE, na = "")
write.csv(summary_stats, file.path(output_dir, "summary_across_districts.csv"),
          row.names = FALSE, na = "")
message(sprintf("Saved %d district profiles (%d standard, %d special-area codes) to %s",
                nrow(profiles), nrow(standard),
                sum(!profiles$is_standard_district), output_dir))
print(summary_stats, row.names = FALSE, digits = 4)
