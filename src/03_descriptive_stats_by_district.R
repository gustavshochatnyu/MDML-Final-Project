args <- commandArgs(trailingOnly = TRUE)
input_path <- if (length(args) >= 1L) {
  args[1L]
} else {
  "data/community_district_demographics_2022.csv"
}
output_dir <- if (length(args) >= 2L) {
  args[2L]
} else {
  "data"
}

demographics <- read.csv(
  input_path,
  stringsAsFactors = FALSE,
  na.strings = c("", "NA", "NaN")
)
if (
  !"community_district" %in% names(demographics) || nrow(demographics) == 0L
) {
  stop("Input must contain community_district and at least one row.")
}
district <- as.character(demographics$community_district)
if (anyNA(district) || anyDuplicated(district)) {
  stop("Expected one row per district with no missing district codes.")
}
metrics <- setdiff(names(demographics), "community_district")
if (
  !length(metrics) ||
    !all(vapply(demographics[metrics], is.numeric, logical(1)))
) {
  stop("All demographic columns must be numeric.")
}
# Treat negative ACS sentinel values and nonfinite estimates as missing.
for (metric in metrics) {
  x <- demographics[[metric]]
  invalid <- !is.na(x) &
    (!is.finite(x) | x < 0 | (startsWith(metric, "pct_") & x > 100))
  if (any(invalid)) {
    warning(sprintf(
      "%s: treating %d invalid estimates as missing.",
      metric,
      sum(invalid)
    ))
    demographics[[metric]][invalid] <- NA_real_
  }
}

borough_names <- c(
  "1" = "Manhattan",
  "2" = "Bronx",
  "3" = "Brooklyn",
  "4" = "Queens",
  "5" = "Staten Island"
)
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

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(
  profiles,
  file.path(output_dir, "district_profiles.csv"),
  row.names = FALSE,
  na = ""
)
message(sprintf(
  "Saved %d district profiles (%d standard, %d special-area codes) to %s",
  nrow(profiles),
  sum(profiles$is_standard_district),
  sum(!profiles$is_standard_district),
  output_dir
))
