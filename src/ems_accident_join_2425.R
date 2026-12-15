# ============================================================
# NYPD Motor Vehicle Collisions (crashes) -> 4h-preceding crash counts for EMS windows (2024-2025)
# Join keys: district_code + window_start_utc
# Each EMS row gets the number of crashes in its own district during
# [window_start - 4h, window_start). One row in the NYPD data = one crash
# ("collision" and "crash" mean the same thing here).
# The crash counts are added onto the EMS + weather file, so the final
# output has EMS + weather + crashes. Every EMS row is kept.
# Inputs  (in data/): ems_2024_2025_with_weather_4h.csv   (from the weather script)
#                     community_districts_2026.csv
# Outputs (in data/): crashes_months/       (one saved file per month, for resuming)
#                     crashes_2024_2025_raw.csv
#                     crashes_2024_2025_clean.csv
#                     ems_2024_2025_weather_crashes_4h.csv
# ============================================================

library(tidyverse)   # includes lubridate
library(httr2)
library(sf)

data_dir <- "data"
dir.create(data_dir, showWarnings = FALSE)

ny <- "America/New_York"   # crash dates/times are NYC local time

# ------------------------------------------------------------
# 1. Download crashes from NYC Open Data, one month at a time
#    Filtered on the server: only Dec 2023 - Dec 2025, only crashes
#    WITH a location (crashes without one can't be placed in a district).
#    Each month is saved to data/crashes_months/. If the download stops,
#    run step 1 again: months already saved are skipped.
# ------------------------------------------------------------
base_url   <- "https://data.cityofnewyork.us/resource/h9gi-nx95.csv"
months_dir <- file.path(data_dir, "crashes_months")
dir.create(months_dir, showWarnings = FALSE)

# Dec 2023 is included for the 4h lookback before the first window
month_starts <- seq(as.Date("2023-12-01"), as.Date("2025-12-01"), by = "month")

fetch_month <- function(m_start) {
  m_end <- m_start %m+% months(1)
  req <- request(base_url) |>
    req_url_query(
      `$where` = paste0(
        "crash_date >= '", m_start, "T00:00:00' AND ",
        "crash_date < '",  m_end,   "T00:00:00' AND ",
        "latitude IS NOT NULL AND longitude IS NOT NULL"
      ),
      `$order` = "crash_date",
      `$limit` = 50000          # one month is ~10k crashes, well under this
    ) |>
    req_timeout(600) |>
    req_retry(max_tries = 5, retry_on_failure = TRUE,
              backoff = function(attempt) 20)
  tok <- Sys.getenv("SOCRATA_APP_TOKEN")   # optional, avoids throttling
  if (tok != "") req <- req_headers(req, `X-App-Token` = tok)
  tmp <- tempfile(fileext = ".csv")
  writeLines(resp_body_string(req_perform(req)), tmp)
  out <- read_csv(tmp, col_types = cols(.default = col_character()))
  if (nrow(out) >= 50000) stop("Month ", m_start, " hit the 50,000 row limit; raise $limit.")
  out
}

raw_path <- file.path(data_dir, "crashes_2024_2025_raw.csv")

if (file.exists(raw_path)) {
  crashes_raw <- read_csv(raw_path, col_types = cols(.default = col_character()))
  message("Loaded saved crashes: ", format(nrow(crashes_raw), big.mark = ","), " rows")
} else {
  for (m in as.character(month_starts)) {
    month_file <- file.path(months_dir, paste0("crashes_", m, ".rds"))
    if (file.exists(month_file)) next   # already downloaded
    pg <- fetch_month(as.Date(m))
    saveRDS(pg, month_file)
    message("Crashes ", substr(m, 1, 7), ": ", format(nrow(pg), big.mark = ","), " rows")
  }
  crashes_raw <- list.files(months_dir, pattern = "\\.rds$", full.names = TRUE) |>
    map(readRDS) |>
    bind_rows() |>
    distinct(collision_id, .keep_all = TRUE)   # safety: no duplicate crashes
  write_csv(crashes_raw, raw_path)
  message("Saved ", format(nrow(crashes_raw), big.mark = ","), " crashes to ", raw_path)
}

# Crashes per month (a sudden drop would mean a month failed to download)
print(count(crashes_raw, month = substr(crash_date, 1, 7)), n = Inf)

# ------------------------------------------------------------
# 2. Clean: combine date + time into one timestamp, drop bad coordinates
# ------------------------------------------------------------
crashes <- crashes_raw |>
  mutate(
    # crash_date is "2024-03-01T00:00:00.000", crash_time is "14:05" or "2:39"
    crash_local_txt = paste(substr(crash_date, 1, 10), crash_time),
    # Parse as clock time, then attach NY time zone. roll_dst handles the
    # hour that doesn't exist when clocks spring forward.
    crash_time_ny = force_tz(ymd_hm(crash_local_txt, tz = "UTC", quiet = TRUE),
                             tzone = ny, roll_dst = c("boundary", "post")),
    latitude  = suppressWarnings(as.numeric(latitude)),
    longitude = suppressWarnings(as.numeric(longitude)),
    across(starts_with("number_of_"), ~ coalesce(suppressWarnings(as.numeric(.x)), 0))
  )

message("Crashes with unreadable date/time (dropped): ", sum(is.na(crashes$crash_time_ny)))

# Coordinates of 0 or far outside NYC are recording errors
good_xy <- !is.na(crashes$latitude) & !is.na(crashes$longitude) &
  between(crashes$latitude, 40.45, 40.95) & between(crashes$longitude, -74.30, -73.65)
message("Crashes with bad coordinates (dropped): ", format(sum(!good_xy), big.mark = ","))

crashes <- crashes[good_xy & !is.na(crashes$crash_time_ny), ] |>
  mutate(any_injury = number_of_persons_injured > 0 | number_of_persons_killed > 0)

# ------------------------------------------------------------
# 3. Assign each crash to a community district
# ------------------------------------------------------------
cd <- read_csv(file.path(data_dir, "community_districts_2026.csv"),
               col_types = cols(.default = col_character())) |>
  st_as_sf(wkt = "the_geom", crs = 4326) |>
  st_make_valid() |>
  st_transform(2263) |>
  transmute(district_code = as.character(BoroCd))

crashes_cd <- crashes |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) |>
  st_transform(2263) |>
  st_join(cd, join = st_within) |>
  st_drop_geometry() |>
  filter(!is.na(district_code))

# Sanity check: borough name vs district prefix (1=MN, 2=BX, 3=BK, 4=QN, 5=SI)
# (many crashes have a blank borough; that's normal in this dataset)
print(count(crashes_cd, borough, cd_boro = substr(district_code, 1, 1)), n = 40)

print(
  tibble(
    step = c("downloaded (has location)", "valid date/time and coordinates",
             "inside a community district"),
    n    = c(nrow(crashes_raw), nrow(crashes), nrow(crashes_cd))
  ) |>
    mutate(pct_of_downloaded = round(100 * n / first(n), 1))
)

write_csv(crashes_cd, file.path(data_dir, "crashes_2024_2025_clean.csv"))

# ------------------------------------------------------------
# 4. Add crash counts for the 4 hours before each EMS window_start,
#    onto the EMS + weather file (all columns read as text so the
#    weather values are written back exactly as they were)
# ------------------------------------------------------------
ems <- read_csv(file.path(data_dir, "ems_2024_2025_with_weather_4h.csv"),
                col_types = cols(.default = col_character())) |>
  mutate(.row_id = row_number(),                   # remember the original EMS row order
         window_start_utc = ymd_hms(window_start_utc),
         feat_end   = window_start_utc,
         feat_start = window_start_utc - hours(4))

stopifnot(nrow(ems) == 258774)                     # all EMS rows present
stopifnot(any(startsWith(names(ems), "wx_")))      # weather columns present

# EMS districts that got no crashes (should be empty)
print(setdiff(unique(ems$district_code), unique(crashes_cd$district_code)))

# Weighted count of timestamps t falling in [a, b)
event_sum <- function(t, a, b, w = rep(1, length(t))) {
  keep <- !is.na(t)
  t <- t[keep]; w <- w[keep]
  if (length(t) == 0) return(rep(0, length(a)))
  o  <- order(t)
  ts <- t[o]
  cw <- c(0, cumsum(w[o]))
  cw[findInterval(b, ts, left.open = TRUE) + 1] - cw[findInterval(a, ts, left.open = TRUE) + 1]
}

build_feats <- function(w, key) {
  p <- filter(crashes_cd, district_code == key$district_code)
  a <- as.numeric(w$feat_start); b <- as.numeric(w$feat_end)
  t <- as.numeric(p$crash_time_ny)
  bind_cols(w, tibble(
    crashes_n        = event_sum(t, a, b),                               # all crashes
    crashes_injury_n = event_sum(t, a, b, as.numeric(p$any_injury))      # crashes with anyone hurt
  ))
}

ems_crashes <- ems |>
  group_by(district_code) |>
  group_modify(build_feats) |>
  ungroup() |>
  arrange(.row_id) |>                              # back to the original EMS row order
  relocate(district_code, .before = 1) |>
  select(-feat_start, -feat_end, -.row_id)

stopifnot(nrow(ems_crashes) == 258774)                                 # no rows lost or added
stopifnot(!anyDuplicated(select(ems_crashes, district_code, window_start_utc)))
print(summary(select(ems_crashes, starts_with("crashes_"))))
message("Columns: ", ncol(ems_crashes), " (EMS + weather + crashes)")

write_csv(ems_crashes, file.path(data_dir, "ems_2024_2025_weather_crashes_4h.csv"))
message("Done: wrote ", file.path(data_dir, "ems_2024_2025_weather_crashes_4h.csv"))