# ============================================================
# HRRR weather (Open-Meteo Historical Forecast API) -> 4h-preceding
# features for EMS windows (2024-2025)
# Join keys: district_code + window_start_utc
# Each EMS row gets the weather for its own district during
# [window_start - 4h, window_start).
#
# Why this source: the old ERA5 archive computes weather_code only from
# clouds, precipitation and snow, so fog, freezing rain and thunder never
# appear, and it has no visibility or CAPE. HRRR is a 3 km NOAA model
# archived hourly since 2018, and it has visibility and CAPE.
#
# Inputs  (in data/): ems_2024_2025_4h_join_keys.csv
#                     community_districts_2026.csv
# Outputs (in data/): weather_hrrr_districts/      (one file per district, for resuming)
#                     weather_hourly_cd_2024_2025_hrrr_raw.csv
#                     ems_2024_2025_with_weather_4h.csv   (same name as before,
#                                                          so the crash script still works)
# Units: temperature F, precipitation/rain/snowfall inches, wind mph,
#        visibility miles, snow depth inches, CAPE J/kg
# ============================================================

library(tidyverse)   # includes lubridate
library(httr2)
library(sf)

data_dir  <- "data"
cache_dir <- file.path(data_dir, "weather_hrrr_districts")
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

# Open-Meteo model names to try, in order. The first one that returns data
# is used for every district. (Model names have changed over time, so the
# script tests them instead of assuming one.) gfs_seamless is the fallback:
# it blends GFS with HRRR over the US.
model_candidates <- c("ncep_hrrr_conus", "gfs_hrrr", "gfs_seamless")

# ------------------------------------------------------------
# 1. EMS windows and one point per community district
# ------------------------------------------------------------
ems <- read_csv(file.path(data_dir, "ems_2024_2025_4h_join_keys.csv"),
                col_types = cols(.default = col_character())) |>
  mutate(window_start_utc = ymd_hms(window_start_utc))

# Every window starts exactly on the hour (needed to match hourly weather)
stopifnot(all(minute(ems$window_start_utc) == 0 & second(ems$window_start_utc) == 0))

cd_pts <- read_csv(file.path(data_dir, "community_districts_2026.csv"),
                   col_types = cols(.default = col_character())) |>
  st_as_sf(wkt = "the_geom", crs = 4326) |>
  st_make_valid() |>
  transmute(district_code = as.character(BoroCd)) |>
  filter(district_code %in% unique(ems$district_code)) |>   # drops parks/airports
  st_transform(2263) |>
  st_point_on_surface() |>          # a point guaranteed inside each district
  st_transform(4326)

xy <- st_coordinates(cd_pts)
coords <- cd_pts |>
  st_drop_geometry() |>
  mutate(lon = xy[, 1], lat = xy[, 2])

stopifnot(nrow(coords) == n_distinct(ems$district_code))   # all 59 districts

# ------------------------------------------------------------
# 2. Download hourly weather per district
# ------------------------------------------------------------
hourly_vars <- c(
  "temperature_2m", "apparent_temperature", "dew_point_2m", "relative_humidity_2m",
  "precipitation", "rain", "snowfall", "snow_depth",
  "weather_code", "visibility", "cape",
  "wind_speed_10m", "wind_gusts_10m"
)

wx_request <- function(lat, lon, model, start_date, end_date) {
  req <- request("https://historical-forecast-api.open-meteo.com/v1/forecast") |>
    req_url_query(
      latitude           = round(lat, 4),
      longitude          = round(lon, 4),
      start_date         = start_date,
      end_date           = end_date,
      hourly             = paste(hourly_vars, collapse = ","),
      models             = model,
      timezone           = "GMT",          # UTC timestamps, no DST gaps
      temperature_unit   = "fahrenheit",
      precipitation_unit = "inch",
      wind_speed_unit    = "mph"
    ) |>
    req_timeout(300) |>
    # 429 = rate limit. Wait longer each time before retrying.
    req_retry(max_tries = 6, retry_on_failure = TRUE,
              is_transient = \(resp) resp_status(resp) %in% c(429, 500, 502, 503, 504),
              backoff = \(attempt) 60 * attempt)
  tok <- Sys.getenv("OPEN_METEO_API_KEY")   # optional, only if you have one
  if (tok != "") req <- req_url_query(req, apikey = tok)
  req
}

# Turn the JSON into a tibble with consistent units
parse_wx <- function(res, model, district_code) {
  h <- as_tibble(res$hourly)
  # Some responses add the model name to each column; remove it
  names(h) <- sub(paste0("_", model, "$"), "", names(h))
  units <- res$hourly_units
  names(units) <- sub(paste0("_", model, "$"), "", names(units))
  
  # Any variable the model doesn't have comes back empty; keep it as NA
  for (v in setdiff(hourly_vars, names(h))) h[[v]] <- NA_real_
  h <- h |> mutate(across(all_of(hourly_vars), ~ suppressWarnings(as.numeric(.x))))
  
  # Visibility -> miles, snow depth -> inches (unit depends on the API)
  vis_u  <- units$visibility %||% "m"
  snow_u <- units$snow_depth %||% "m"
  h |>
    mutate(
      visibility = if (vis_u %in% c("ft", "feet")) visibility / 5280 else visibility / 1609.344,
      snow_depth = if (snow_u %in% c("ft", "feet")) snow_depth * 12 else snow_depth * 39.3701,
      district_code = district_code
    ) |>
    select(district_code, time, all_of(hourly_vars))
}

# Pick the model: test each candidate on one week for the first district
model_file <- file.path(cache_dir, "model_used.txt")
if (file.exists(model_file)) {
  wx_model <- readLines(model_file, n = 1)
} else {
  wx_model <- NA_character_
  for (m in model_candidates) {
    res <- tryCatch(
      wx_request(coords$lat[1], coords$lon[1], m, "2024-07-01", "2024-07-07") |>
        req_perform() |>
        resp_body_json(simplifyVector = TRUE),
      error = function(e) { message("Model ", m, ": request failed (", conditionMessage(e), ")"); NULL }
    )
    if (is.null(res)) next
    h <- parse_wx(res, m, coords$district_code[1])
    has_temp <- mean(!is.na(h$temperature_2m))
    has_vis  <- mean(!is.na(h$visibility))
    message("Model ", m, ": temperature ", round(100 * has_temp), "% filled, ",
            "visibility ", round(100 * has_vis), "% filled")
    if (has_temp > 0.9) { wx_model <- m; break }
  }
  if (is.na(wx_model)) stop("None of the models returned data. Check the model names on the docs page.")
  writeLines(wx_model, model_file)
}
message("Using model: ", wx_model)

# Download each district (skips districts already saved, so you can rerun
# after a rate-limit stop and it picks up where it left off)
for (i in seq_len(nrow(coords))) {
  f <- file.path(cache_dir, paste0("cd_", coords$district_code[i], ".rds"))
  if (file.exists(f)) next
  res <- wx_request(coords$lat[i], coords$lon[i], wx_model,
                    "2023-12-31",     # room for the 4h lookback
                    "2026-01-01") |>  # last window starts 2026-01-01 01:00 UTC
    req_perform() |>
    resp_body_json(simplifyVector = TRUE)
  saveRDS(parse_wx(res, wx_model, coords$district_code[i]), f)
  message("Weather ", i, "/", nrow(coords), ": district ", coords$district_code[i])
  Sys.sleep(15)   # stay under the free API's per-minute limit
}

weather_raw <- list.files(cache_dir, pattern = "^cd_.*\\.rds$", full.names = TRUE) |>
  map(readRDS) |>
  bind_rows()
stopifnot(n_distinct(weather_raw$district_code) == nrow(coords))

# Cap impossible hourly rain (glitches where HRRR runs are stitched together).
# NYC's record is about 3 in/hr. Capping here, before the 4h sums, keeps
# every rain feature exact.
max_hr_in <- 3
message("Hours capped for impossible rain: ",
        sum(weather_raw$precipitation > max_hr_in, na.rm = TRUE))
weather_raw <- weather_raw |>
  mutate(across(c(precipitation, rain), ~ pmin(.x, max_hr_in)))

write_csv(weather_raw, file.path(data_dir, "weather_hourly_cd_2024_2025_hrrr_raw.csv"))

# ------------------------------------------------------------
# 2b. Checks on the download
# ------------------------------------------------------------
# Share missing per variable. A variable at 100% missing is one this model
# doesn't provide; its features are dropped automatically in step 3.
print(
  weather_raw |>
    summarise(across(all_of(hourly_vars), ~ round(mean(is.na(.x)), 3))) |>
    pivot_longer(everything(), names_to = "variable", values_to = "share_missing"),
  n = Inf
)

# Which weather codes appear (fog = 45/48, freezing = 56/57/66/67, thunder = 95+)
print(count(weather_raw, weather_code), n = Inf)

# Visibility should mostly be several miles, with a low tail for fog
print(summary(weather_raw$visibility))

# Low share = districts share grid cells. Should be much higher than with ERA5.
message("Share of distinct weather rows: ",
        round(nrow(distinct(select(weather_raw, -district_code))) / nrow(weather_raw), 3))

# Hourly series must have no gaps, or the rolling windows would be wrong
gap_check <- weather_raw |>
  mutate(t = ymd_hm(time, tz = "UTC")) |>
  group_by(district_code) |>
  summarise(no_gaps = all(diff(as.numeric(t)) == 3600), .groups = "drop")
stopifnot(all(gap_check$no_gaps))

# ------------------------------------------------------------
# 3. Rolling 4h features at every hour, per district
#    Open-Meteo conventions:
#    - precipitation/rain/snowfall at hour t = total over (t-1h, t]
#      -> use hours t-3..t (k = 0:3), covering (window_start - 4h, window_start]
#    - temperature, visibility, CAPE, wind, etc. at hour t = value at that moment
#      -> use hours t-4..t-1 (k = 1:4), strictly before window_start
#    - weather_code: fog codes are instant (k = 1:4), precipitation codes
#      describe the preceding hour (k = 0:3)
# ------------------------------------------------------------

# Thresholds (adjust as needed)
# Binary flags are kept only where they combine several variables.
# Single-variable cutoffs (heavy rain, low visibility, heat, etc.) are left
# out because the numeric features already carry that information.
freeze_f       <- 32
cape_storm     <- 1000  # J/kg; with rain, a sign of thunderstorms
fog_spread_f   <- 2     # temp minus dew point at or below this = near saturation

# k = which hours back to use (0 = the hour stamped at window start)
lags <- function(x, k) map(k, \(i) if (i == 0) x else dplyr::lag(x, i))
roll_sum  <- function(x, k = 0:3) Reduce(`+`, lags(x, k))
roll_mean <- function(x, k = 1:4) Reduce(`+`, lags(x, k)) / length(k)
roll_max  <- function(x, k = 1:4) do.call(pmax, lags(x, k))
roll_min  <- function(x, k = 1:4) do.call(pmin, lags(x, k))
roll_any  <- function(cond, k = 1:4) as.integer(Reduce(`|`, lags(cond, k)))

weather_feats <- weather_raw |>
  mutate(
    time_utc        = ymd_hm(time, tz = "UTC"),
    dp_spread       = temperature_2m - dew_point_2m,
    # Liquid precipitation at or below freezing = freezing rain/drizzle
    freezing_precip = precipitation > 0 & temperature_2m <= freeze_f &
      coalesce(snowfall, 0) == 0,
    code_freezing   = weather_code %in% c(56, 57, 66, 67)
  ) |>
  arrange(district_code, time_utc) |>
  group_by(district_code) |>
  mutate(
    # ---- Precipitation (hours t-3..t) ----
    wx_precip_in_4h      = roll_sum(precipitation),
    wx_precip_hours_4h   = roll_sum(as.numeric(precipitation > 0)),
    wx_precip_max_hr_in  = roll_max(precipitation, k = 0:3),      # downpour intensity
    
    # ---- Visibility and fog ----
    wx_vis_min_mi        = roll_min(visibility),                  # worst visibility
    wx_vis_mean_mi       = roll_mean(visibility),
    wx_fog_proxy_4h      = roll_any(dp_spread <= fog_spread_f & relative_humidity_2m >= 95),
    wx_dewpoint_spread_f = roll_mean(dp_spread),                  # small = fog/frost likely
    
    # ---- Snow ----
    wx_snow_in_4h        = roll_sum(snowfall),
    wx_snow_depth_in     = roll_max(snow_depth),                  # snow still on the ground
    
    # ---- Ice ----
    wx_any_freezing_4h   = roll_any(code_freezing | freezing_precip, k = 0:3),
    wx_freeze_thaw_4h    = as.integer(roll_min(temperature_2m) <= freeze_f &
                                        roll_max(temperature_2m) >  freeze_f),
    wx_frost_risk_4h     = roll_any(temperature_2m <= freeze_f & dp_spread <= fog_spread_f),
    
    # ---- Thunderstorms ----
    wx_cape_max          = roll_max(cape),
    wx_storm_risk_4h     = roll_any(cape >= cape_storm & precipitation > 0, k = 0:3),
    
    # ---- Temperature ----
    wx_temp_mean_f       = roll_mean(temperature_2m),
    wx_feels_min_f       = roll_min(apparent_temperature),
    wx_feels_max_f       = roll_max(apparent_temperature),
    
    # ---- Wind ----
    wx_wind_mean_mph     = roll_mean(wind_speed_10m),
    wx_gust_max_mph      = roll_max(wind_gusts_10m)
    
    # ---- OPTIONAL: longer lookback (check with the team first) ----
    # Still past-only, but breaks the "4h before only" rule.
    # , wx_snow_in_24h        = roll_sum(snowfall, k = 0:23)
    # , wx_hours_freezing_24h = roll_sum(as.numeric(temperature_2m <= freeze_f), k = 1:24)
  ) |>
  ungroup() |>
  select(district_code, time_utc, starts_with("wx_"))

# Drop features the model couldn't provide (entirely empty)
empty <- names(weather_feats)[map_lgl(weather_feats, ~ all(is.na(.x)))]
if (length(empty) > 0) {
  message("Dropped (variable not provided by ", wx_model, "): ", paste(empty, collapse = ", "))
  weather_feats <- select(weather_feats, -all_of(empty))
}

# ------------------------------------------------------------
# 4. Join to EMS on district AND window start time
#    The feature row stamped at window_start summarizes the 4h before it.
# ------------------------------------------------------------
ems_weather <- ems |>
  left_join(weather_feats,
            by = c("district_code", "window_start_utc" = "time_utc"),
            relationship = "many-to-one")   # errors if weather has duplicate keys

stopifnot(nrow(ems_weather) == 258774)   # join added no rows

# Missing values per feature (should be empty or near 0)
print(
  ems_weather |>
    summarise(across(starts_with("wx_"), ~ sum(is.na(.x)))) |>
    pivot_longer(everything(), names_to = "feature", values_to = "n_missing") |>
    filter(n_missing > 0)
)

# Every district should have the same number of windows (4,386)
print(ems_weather |> count(district_code) |> count(n, name = "n_districts"))

# How often each flag fires (share of windows).
# Exactly 0 = the flag never fires and should be dropped.
# Near 1 = threshold too loose.
flag_cols <- c("wx_any_freezing_4h", "wx_freeze_thaw_4h", "wx_frost_risk_4h",
               "wx_fog_proxy_4h", "wx_storm_risk_4h")
print(
  ems_weather |>
    summarise(across(any_of(flag_cols), ~ round(mean(.x, na.rm = TRUE), 4))) |>
    pivot_longer(everything(), names_to = "flag", values_to = "share_of_windows"),
  n = Inf
)

# Should be 3 or less after the cap
print(max(ems_weather$wx_precip_max_hr_in, na.rm = TRUE))

# Spot check one row by hand: district 101, first window (00:00 ET Jan 1, 2024)
glimpse(ems_weather |> filter(district_code == "101") |> slice(1))
print(
  weather_raw |>
    filter(district_code == "101") |>
    mutate(time_utc = ymd_hm(time, tz = "UTC")) |>
    filter(time_utc >= ymd_hms("2024-01-01 01:00:00", tz = "UTC"),
           time_utc <= ymd_hms("2024-01-01 05:00:00", tz = "UTC")) |>
    select(time_utc, temperature_2m, precipitation, visibility, weather_code)
)

write_csv(ems_weather, file.path(data_dir, "ems_2024_2025_with_weather_4h.csv"))
message("Done: wrote ", file.path(data_dir, "ems_2024_2025_with_weather_4h.csv"))
