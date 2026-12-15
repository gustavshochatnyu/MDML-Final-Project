# ============================================================
# Street construction permits -> 4h-preceding features for EMS windows (2024-2025)
# Join keys: district_code + window_start_utc
# Inputs  (in data/): ems_2024_2025_4h_join_keys.csv
#                     community_districts_2026.csv
# Outputs (in data/): permits_2024_2025_raw.csv
#                     permits_2024_2025_clean.csv
#                     ems_2024_2025_with_permits_4h.csv
# ============================================================

library(tidyverse)   # includes lubridate
library(httr2)
library(sf)

data_dir <- "data"
dir.create(data_dir, showWarnings = FALSE)

ny <- "America/New_York"   # permit timestamps are NYC local time

# ------------------------------------------------------------
# 1. Pull permits from NYC Open Data (Street Construction Permits 2022-Present)
#    - If data/permits_2024_2025_raw.csv exists, it is loaded (no download).
#    - Otherwise downloads in pages, saving progress after every page to
#      data/permit_pages_partial.rds. If it stops, just run step 1 again:
#      it continues from the last permit it saved.
# ------------------------------------------------------------
base_url <- "https://data.cityofnewyork.us/resource/tqtj-sjs8.csv"

keep_cols <- c(
  "permitnumber", "permitstatusshortdesc", "permitseriesshortdesc",
  "permittypedesc", "applicationtypeshortdesc",
  "permitissuedate", "emergencyissuedate",
  "issuedworkstartdate", "issuedworkenddate",
  "boroughname", "onstreetname", "fromstreetname", "tostreetname",
  "permitteename", "permitlinearfeet", "permittotalsqfeet",
  "permitestimatednumberofcuts", "permitnumberofzones",
  "equipmenttypedesc", "permitpurposecomments", "permitlocationcomments",
  "pavementshortdesc", "sidewalkshortdesc",
  "previouspermitnumber", "nextpermitnumber", "wkt"
)

# Broad pull. The exact 2024-2025 overlap filter happens in step 2,
# after missing work dates are filled in.
where_clause <- paste(
  "(issuedworkenddate >= '2023-12-31T00:00:00'",
  " OR (issuedworkenddate IS NULL AND permitissuedate >= '2023-01-01T00:00:00'))",
  "AND (permitissuedate <= '2025-12-31T23:59:59' OR permitissuedate IS NULL)"
)

# Fetch the next page of permits after last_id (sorted by permit number).
# This stays fast no matter how deep into the data we are.
fetch_after <- function(last_id, limit = 25000) {
  req <- request(base_url) |>
    req_url_query(
      `$select` = paste(keep_cols, collapse = ","),
      `$where`  = paste0("(", where_clause, ") AND permitnumber > '", last_id, "'"),
      `$order`  = "permitnumber",
      `$limit`  = limit
    ) |>
    req_timeout(600) |>
    req_retry(max_tries = 5, retry_on_failure = TRUE,
              backoff = function(attempt) 20)
  tok <- Sys.getenv("SOCRATA_APP_TOKEN")   # optional, avoids throttling
  if (tok != "") req <- req_headers(req, `X-App-Token` = tok)
  req_perform(req) |>
    resp_body_string() |>
    read_csv(col_types = cols(.default = col_character()))
}

raw_path     <- file.path(data_dir, "permits_2024_2025_raw.csv")
partial_path <- file.path(data_dir, "permit_pages_partial.rds")

if (file.exists(raw_path)) {
  permits_raw <- read_csv(raw_path, col_types = cols(.default = col_character()))
  message("Loaded saved permits: ", format(nrow(permits_raw), big.mark = ","), " rows")
} else {
  # Resume from saved progress if there is any
  pages   <- if (file.exists(partial_path)) readRDS(partial_path) else list()
  last_id <- if (length(pages) > 0) tail(pages[[length(pages)]]$permitnumber, 1) else ""
  if (length(pages) > 0) {
    message("Resuming after permit ", last_id, " (",
            format(sum(map_int(pages, nrow)), big.mark = ","), " rows already saved)")
  }
  
  repeat {
    pg <- fetch_after(last_id)
    if (nrow(pg) == 0) break
    pages[[length(pages) + 1]] <- pg
    last_id <- tail(pg$permitnumber, 1)
    saveRDS(pages, partial_path)   # progress saved after every page
    message("Fetched ", format(sum(map_int(pages, nrow)), big.mark = ","), " rows")
    if (nrow(pg) < 25000) break
  }
  
  permits_raw <- bind_rows(pages) |>
    distinct(permitnumber, .keep_all = TRUE)   # safety: no duplicate permits
  write_csv(permits_raw, raw_path)
  message("Saved ", format(nrow(permits_raw), big.mark = ","), " permits to ", raw_path)
}

# ------------------------------------------------------------
# 2. Clean, fill missing work dates, keep work overlapping 2024-2025
# ------------------------------------------------------------
permits <- permits_raw |>
  mutate(
    across(c(permitissuedate, emergencyissuedate,
             issuedworkstartdate, issuedworkenddate),
           ~ ymd_hms(.x, tz = ny, quiet = TRUE)),
    across(c(permitlinearfeet, permittotalsqfeet,
             permitestimatednumberofcuts, permitnumberofzones),
           ~ suppressWarnings(as.numeric(.x)))
  ) |>
  filter(is.na(permitstatusshortdesc) |
           !str_detect(permitstatusshortdesc, "VOID|CANCEL|DENIED|WITHDRAW|SUBMITTED"))

# Checks: share of missing dates, and which statuses exist
print(permits |>
        summarise(across(c(issuedworkstartdate, issuedworkenddate, permitissuedate),
                         ~ mean(is.na(.x)))))
print(count(permits, permitstatusshortdesc, sort = TRUE), n = 30)

# Median work duration per permit type, used to fill missing end dates
dur_by_type <- permits |>
  filter(!is.na(issuedworkstartdate), !is.na(issuedworkenddate),
         issuedworkenddate > issuedworkstartdate) |>
  mutate(days = as.numeric(difftime(issuedworkenddate, issuedworkstartdate,
                                    units = "days"))) |>
  group_by(permittypedesc) |>
  summarise(med_days = median(days), .groups = "drop")
overall_med <- median(dur_by_type$med_days, na.rm = TRUE)

permits <- permits |>
  left_join(dur_by_type, by = "permittypedesc") |>
  mutate(
    start_imputed = is.na(issuedworkstartdate),
    end_imputed   = is.na(issuedworkenddate),
    work_start = coalesce(issuedworkstartdate, emergencyissuedate, permitissuedate),
    work_end   = coalesce(issuedworkenddate,
                          work_start + ddays(coalesce(med_days, overall_med))),
    # Combined text field for the text model
    permit_text = str_squish(paste(
      coalesce(permitpurposecomments, ""),
      coalesce(permitlocationcomments, ""),
      coalesce(pavementshortdesc, ""),
      coalesce(sidewalkshortdesc, "")
    ))
  ) |>
  filter(!is.na(work_start), work_end >= work_start,
         work_start <= ymd_hms("2025-12-31 23:59:59", tz = ny),
         # 4h buffer so the first window (2024-01-01 00:00) has a lookback
         work_end   >= ymd_hms("2023-12-31 20:00:00", tz = ny))

# ------------------------------------------------------------
# 3. Assign each permit to a community district
#    The permit data has no district column, so we place each permit's
#    WKT shape inside the community district boundaries.
#    Permits with no usable location are dropped.
# ------------------------------------------------------------
has_shape <- !is.na(permits$wkt) &
  str_detect(permits$wkt, "^\\s*(MULTI)?(POINT|LINESTRING|POLYGON)\\s*\\(")

message("Permits with no usable location (dropped): ",
        format(sum(!has_shape), big.mark = ","), " of ",
        format(nrow(permits), big.mark = ","))
print(count(permits, geom_type = word(wkt, 1)))

# Are the permits we drop a particular kind?
print(
  permits |>
    mutate(no_location = !has_shape) |>
    group_by(no_location) |>
    summarise(
      n = n(),
      pct_emergency = mean(!is.na(emergencyissuedate)),
      pct_with_cuts = mean(coalesce(permitestimatednumberofcuts, 0) > 0),
      .groups = "drop"
    )
)

permits_sf <- permits[has_shape, ] |>
  st_as_sf(wkt = "wkt", crs = 4326)

# If coordinates turn out to be NY State Plane feet, relabel the CRS
if (st_bbox(permits_sf)[["xmin"]] > 1000) st_crs(permits_sf) <- 2263

permits_sf <- permits_sf[!st_is_empty(permits_sf), ] |>
  st_transform(2263)

# Community district boundaries (CSV export from NYC Open Data, in data/)
cd <- read_csv(file.path(data_dir, "community_districts_2026.csv"),
               col_types = cols(.default = col_character())) |>
  st_as_sf(wkt = "the_geom", crs = 4326) |>
  st_make_valid() |>
  st_transform(2263) |>
  transmute(district_code = as.character(BoroCd))

# One point per permit, because a street segment can cross a district line
permits_cd <- permits_sf |>
  st_point_on_surface() |>
  st_join(cd, join = st_within) |>
  st_drop_geometry() |>
  filter(!is.na(district_code))

# Sanity check: borough name vs district prefix (1=MN, 2=BX, 3=BK, 4=QN, 5=SI)
print(count(permits_cd, boroughname, cd_boro = substr(district_code, 1, 1)), n = 40)

write_csv(permits_cd, file.path(data_dir, "permits_2024_2025_clean.csv"))

# How many permits were kept at each step (for the write-up)
print(
  tibble(
    step = c("after cleaning (step 2)", "has a location (WKT)",
             "inside a community district"),
    n    = c(nrow(permits), nrow(permits_sf), nrow(permits_cd))
  ) |>
    mutate(pct_of_clean = round(100 * n / first(n), 1))
)

# ------------------------------------------------------------
# 4. Features for the 4 hours before each EMS window_start
# ------------------------------------------------------------
ems <- read_csv(file.path(data_dir, "ems_2024_2025_4h_join_keys.csv"),
                col_types = cols(.default = col_character())) |>
  mutate(window_start_utc = ymd_hms(window_start_utc),
         feat_end   = window_start_utc,
         feat_start = window_start_utc - hours(4))

# Check: UTC window starts match the Eastern column (should print TRUE)
print(
  ems |>
    mutate(utc_as_ny = format(with_tz(window_start_utc, ny), "%Y-%m-%d %H:%M:%S")) |>
    summarise(all_match = all(utc_as_ny == substr(window_start_eastern, 1, 19)))
)

# EMS districts that got no permits (should be empty or very short)
print(setdiff(unique(ems$district_code), unique(permits_cd$district_code)))

# Weighted count of intervals [s, e) overlapping [a, b). Assumes s <= e.
overlap_sum <- function(s, e, a, b, w = rep(1, length(s))) {
  if (length(s) == 0) return(rep(0, length(a)))
  os <- order(s); oe <- order(e)
  cs <- c(0, cumsum(w[os])); ce <- c(0, cumsum(w[oe]))
  started_before_b <- cs[findInterval(b, s[os], left.open = TRUE) + 1]  # s < b
  ended_by_a       <- ce[findInterval(a, e[oe]) + 1]                    # e <= a
  started_before_b - ended_by_a
}

# Count of timestamps t falling in [a, b)
event_count <- function(t, a, b) {
  t <- sort(t[!is.na(t)])
  findInterval(b, t, left.open = TRUE) - findInterval(a, t, left.open = TRUE)
}

build_feats <- function(w, key) {
  p <- filter(permits_cd, district_code == key$district_code)
  a <- as.numeric(w$feat_start); b <- as.numeric(w$feat_end)
  s <- as.numeric(p$work_start);  e <- as.numeric(p$work_end)
  emerg <- as.numeric(!is.na(p$emergencyissuedate))
  cuts  <- as.numeric(coalesce(p$permitestimatednumberofcuts, 0) > 0)
  bind_cols(w, tibble(
    permits_active_n       = overlap_sum(s, e, a, b),
    permits_active_emerg_n = overlap_sum(s, e, a, b, emerg),
    permits_active_cuts_n  = overlap_sum(s, e, a, b, cuts),
    permits_active_linft   = overlap_sum(s, e, a, b, coalesce(p$permitlinearfeet, 0)),
    permits_new_issued_n   = event_count(as.numeric(p$permitissuedate), a, b),
    permits_new_started_n  = event_count(s, a, b),
    permits_new_emerg_n    = event_count(as.numeric(p$emergencyissuedate), a, b)
  ))
}

ems_permits <- ems |>
  group_by(district_code) |>
  group_modify(build_feats) |>
  ungroup() |>
  select(-feat_start, -feat_end)

stopifnot(nrow(ems_permits) == 258774)
print(summary(select(ems_permits, starts_with("permits_"))))

write_csv(ems_permits, file.path(data_dir, "ems_2024_2025_with_permits_4h.csv"))
message("Done: wrote ", file.path(data_dir, "ems_2024_2025_with_permits_4h.csv"))