library(tidyverse)

data_dir <- "data"

base <- read_csv(file.path(data_dir, "ems_2024_2025_weather_crashes_4h.csv"),
                 col_types = cols(.default = col_character()))

permits_4h <- read_csv(file.path(data_dir, "ems_2024_2025_with_permits_4h.csv"),
                       col_types = cols(.default = col_character())) |>
  select(district_code, window_start_utc, starts_with("permits_"))

pc <- read_csv(file.path(data_dir, "permits_with_closure.csv"),
               col_types = cols(.default = col_character())) |>
  transmute(district_code,
            work_start     = ymd_hms(work_start, tz = "UTC"),
            work_end       = ymd_hms(work_end,   tz = "UTC"),
            emergency      = coalesce(as.logical(emergency), FALSE),
            street_closure = as.integer(street_closure)) |>
  filter(!is.na(work_start), !is.na(work_end), work_end >= work_start)

# Active in [window_start - 4h, window_start)
count_active <- function(starts, ends, ws) {
  findInterval(as.numeric(ws), sort(as.numeric(starts)), left.open = TRUE) -
    findInterval(as.numeric(ws - hours(4)), sort(as.numeric(ends)), left.open = TRUE)
}

# Work started in [window_start - 4h, window_start)
count_started <- function(starts, ws) {
  s <- sort(as.numeric(starts))
  findInterval(as.numeric(ws), s, left.open = TRUE) -
    findInterval(as.numeric(ws - hours(4)), s, left.open = TRUE)
}

by_cd <- split(pc, pc$district_code)
empty <- pc[0, ]

closure_counts <- base |>
  distinct(district_code, window_start_utc) |>
  mutate(ws = ymd_hms(window_start_utc, tz = "UTC")) |>
  group_by(district_code) |>
  group_modify(\(g, key) {
    p  <- by_cd[[key$district_code]] %||% empty
    cl <- filter(p, street_closure == 1)
    ce <- filter(cl, emergency)
    all_active <- count_active(p$work_start, p$work_end, g$ws)
    tibble(
      window_start_utc        = g$window_start_utc,
      closures_active_n       = count_active(cl$work_start, cl$work_end, g$ws),
      closures_active_emerg_n = count_active(ce$work_start, ce$work_end, g$ws),
      closures_new_started_n  = count_started(cl$work_start, g$ws),
      closure_share           = if_else(all_active > 0, closures_active_n / all_active, 0)
    )
  }) |>
  ungroup()

ems_all <- base |>
  left_join(permits_4h,     by = c("district_code", "window_start_utc"), relationship = "one-to-one") |>
  left_join(closure_counts, by = c("district_code", "window_start_utc"), relationship = "one-to-one")

stopifnot(nrow(ems_all) == nrow(base))
summary(select(closure_counts, -district_code, -window_start_utc))

write_csv(ems_all, file.path(data_dir, "ems_2024_2025_weather_crashes_permits_closures_4h.csv"))