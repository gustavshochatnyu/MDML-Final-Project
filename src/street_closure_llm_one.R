library(tidyverse)
library(lubridate)


# ---- 1. Read data ----
permits <- read_csv("data/permits_2024_2025_clean.csv",
                    trim_ws = FALSE, show_col_types = FALSE)

# Make sure work dates are datetimes
permits <- permits %>%
  mutate(across(c(work_start, work_end),
                ~ if (is.character(.x)) ymd_hms(.x) else .x))

message("Starting permits: ", nrow(permits))

# ---- 2. Drop rows ----
n0 <- nrow(permits)
permits_use <- permits %>%
  filter(!is.na(district_code))
message("Dropped (no district): ", n0 - nrow(permits_use))

n1 <- nrow(permits_use)
permits_use <- permits_use %>%
  filter(is.na(permitstatusshortdesc) | permitstatusshortdesc != "VOIDED AFTER ISSUE")
message("Dropped (voided): ", n1 - nrow(permits_use))

n2 <- nrow(permits_use)
permits_use <- permits_use %>%
  filter(work_end >= ymd_hms("2024-01-01 00:00:00"),
         work_start < ymd_hms("2026-01-01 00:00:00"))
message("Dropped (not active in 2024-2025): ", n2 - nrow(permits_use))

message("Remaining permits: ", nrow(permits_use))

# ---- 3. Flags and text cleanup ----
permits_use <- permits_use %>%
  mutate(
    scara_fee = str_detect(str_to_lower(coalesce(permit_text, "")),
                           "filing fee for scara"),
    emergency = !is.na(emergencyissuedate),
    # Lowercase and trim spaces so near-duplicate comments merge
    across(c(permitpurposecomments, permitlocationcomments),
           ~ str_squish(str_to_lower(.x)))
  )

message("SCARA filing fees (labeled 0, no LLM needed): ", sum(permits_use$scara_fee))

permits_use <- permits_use %>%
  filter(!permitstatusshortdesc %in% c("FEE REVIEW", "PERMIT HELD FOR EXTERNAL REVIEW"))

# ---- 4. Unique combinations to label ----
closure_cols <- c("permitseriesshortdesc", "permittypedesc", "permitlinearfeet",
                  "permittotalsqfeet", "permitestimatednumberofcuts",
                  "equipmenttypedesc", "permitpurposecomments",
                  "permitlocationcomments", "pavementshortdesc",
                  "sidewalkshortdesc", "permitteecat", "emergency")

combos <- permits_use %>%
  filter(!scara_fee) %>%
  count(across(all_of(closure_cols)), name = "n_permits") %>%
  arrange(desc(n_permits)) %>%
  mutate(combo_id = row_number(), .before = 1)

message("Unique combinations to label: ", nrow(combos))

# How concentrated is it? (share of permits covered by the top N combinations)
combos %>%
  mutate(cum_pct = cumsum(n_permits) / sum(n_permits) * 100) %>%
  filter(combo_id %in% c(100, 1000, 10000, 50000, 100000)) %>%
  select(combo_id, cum_pct)

