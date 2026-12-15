library(tidyverse)

permits <- read_csv("data/permits_2024_2025_clean.csv",
                    trim_ws = FALSE, col_types = cols(.default = col_character()))

desc_cols <- c("permitseriesshortdesc", "permittypedesc", "applicationtypeshortdesc",
               "equipmenttypedesc", "pavementshortdesc", "sidewalkshortdesc",
               "permitpurposecomments", "permitlocationcomments")

# How many distinct values each column has, and how often it's blank
tibble(
  column   = desc_cols,
  distinct = map_int(desc_cols, \(c) n_distinct(permits[[c]], na.rm = TRUE)),
  pct_blank = map_dbl(desc_cols, \(c) round(100 * mean(is.na(permits[[c]])), 1))
)

# The category columns in full
count(permits, permitseriesshortdesc, sort = TRUE) |> print(n = Inf)
count(permits, permittypedesc, sort = TRUE) |> print(n = Inf)
count(permits, pavementshortdesc, sort = TRUE) |> print(n = Inf)

# Most common free-text entries, and a random sample
count(permits, permitpurposecomments, sort = TRUE) |> print(n = 40)
permits |> filter(!is.na(permitpurposecomments)) |>
  slice_sample(n = 25) |> pull(permitpurposecomments)

# Every unique combination of type + text, with how many permits share it.
# This is what an LLM would actually need to label.
desc_combos <- permits |>
  count(permitseriesshortdesc, permittypedesc, pavementshortdesc,
        sidewalkshortdesc, permitpurposecomments, sort = TRUE)
nrow(desc_combos)
write_csv(desc_combos, "data/permit_description_combos.csv")

# ------------------------------------------------------------
# Permittee name: what values are there?
# ------------------------------------------------------------

# Find the exact column name (spelling varies between downloads)
str_subset(names(permits), "name")
name_col <- "permitteename"   # change this if the line above shows a different name

# How many distinct names, and how often it's blank
tibble(
  distinct  = n_distinct(permits[[name_col]], na.rm = TRUE),
  pct_blank = round(100 * mean(is.na(permits[[name_col]])), 1)
)

# Every name with its permit count, most common first
permittees <- permits |>
  count(.data[[name_col]], name = "n_permits", sort = TRUE) |>
  mutate(pct = round(100 * n_permits / sum(n_permits), 2),
         cum_pct = cumsum(pct))

print(permittees, n = 50)   # top 50 names

# How concentrated is it? Share of all permits held by the top N names
tibble(
  top_n   = c(10, 25, 50, 100),
  cum_pct = map_dbl(top_n, \(n) permittees$cum_pct[min(n, nrow(permittees))])
)

# Random sample of rarer names (beyond the top 100), to see what the long tail looks like
permittees |> slice(-(1:100)) |> slice_sample(n = 25) |> pull(1)

# Same name written different ways? Clean it and see how many collapse
permittees_clean <- permits |>
  mutate(name_clean = .data[[name_col]] |>
           str_to_upper() |>
           str_remove_all("[[:punct:]]") |>
           str_remove_all("\\b(INC|LLC|CORP|CORPORATION|CO|COMPANY|LTD)\\b") |>
           str_squish() |>
           na_if("")) |>
  count(name_clean, name = "n_permits", sort = TRUE)

nrow(permittees_clean)   # distinct names after cleanup

# Full list to browse in Excel
#write_csv(permittees, "data/permittee_names.csv")

# ------------------------------------------------------------
# Permittee categories
# ------------------------------------------------------------

permittee_cats <- read_csv("data/permittee_names_classification.csv",
                           trim_ws = FALSE, show_col_types = FALSE) %>%
  select(permitteename, permitteecat = category)

# Join and place permitteecat right after permitteename
n_before <- nrow(permits)

permits <- permits %>%
  left_join(permittee_cats, by = "permitteename") %>%
  relocate(permitteecat, .after = permitteename)

# Checks
stopifnot(nrow(permits) == n_before)   # join didn't duplicate rows

permits %>%
  filter(is.na(permitteecat), !is.na(permitteename)) %>%
  count(permitteename, sort = TRUE)    # any names that didn't match

count(permits, permitteecat, sort = TRUE)

write_csv(permits, "data/permits_2024_2025_clean.csv")

closure_cols <- c("permitseriesshortdesc", "permittypedesc", "permitlinearfeet",
                  "permittotalsqfeet", "permitestimatednumberofcuts",
                  "equipmenttypedesc", "permitpurposecomments",
                  "permitlocationcomments", "pavementshortdesc",
                  "sidewalkshortdesc", "permitteecat")

permits %>%
  filter(!str_detect(str_to_lower(coalesce(permit_text, "")), "filing fee for scara")) %>%
  distinct(across(all_of(closure_cols))) %>%
  nrow()
