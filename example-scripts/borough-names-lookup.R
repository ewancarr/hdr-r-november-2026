# Fixing many names: a lookup table or a function
#
# The first three names are as they appear in the PM2.5 file. The last two
# are made up, to stand in for the extra problems you'd get in a bigger
# dataset. The PM2.5 values and admission rates are made up too.

library(tidyverse)

pm25 <- tibble(
  borough = c(
    "Camden",
    "City Of London",
    "Kingston Upon Thames",
    "Richmond Upon Thames",
    "Barking & Dagenham",
    "Tower Hamlet"
  ),
  pm25 = c(12.4, 14.0, 10.3, 10.6, 10.9, 12.6)
)

admit <- tibble(
  borough = c(
    "Camden",
    "City of London",
    "Kingston upon Thames",
    "Richmond upon Thames",
    "Barking and Dagenham",
    "Tower Hamlets"
  ),
  rate = c(6521, 4021, 7110, 6890, 8840, 3790)
)

# Which names don't match?
anti_join(pm25, admit, by = "borough")


# 1. Lookup table ---------------------------------------------------------

# One row per correction: the name as it appears, and the name we want.
fixes <- tribble(
  ~borough,               ~borough_fixed,
  "City Of London",       "City of London",
  "Kingston Upon Thames", "Kingston upon Thames",
  "Richmond Upon Thames", "Richmond upon Thames",
  "Barking & Dagenham",   "Barking and Dagenham",
  "Tower Hamlet",         "Tower Hamlets"
)

# With hundreds of fixes, keep them in a spreadsheet or CSV instead, e.g.
# fixes <- read_csv(here("data", "lookups", "borough_names.csv"))

# Merge the corrections in. Names with no correction get NA in borough_fixed,
# so coalesce() keeps the original name for those.
pm25_fixed <- pm25 |>
  left_join(fixes, by = "borough") |>
  mutate(borough = coalesce(borough_fixed, borough)) |>
  select(-borough_fixed)

pm25_fixed

# Check that every name now matches. If a new name turns up, this stops with
# an error, and you add a row to the lookup table.
unmatched <- anti_join(pm25_fixed, admit, by = "borough")
if (nrow(unmatched) > 0) {
  print(unmatched)
  stop("Some boroughs are missing from the lookup table")
}


# 2. Function -------------------------------------------------------------

# Write each fix once as a rule, then use it on any dataset.
fix_borough <- function(x) {
  x |>
    str_replace(" Of ", " of ") |>
    str_replace(" Upon ", " upon ") |>
    str_replace(" & ", " and ") |>
    str_replace("Hamlet$", "Hamlets")
}

pm25_fixed <- pm25 |>
  mutate(borough = fix_borough(borough))

pm25_fixed

anti_join(pm25_fixed, admit, by = "borough")
