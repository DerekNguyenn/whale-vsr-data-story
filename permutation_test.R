library(tidyverse)
library(infer)

# Replace with the channel csv made by build_channel_csv.R
latest_csv <- "ais_sb_channel_2026-12-09.csv"

ais_channel <- read_csv(latest_csv, show_col_types = FALSE)

# Large commercial ships, real speeds only
ais_clean <- ais_channel |>
  filter(transceiver_class == "A",
         length > 108,
         between(vessel_type, 60, 89),
         sog < 30) |>
  mutate(
    date = as_date(base_date_time),
    year = year(date),
    # March days = outside the VSR season; August days = inside
    season = if_else(month(date) == 8, "In season", "Off season")
  )

# One row per ship per day (a "trip"), with its average speed
ais_transits <- ais_clean |>
  group_by(mmsi, date, year, season) |>
  summarise(avg_speed = mean(sog), .groups = "drop")

# Permutation test for one year:
# off-season minus in-season mean trip speed,
# compared with 1,000 shuffles of the season labels
perm_test <- function(yr) {
  transits_year <- ais_transits |>
    filter(year == yr)

  # Observed difference in mean speed
  obs_diff <- transits_year |>
    specify(response = avg_speed, explanatory = season) |>
    calculate(stat = "diff in means", order = c("Off season", "In season"))

  # Null distribution
  set.seed(232)
  null_dist <- transits_year |>
    specify(response = avg_speed, explanatory = season) |>
    hypothesize(null = "independence") |>
    generate(reps = 1000, type = "permute") |>
    calculate(stat = "diff in means", order = c("Off season", "In season"))

  p_value <- null_dist |>
    get_p_value(obs_stat = obs_diff, direction = "two-sided")

  tibble(
    year = yr,
    trips = nrow(transits_year),
    # How much faster off-season ships were, in knots
    diff_knots = round(obs_diff$stat, 1),
    # Shuffles with a gap at least as big as the real one
    shuffles_as_big = sum(abs(null_dist$stat) >= abs(obs_diff$stat)),
    # A p-value of 0 means p < 0.001 with 1,000 shuffles
    p_value = p_value$p_value
  )
}

# Run the test for every year in the data
results <- sort(unique(ais_transits$year)) |>
  map(perm_test) |>
  list_rbind()

results
