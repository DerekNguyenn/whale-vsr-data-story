library(tidyverse)

# Replace "raw" with directory of daily AIS files
files <- list.files("raw", pattern = "^AIS_.*\\.csv$", full.names = TRUE)

# Read each day and keep only the box around the Santa Barbara Channel
ais_box <- files |>
  map(\(f) read_csv(f, show_col_types = FALSE) |>
        filter(between(LON, -120.40, -119.55), between(LAT, 33.9, 34.5))) |>
  list_rbind()

ais_channel <- ais_box |>
  # Keep only the relevant columns, renamed to snake_case for consistency
  select(mmsi = MMSI, base_date_time = BaseDateTime, lat = LAT,
         lon = LON, sog = SOG, vessel_type = VesselType,
         length = Length, transceiver_class = TransceiverClass) |>
  # The lanes run diagonally, so the box still includes ships outside
  # them. lane_lat is the latitude of the lane centerline at each
  # position's longitude, traced from the Whale Atlas map.
  mutate(lane_lat = 34.056 - 0.2232 * (lon + 119.265)) |>
  # Keeping positions within 0.05 degrees of the centerline (about
  # 3 nautical miles) keeps only the lanes
  filter(abs(lat - lane_lat) < 0.05)

# Outputs are date-stamped for archival purposes
out_file <- paste0("ais_sb_channel_", Sys.Date(), ".csv")
write_csv(ais_channel, out_file)