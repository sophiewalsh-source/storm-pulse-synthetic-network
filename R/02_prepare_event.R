library(readr)
library(dplyr)
library(lubridate)

# Load the selected precipitation event
event <- read_csv(
  "data/event.csv",
  show_col_types = FALSE
)

# Locate the two continuous discharge files
message("Select the first discharge file")
discharge_file_1 <- file.choose()

message("Select the second discharge file")
discharge_file_2 <- file.choose()

# Read both discharge files
discharge_1 <- read_csv(
  discharge_file_1,
  show_col_types = FALSE
) %>%
  mutate(source_file = basename(discharge_file_1))

discharge_2 <- read_csv(
  discharge_file_2,
  show_col_types = FALSE
) %>%
  mutate(source_file = basename(discharge_file_2))

discharge_raw <- bind_rows(
  discharge_1,
  discharge_2
)

# Clean the combined discharge record
discharge_clean <- discharge_raw %>%
  transmute(
    time = time,
    discharge_cfs = as.numeric(value),
    unit_of_measure,
    source_file
  ) %>%
  filter(
    !is.na(time),
    !is.na(discharge_cfs)
  ) %>%
  arrange(time) %>%
  distinct(time, .keep_all = TRUE)





names(event)
glimpse(event)

discharge_clean %>%
  summarise(
    records = n(),
    first_time = min(time),
    last_time = max(time),
    units = paste(unique(unit_of_measure), collapse = ", "),
    duplicate_free = n_distinct(time) == n()
  )





# Create an hourly discharge series from the 15-minute observations
discharge_hourly <- discharge_clean %>%
  mutate(
    hour = floor_date(time, unit = "hour")
  ) %>%
  group_by(hour) %>%
  summarise(
    discharge_cfs = mean(discharge_cfs, na.rm = TRUE),
    discharge_records = n(),
    .groups = "drop"
  )

# Match hourly discharge to the precipitation event
event_prepared <- event %>%
  mutate(
    hour = floor_date(time, unit = "hour")
  ) %>%
  left_join(
    discharge_hourly,
    by = "hour"
  ) %>%
  transmute(
    time,
    precip_in,
    precip_mm,
    precip_flag,
    discharge_cfs,
    discharge_m3s = discharge_cfs * 0.0283168466,
    discharge_records
  )



event_prepared %>%
  summarise(
    records = n(),
    first_time = min(time),
    last_time = max(time),
    missing_discharge = sum(is.na(discharge_m3s)),
    minimum_discharge_m3s = min(discharge_m3s, na.rm = TRUE),
    maximum_discharge_m3s = max(discharge_m3s, na.rm = TRUE),
    minimum_records_per_hour = min(discharge_records, na.rm = TRUE),
    maximum_records_per_hour = max(discharge_records, na.rm = TRUE)
  )




event_prepared %>%
  filter(
    is.na(discharge_m3s) |
      discharge_records < 4
  )



readr::write_csv(
  event_prepared,
  "data/event_prepared.csv"
)

names(event_prepared)
dplyr::glimpse(event_prepared)




event_prepared_summary <- event_prepared %>%
  summarise(
    records = n(),
    first_time = min(time),
    last_time = max(time),
    missing_precip = sum(is.na(precip_mm)),
    missing_discharge = sum(is.na(discharge_m3s)),
    minimum_discharge_m3s = min(discharge_m3s),
    maximum_discharge_m3s = max(discharge_m3s),
    minimum_records_per_hour = min(discharge_records),
    maximum_records_per_hour = max(discharge_records)
  )

print(as.data.frame(event_prepared_summary), row.names = FALSE)




library(ggplot2)

ggplot(
  event_prepared,
  aes(x = time, y = discharge_m3s)
) +
  geom_line() +
  labs(
    title = "Observed Discharge During Selected Storm",
    x = "Time (UTC)",
    y = "Discharge (m³/s)"
  ) +
  theme_minimal()





ggplot(
  event_prepared,
  aes(x = time, y = precip_mm)
) +
  geom_col(width = 3600 * 0.8) +
  labs(
    title = "Hourly Precipitation During Selected Storm",
    x = "Time (UTC)",
    y = "Precipitation (mm)"
  ) +
  theme_minimal()




event_start <- min(event_prepared$time)
event_end <- max(event_prepared$time)

discharge_context <- discharge_clean %>%
  filter(
    time >= event_start - lubridate::days(3),
    time <= event_end + lubridate::days(3)
  ) %>%
  arrange(time)

discharge_context %>%
  summarise(
    first_time = min(time),
    last_time = max(time),
    records = n(),
    minimum_cfs = min(discharge_cfs),
    maximum_cfs = max(discharge_cfs)
  )



discharge_context %>%
  mutate(
    interval_minutes = as.numeric(
      difftime(time, lag(time), units = "mins")
    )
  ) %>%
  filter(!is.na(interval_minutes)) %>%
  count(interval_minutes, sort = TRUE) %>%
  head(10)