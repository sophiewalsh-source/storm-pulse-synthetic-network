library(readr)
library(dplyr)
library(lubridate)

# Reuse objects from Phase 2 if they are not already in memory
if (!exists("event_prepared") || !exists("discharge_clean")) {
  source("R/02_prepare_event.R")
}

event <- read_csv(
  "data/event_prepared.csv",
  show_col_types = FALSE
)

event_start <- min(event$time)
event_end <- max(event$time)

# Mill Creek drainage area from the USGS station metadata
drainage_area_sqmi <- 131
sqmi_to_sqft <- 5280^2

# Estimate pre-storm baseflow from the 3-day period before rainfall
prestorm_discharge <- discharge_clean %>%
  filter(
    time >= event_start - days(3),
    time < event_start
  )

baseflow_cfs <- median(
  prestorm_discharge$discharge_cfs,
  na.rm = TRUE
)

# Define recovery as 12 continuous hours near pre-storm baseflow
recovery_threshold_cfs <- max(
  baseflow_cfs * 1.05,
  baseflow_cfs + 1
)

post_event <- discharge_clean %>%
  filter(time >= event_end) %>%
  arrange(time) %>%
  mutate(
    interval_minutes = as.numeric(
      difftime(time, lag(time), units = "mins")
    ),
    continuous_record = is.na(interval_minutes) |
      interval_minutes <= 22.5,
    below_recovery_level =
      discharge_cfs <= recovery_threshold_cfs &
      continuous_record,
    recovery_run = cumsum(!below_recovery_level)
  )

recovery_periods <- post_event %>%
  filter(below_recovery_level) %>%
  group_by(recovery_run) %>%
  summarise(
    recovery_start = min(time),
    recovery_end = max(time),
    records = n(),
    .groups = "drop"
  ) %>%
  filter(records >= 48) %>%
  arrange(recovery_start)

print(recovery_periods, n = 10, width = Inf)




recovery_end <- recovery_periods$recovery_end[1]

q_response <- discharge_clean %>%
  filter(
    time >= event_start,
    time <= recovery_end
  ) %>%
  arrange(time) %>%
  mutate(
    excess_cfs = pmax(
      discharge_cfs - baseflow_cfs,
      0
    ),
    next_time = lead(time),
    next_excess_cfs = lead(excess_cfs),
    dt_seconds = as.numeric(
      difftime(next_time, time, units = "secs")
    ),
    interval_volume_ft3 =
      ((excess_cfs + next_excess_cfs) / 2) *
      dt_seconds
  )

direct_runoff_ft3 <- sum(
  q_response$interval_volume_ft3,
  na.rm = TRUE
)

direct_runoff_depth_in <- direct_runoff_ft3 /
  (drainage_area_sqmi * sqmi_to_sqft) * 12

direct_runoff_depth_mm <- direct_runoff_depth_in * 25.4

total_precipitation_mm <- sum(
  event$precip_mm,
  na.rm = TRUE
)

runoff_coefficient <- direct_runoff_depth_mm /
  total_precipitation_mm

coefficient_summary <- tibble(
  event_start = event_start,
  event_end = event_end,
  recovery_end = recovery_end,
  baseflow_cfs = baseflow_cfs,
  direct_runoff_volume_ft3 = direct_runoff_ft3,
  direct_runoff_depth_mm = direct_runoff_depth_mm,
  total_precipitation_mm = total_precipitation_mm,
  runoff_coefficient = runoff_coefficient
)

print(coefficient_summary, width = Inf)





post_event_check <- discharge_clean %>%
  filter(
    time >= event_end,
    time <= event_end + days(60)
  )

post_event_check %>%
  summarise(
    first_time = min(time),
    last_time = max(time),
    records = n(),
    minimum_cfs = min(discharge_cfs),
    maximum_cfs = max(discharge_cfs),
    median_cfs = median(discharge_cfs)
  )





ggplot(
  post_event_check,
  aes(x = time, y = discharge_cfs)
) +
  geom_line() +
  geom_hline(
    yintercept = baseflow_cfs,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Post-Storm Discharge Recession",
    x = "Time (UTC)",
    y = "Discharge (cfs)"
  ) +
  theme_minimal()





discharge_clean %>%
  filter(
    time >= event_start - days(3),
    time <= event_end + days(14)
  ) %>%
  summarise(
    minimum_cfs = min(discharge_cfs),
    maximum_cfs = max(discharge_cfs),
    median_cfs = median(discharge_cfs)
  )




fixed_recovery_end <- event_end + days(14)

q_response_fixed <- discharge_clean %>%
  filter(
    time >= event_start,
    time <= fixed_recovery_end
  ) %>%
  arrange(time) %>%
  mutate(
    excess_cfs = pmax(
      discharge_cfs - baseflow_cfs,
      0
    ),
    next_time = lead(time),
    next_excess_cfs = lead(excess_cfs),
    dt_seconds = as.numeric(
      difftime(next_time, time, units = "secs")
    ),
    interval_volume_ft3 =
      ((excess_cfs + next_excess_cfs) / 2) *
      dt_seconds
  )

direct_runoff_ft3_fixed <- sum(
  q_response_fixed$interval_volume_ft3,
  na.rm = TRUE
)

direct_runoff_depth_mm_fixed <-
  direct_runoff_ft3_fixed /
  (drainage_area_sqmi * sqmi_to_sqft) *
  12 * 25.4

runoff_coefficient_fixed <-
  direct_runoff_depth_mm_fixed /
  total_precipitation_mm

fixed_coefficient_summary <- tibble(
  event_start = event_start,
  event_end = event_end,
  response_window_end = fixed_recovery_end,
  baseflow_cfs = baseflow_cfs,
  direct_runoff_depth_mm = direct_runoff_depth_mm_fixed,
  total_precipitation_mm = total_precipitation_mm,
  runoff_coefficient = runoff_coefficient_fixed
)

print(
  fixed_coefficient_summary,
  width = Inf
)




calculate_window_coefficient <- function(
    days_after_event
) {
  window_end <- event_end + days(days_after_event)
  
  q_window <- discharge_clean %>%
    filter(
      time >= event_start,
      time <= window_end
    ) %>%
    arrange(time) %>%
    mutate(
      excess_cfs = pmax(
        discharge_cfs - baseflow_cfs,
        0
      ),
      next_time = lead(time),
      next_excess_cfs = lead(excess_cfs),
      dt_seconds = as.numeric(
        difftime(next_time, time, units = "secs")
      ),
      interval_volume_ft3 =
        ((excess_cfs + next_excess_cfs) / 2) *
        dt_seconds
    )
  
  runoff_volume_ft3 <- sum(
    q_window$interval_volume_ft3,
    na.rm = TRUE
  )
  
  runoff_depth_mm <- runoff_volume_ft3 /
    (drainage_area_sqmi * sqmi_to_sqft) *
    12 * 25.4
  
  tibble(
    post_event_days = days_after_event,
    response_window_end = window_end,
    direct_runoff_depth_mm = runoff_depth_mm,
    runoff_coefficient =
      runoff_depth_mm / total_precipitation_mm
  )
}

sensitivity_results <- bind_rows(
  calculate_window_coefficient(7),
  calculate_window_coefficient(14),
  calculate_window_coefficient(21)
)

print(sensitivity_results, width = Inf)




runoff_coefficient <- runoff_coefficient_fixed

event_with_effective <- event_prepared %>%
  mutate(
    runoff_coefficient = runoff_coefficient,
    effective_precipitation_mm =
      runoff_coefficient * precip_mm
  )

event_with_effective %>%
  summarise(
    total_precipitation_mm = sum(precip_mm),
    total_effective_precipitation_mm =
      sum(effective_precipitation_mm),
    maximum_effective_precipitation_mm =
      max(effective_precipitation_mm),
    maximum_effective_precipitation_time =
      time[which.max(effective_precipitation_mm)],
    negative_effective_values =
      sum(effective_precipitation_mm < 0),
    effective_exceeds_precipitation =
      sum(effective_precipitation_mm > precip_mm)
  )


readr::write_csv(
  event_with_effective,
  "data/event_with_effective_precipitation.csv"
)
