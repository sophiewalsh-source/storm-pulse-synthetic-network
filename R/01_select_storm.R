library(readr)
library(dplyr)
library(lubridate)

message("Select the precipitation file")
precip_file <- file.choose()

message("Select the first discharge file")
discharge_file_1 <- file.choose()

message("Select the second discharge file")
discharge_file_2 <- file.choose()

file.exists(c(
  precip_file,
  discharge_file_1,
  discharge_file_2
))

precip_head <- read_csv(
  precip_file,
  n_max = 10,
  show_col_types = FALSE
)

discharge_head_1 <- read_csv(
  discharge_file_1,
  n_max = 10,
  show_col_types = FALSE
)

discharge_head_2 <- read_csv(
  discharge_file_2,
  n_max = 10,
  show_col_types = FALSE
)

names(precip_head)
names(discharge_head_1)
names(discharge_head_2)





discharge_1 <- readr::read_csv(
  discharge_file_1,
  show_col_types = FALSE
) %>%
  mutate(source_file = basename(discharge_file_1))

discharge_2 <- readr::read_csv(
  discharge_file_2,
  show_col_types = FALSE
) %>%
  mutate(source_file = basename(discharge_file_2))

discharge_raw <- bind_rows(discharge_1, discharge_2)

glimpse(discharge_raw)



discharge <- discharge_raw %>%
  transmute(
    datetime = time,
    discharge_cfs = as.numeric(value),
    unit_of_measure,
    source_file
  ) %>%
  filter(
    !is.na(datetime),
    !is.na(discharge_cfs)
  ) %>%
  arrange(datetime)


discharge %>%
  count(datetime, name = "records_at_time") %>%
  filter(records_at_time > 1) %>%
  summarise(
    duplicate_timestamps = n(),
    largest_duplicate_count = max(
      records_at_time,
      na.rm = TRUE
    )
  )


discharge %>%
  group_by(source_file) %>%
  summarise(
    rows = n(),
    first_time = min(datetime),
    last_time = max(datetime),
    units = paste(
      unique(unit_of_measure),
      collapse = ", "
    ),
    .groups = "drop"
  )





coverage <- discharge %>%
  group_by(source_file) %>%
  summarise(
    rows = n(),
    first_time = min(datetime),
    last_time = max(datetime),
    units = paste(
      unique(unit_of_measure),
      collapse = ", "
    ),
    .groups = "drop"
  )

print(coverage, width = Inf)


duplicate_rows <- discharge %>%
  add_count(datetime, name = "records_at_time") %>%
  filter(records_at_time > 1) %>%
  arrange(datetime)

print(duplicate_rows, n = Inf, width = Inf)



discharge %>%
  arrange(datetime) %>%
  mutate(
    interval_minutes = as.numeric(
      difftime(datetime, lag(datetime), units = "mins")
    )
  ) %>%
  filter(!is.na(interval_minutes), interval_minutes > 0) %>%
  count(interval_minutes, sort = TRUE) %>%
  head(15)




duplicate_check <- discharge %>%
  group_by(datetime) %>%
  filter(n() > 1) %>%
  summarise(
    records = n(),
    distinct_values = n_distinct(discharge_cfs),
    distinct_units = n_distinct(unit_of_measure),
    values = paste(unique(discharge_cfs), collapse = ", "),
    .groups = "drop"
  )

print(duplicate_check, width = Inf)



discharge_clean <- discharge %>%
  arrange(datetime, source_file) %>%
  distinct(datetime, .keep_all = TRUE)

nrow(discharge) - nrow(discharge_clean)



interval_check <- discharge_clean %>%
  arrange(datetime) %>%
  mutate(
    interval_minutes = as.numeric(
      difftime(datetime, lag(datetime), units = "mins")
    )
  ) %>%
  filter(!is.na(interval_minutes))

interval_check %>%
  count(interval_minutes, sort = TRUE) %>%
  head(20)


interval_check %>%
  summarise(
    total_intervals = n(),
    fifteen_minute_intervals = sum(interval_minutes == 15),
    other_intervals = sum(interval_minutes != 15),
    largest_gap_minutes = max(interval_minutes),
    gaps_over_15_minutes = sum(interval_minutes > 15)
  )



discharge_clean <- discharge %>%
  arrange(datetime, source_file) %>%
  distinct(datetime, .keep_all = TRUE)

nrow(discharge) - nrow(discharge_clean)


gap_summary <- interval_check %>%
  summarise(
    total_intervals = n(),
    fifteen_minute_intervals = sum(interval_minutes == 15),
    other_intervals = sum(interval_minutes != 15),
    largest_gap_minutes = max(interval_minutes),
    gaps_over_15_minutes = sum(interval_minutes > 15)
  )

print(gap_summary, width = Inf)



interval_check %>%
  filter(interval_minutes > 15) %>%
  arrange(desc(interval_minutes)) %>%
  select(datetime, interval_minutes) %>%
  head(20)


precip_text <- readr::read_csv(
  precip_file,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)

names(precip_text)
glimpse(precip_text)


precip_check <- precip_text %>%
  mutate(
    datetime = lubridate::mdy_hm(valid, tz = "UTC"),
    precip_in_numeric = suppressWarnings(as.numeric(p01i))
  )



precip_check %>%
  summarise(
    rows = n(),
    first_time = min(datetime, na.rm = TRUE),
    last_time = max(datetime, na.rm = TRUE),
    invalid_timestamps = sum(is.na(datetime)),
    missing_or_non_numeric_precip = sum(is.na(precip_in_numeric)),
    explicit_M_values = sum(p01i == "M", na.rm = TRUE),
    zero_or_missing_values = sum(
      is.na(precip_in_numeric) | precip_in_numeric == 0,
      na.rm = TRUE
    ),
    positive_precip_values = sum(
      precip_in_numeric > 0,
      na.rm = TRUE
    )
  )


precip_check %>%
  arrange(datetime) %>%
  mutate(
    interval_hours = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    )
  ) %>%
  filter(!is.na(interval_hours)) %>%
  count(interval_hours, sort = TRUE) %>%
  head(20)




precip_summary <- precip_check %>%
  summarise(
    rows = n(),
    first_time = min(datetime, na.rm = TRUE),
    last_time = max(datetime, na.rm = TRUE),
    invalid_timestamps = sum(is.na(datetime)),
    missing_or_non_numeric_precip = sum(is.na(precip_in_numeric)),
    explicit_M_values = sum(p01i == "M", na.rm = TRUE),
    zero_or_missing_values = sum(
      is.na(precip_in_numeric) | precip_in_numeric == 0,
      na.rm = TRUE
    ),
    positive_precip_values = sum(
      precip_in_numeric > 0,
      na.rm = TRUE
    )
  )

print(as.data.frame(precip_summary), row.names = FALSE)



precip_text %>%
  select(valid, p01i) %>%
  slice_head(n = 10)


precip_text %>%
  filter(grepl("2024", valid)) %>%
  select(valid, p01i) %>%
  slice_head(n = 20)


sort(table(precip_text$p01i), decreasing = TRUE)[1:20]




precip_check %>%
  summarise(
    missing_M = sum(p01i == "M", na.rm = TRUE),
    trace_T = sum(p01i == "T", na.rm = TRUE),
    measured_zero = sum(precip_in_numeric == 0, na.rm = TRUE),
    positive_numeric = sum(precip_in_numeric > 0, na.rm = TRUE)
  )




precip_check %>%
  mutate(year = lubridate::year(datetime)) %>%
  count(year) %>%
  print(n = Inf)


precip_text %>%
  select(station, valid, p01i) %>%
  slice_tail(n = 20)


precip_check %>%
  filter(
    datetime >= as.POSIXct("2024-11-18 00:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2024-11-23 23:59:59", tz = "UTC")
  ) %>%
  select(datetime, p01i, precip_in_numeric) %>%
  print(n = 100)



precip_check %>%
  mutate(minute = lubridate::minute(datetime)) %>%
  count(minute, sort = TRUE)



precip_check %>%
  filter(
    datetime >= as.POSIXct("2024-11-18 00:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2024-11-23 23:59:59", tz = "UTC")
  ) %>%
  mutate(minute = lubridate::minute(datetime)) %>%
  count(minute, sort = TRUE)



precip_check %>%
  count(datetime, name = "records_at_time") %>%
  filter(records_at_time > 1) %>%
  summarise(
    duplicate_timestamps = n(),
    largest_duplicate_count = max(records_at_time)
  )




nov24_regular <- precip_check %>%
  filter(
    datetime >= as.POSIXct("2024-11-18 00:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2024-11-23 23:59:59", tz = "UTC"),
    lubridate::minute(datetime) == 54
  ) %>%
  arrange(datetime)

nov24_regular %>%
  summarise(
    records = n(),
    first_time = min(datetime),
    last_time = max(datetime),
    missing_M = sum(p01i == "M", na.rm = TRUE),
    trace_T = sum(p01i == "T", na.rm = TRUE),
    numeric_zero = sum(precip_in_numeric == 0, na.rm = TRUE),
    numeric_positive = sum(precip_in_numeric > 0, na.rm = TRUE),
    numeric_total_in = sum(precip_in_numeric, na.rm = TRUE),
    maximum_numeric_in = max(precip_in_numeric, na.rm = TRUE)
  )




nov24_regular %>%
  mutate(
    interval_hours = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    )
  ) %>%
  count(interval_hours, sort = TRUE)



precip_check %>%
  count(datetime, name = "records_at_time") %>%
  filter(records_at_time > 1) %>%
  arrange(datetime)






nov24_summary <- nov24_regular %>%
  summarise(
    records = n(),
    first_time = min(datetime),
    last_time = max(datetime),
    missing_M = sum(p01i == "M", na.rm = TRUE),
    trace_T = sum(p01i == "T", na.rm = TRUE),
    numeric_zero = sum(precip_in_numeric == 0, na.rm = TRUE),
    numeric_positive = sum(precip_in_numeric > 0, na.rm = TRUE),
    numeric_total_in = sum(precip_in_numeric, na.rm = TRUE),
    maximum_numeric_in = max(precip_in_numeric, na.rm = TRUE)
  )

print(as.data.frame(nov24_summary), row.names = FALSE)






nov24_event_check <- nov24_regular %>%
  mutate(
    precip_in_event = case_when(
      p01i == "M" ~ NA_real_,
      p01i == "T" ~ 0,
      TRUE ~ precip_in_numeric
    )
  ) %>%
  arrange(datetime)

nov24_rain <- nov24_event_check %>%
  filter(precip_in_event > 0) %>%
  mutate(
    gap_hours = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    )
  )

nov24_rain %>%
  summarise(
    first_positive_time = min(datetime),
    last_positive_time = max(datetime),
    positive_records = n(),
    total_precip_in = sum(precip_in_event),
    maximum_hourly_in = max(precip_in_event),
    largest_gap_between_positive_records = max(
      gap_hours,
      na.rm = TRUE
    )
  )



nov24_rain %>%
  filter(gap_hours >= 6) %>%
  select(datetime, gap_hours)






nov24_context <- precip_check %>%
  filter(
    datetime >= as.POSIXct("2024-11-15 00:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2024-11-27 23:59:59", tz = "UTC"),
    lubridate::minute(datetime) == 54
  ) %>%
  mutate(
    precip_in_event = case_when(
      p01i == "M" ~ NA_real_,
      p01i == "T" ~ 0,
      TRUE ~ precip_in_numeric
    )
  ) %>%
  arrange(datetime)

nov24_context_rain <- nov24_context %>%
  filter(precip_in_event > 0) %>%
  mutate(
    gap_hours = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    ),
    event_id = cumsum(
      if_else(
        is.na(gap_hours),
        TRUE,
        gap_hours >= 6
      )
    )
  )

nov24_events <- nov24_context_rain %>%
  group_by(event_id) %>%
  summarise(
    event_start = min(datetime),
    event_end = max(datetime),
    positive_records = n(),
    total_precip_in = sum(precip_in_event),
    maximum_hourly_in = max(precip_in_event),
    .groups = "drop"
  )

print(nov24_events, width = Inf)




precip_check %>%
  filter(
    datetime >= as.POSIXct("2009-02-11 00:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2009-02-18 23:59:59", tz = "UTC")
  ) %>%
  mutate(minute = lubridate::minute(datetime)) %>%
  count(minute, sort = TRUE) %>%
  head(15)



feb_context <- precip_check %>%
  filter(
    datetime >= as.POSIXct("2009-02-10 00:00:00", tz = "UTC"),
    datetime <= as.POSIXct("2009-02-25 23:59:59", tz = "UTC"),
    lubridate::minute(datetime) == 54
  ) %>%
  mutate(
    precip_in_event = case_when(
      p01i == "M" ~ NA_real_,
      p01i == "T" ~ 0,
      TRUE ~ precip_in_numeric
    )
  ) %>%
  arrange(datetime)



feb_context %>%
  summarise(
    records = n(),
    first_time = min(datetime),
    last_time = max(datetime),
    missing_M = sum(p01i == "M", na.rm = TRUE),
    trace_T = sum(p01i == "T", na.rm = TRUE),
    numeric_zero = sum(precip_in_numeric == 0, na.rm = TRUE),
    numeric_positive = sum(precip_in_numeric > 0, na.rm = TRUE)
  )



feb_rain <- feb_context %>%
  filter(precip_in_event > 0) %>%
  mutate(
    gap_hours = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    ),
    event_id = cumsum(
      if_else(
        is.na(gap_hours),
        TRUE,
        gap_hours >= 6
      )
    )
  )

feb_events <- feb_rain %>%
  group_by(event_id) %>%
  summarise(
    event_start = min(datetime),
    event_end = max(datetime),
    positive_records = n(),
    total_precip_in = sum(precip_in_event),
    maximum_hourly_in = max(precip_in_event),
    .groups = "drop"
  )

print(feb_events, width = Inf)




nov_candidate <- nov24_context %>%
  filter(
    datetime >= as.POSIXct("2024-11-20 10:54:00", tz = "UTC"),
    datetime <= as.POSIXct("2024-11-23 06:54:00", tz = "UTC")
  )

feb_candidate <- feb_context %>%
  filter(
    datetime >= as.POSIXct("2009-02-14 19:54:00", tz = "UTC"),
    datetime <= as.POSIXct("2009-02-16 22:54:00", tz = "UTC")
  )

candidate_comparison <- bind_rows(
  nov_candidate %>%
    summarise(
      candidate = "November 20, 2024",
      first_time = min(datetime),
      last_time = max(datetime),
      observed_records = n(),
      expected_records = as.integer(
        difftime(max(datetime), min(datetime), units = "hours")
      ) + 1,
      missing_M = sum(p01i == "M", na.rm = TRUE),
      trace_T = sum(p01i == "T", na.rm = TRUE),
      total_precip_in = sum(precip_in_event, na.rm = TRUE),
      maximum_hourly_in = max(precip_in_event, na.rm = TRUE)
    ),
  feb_candidate %>%
    summarise(
      candidate = "February 14, 2009",
      first_time = min(datetime),
      last_time = max(datetime),
      observed_records = n(),
      expected_records = as.integer(
        difftime(max(datetime), min(datetime), units = "hours")
      ) + 1,
      missing_M = sum(p01i == "M", na.rm = TRUE),
      trace_T = sum(p01i == "T", na.rm = TRUE),
      total_precip_in = sum(precip_in_event, na.rm = TRUE),
      maximum_hourly_in = max(precip_in_event, na.rm = TRUE)
    )
)

print(candidate_comparison, width = Inf)




candidate_dates <- c(
  "2004-12-26",
  "2014-02-27",
  "2023-02-10"
)

for (candidate_date in candidate_dates) {
  start_time <- as.POSIXct(
    paste(candidate_date, "00:00:00"),
    tz = "UTC"
  ) - lubridate::days(7)
  
  end_time <- as.POSIXct(
    paste(candidate_date, "23:59:59"),
    tz = "UTC"
  ) + lubridate::days(7)
  
  minute_counts <- precip_check %>%
    filter(
      datetime >= start_time,
      datetime <= end_time
    ) %>%
    mutate(minute = lubridate::minute(datetime)) %>%
    count(minute, sort = TRUE) %>%
    head(5)
  
  print(candidate_date)
  print(minute_counts)
}





summarize_candidate_events <- function(
    center_date,
    candidate_label
) {
  center_time <- as.POSIXct(
    paste(center_date, "12:00:00"),
    tz = "UTC"
  )
  
  context <- precip_check %>%
    filter(
      datetime >= center_time - lubridate::days(7),
      datetime <= center_time + lubridate::days(7),
      lubridate::minute(datetime) == 54
    ) %>%
    mutate(
      precip_in_event = case_when(
        p01i == "M" ~ NA_real_,
        p01i == "T" ~ 0,
        TRUE ~ precip_in_numeric
      )
    ) %>%
    arrange(datetime)
  
  rain <- context %>%
    filter(precip_in_event > 0) %>%
    mutate(
      gap_hours = as.numeric(
        difftime(datetime, lag(datetime), units = "hours")
      ),
      event_id = cumsum(
        if_else(
          is.na(gap_hours),
          TRUE,
          gap_hours >= 6
        )
      )
    )
  
  rain %>%
    group_by(event_id) %>%
    summarise(
      candidate = candidate_label,
      event_start = min(datetime),
      event_end = max(datetime),
      positive_records = n(),
      total_precip_in = sum(precip_in_event),
      maximum_hourly_in = max(precip_in_event),
      .groups = "drop"
    )
}

remaining_events <- bind_rows(
  summarize_candidate_events(
    "2004-12-26",
    "December 26, 2004"
  ),
  summarize_candidate_events(
    "2014-02-27",
    "February 27, 2014"
  ),
  summarize_candidate_events(
    "2023-02-10",
    "February 10, 2023"
  )
)

print(remaining_events, width = Inf)



precip_regular <- precip_check %>%
  mutate(
    year = lubridate::year(datetime),
    minute = lubridate::minute(datetime)
  )





regular_minute_by_year <- precip_regular %>%
  count(year, minute, sort = TRUE) %>%
  group_by(year) %>%
  slice_max(
    order_by = n,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(year, regular_minute = minute)

print(regular_minute_by_year, n = 100)





precip_regular <- precip_regular %>%
  left_join(regular_minute_by_year, by = "year") %>%
  filter(
    minute == regular_minute,
    datetime >= min(discharge_clean$datetime),
    datetime <= max(discharge_clean$datetime)
  ) %>%
  mutate(
    precip_in_event = case_when(
      p01i == "M" ~ NA_real_,
      p01i == "T" ~ 0,
      TRUE ~ precip_in_numeric
    )
  ) %>%
  arrange(datetime)



all_rain_records <- precip_regular %>%
  filter(precip_in_event > 0) %>%
  mutate(
    gap_hours = as.numeric(
      difftime(datetime, lag(datetime), units = "hours")
    ),
    event_id = cumsum(
      if_else(
        is.na(gap_hours),
        TRUE,
        gap_hours >= 6
      )
    )
  )

all_events <- all_rain_records %>%
  group_by(event_id) %>%
  summarise(
    event_start = min(datetime),
    event_end = max(datetime),
    positive_records = n(),
    total_precip_in = sum(precip_in_event),
    maximum_hourly_in = max(precip_in_event),
    .groups = "drop"
  ) %>%
  arrange(desc(total_precip_in))

print(all_events, n = 20, width = Inf)




selected_event <- precip_regular %>%
  filter(
    datetime >= as.POSIXct(
      "2024-11-20 10:54:00",
      tz = "UTC"
    ),
    datetime <= as.POSIXct(
      "2024-11-23 06:54:00",
      tz = "UTC"
    )
  ) %>%
  transmute(
    time = datetime,
    precip_in = precip_in_event,
    precip_mm = precip_in_event * 25.4,
    precip_flag = case_when(
      p01i == "T" ~ "trace_treated_as_zero",
      TRUE ~ "numeric_or_zero"
    )
  )

readr::write_csv(
  selected_event,
  "data/event.csv"
)





event <- readr::read_csv(
  "data/event.csv",
  show_col_types = FALSE
)

names(event)
dplyr::glimpse(event)




event %>%
  summarise(
    records = n(),
    first_time = min(time),
    last_time = max(time),
    total_precip_mm = sum(precip_mm),
    maximum_hourly_mm = max(precip_mm),
    maximum_hour_time = time[which.max(precip_mm)],
    missing_precip_mm = sum(is.na(precip_mm))
  )



event_summary <- event %>%
  summarise(
    records = n(),
    first_time = min(time),
    last_time = max(time),
    total_precip_mm = sum(precip_mm),
    maximum_hourly_mm = max(precip_mm),
    maximum_hour_time = time[which.max(precip_mm)],
    missing_precip_mm = sum(is.na(precip_mm))
  )

print(as.data.frame(event_summary), row.names = FALSE)