install.packages(c("sf", "igraph"))

library(sf)
library(dplyr)
library(igraph)
library(readr)

event <- read_csv(
  "data/event_with_effective_precipitation.csv",
  show_col_types = FALSE
)

network_gdb <- "C:/Users/sophi/OneDrive/Documents/ArcGIS/Projects/GEOG_576_Final_Map/GEOG_576_Final_Map.gdb"

dir.exists(network_gdb)

reaches <- st_read(
  network_gdb,
  layer = "Strahler_Stream_Order_Reach",
  quiet = TRUE
)

names(reaches)
st_crs(reaches)
glimpse(reaches)



reaches %>%
  st_drop_geometry() %>%
  summarise(
    reaches = n(),
    unique_reach_ids = n_distinct(reach_id),
    minimum_length_m = min(length_m, na.rm = TRUE),
    maximum_length_m = max(length_m, na.rm = TRUE),
    missing_length_m = sum(is.na(length_m)),
    zero_length_m = sum(length_m <= 0, na.rm = TRUE),
    minimum_strahler_order = min(
      strahler_order,
      na.rm = TRUE
    ),
    maximum_strahler_order = max(
      strahler_order,
      na.rm = TRUE
    )
  )


sf::st_is_longlat(reaches)



library(igraph)
library(dplyr)

network_table <- reaches %>%
  st_drop_geometry() %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m
  )

network_graph <- graph_from_data_frame(
  network_table %>%
    transmute(
      from = as.character(from_node),
      to = as.character(to_node)
    ),
  directed = TRUE
)

network_table %>%
  summarise(
    reaches = n(),
    unique_reaches = n_distinct(reach_id),
    missing_from_node = sum(is.na(from_node)),
    missing_to_node = sum(is.na(to_node)),
    self_loops = sum(from_node == to_node),
    duplicate_connections = sum(
      duplicated(paste(from_node, to_node))
    )
  )


is_dag(network_graph)



headwater_nodes <- setdiff(
  unique(network_table$from_node),
  unique(network_table$to_node)
)

outlet_nodes <- setdiff(
  unique(network_table$to_node),
  unique(network_table$from_node)
)

length(headwater_nodes)
length(outlet_nodes)

headwater_nodes
outlet_nodes



network_table <- network_table %>%
  mutate(
    from_chr = as.character(from_node),
    to_chr = as.character(to_node)
  )

node_order <- igraph::as_ids(
  igraph::topo_sort(
    network_graph,
    mode = "out"
  )
)

node_distance_m <- setNames(
  rep(0, igraph::vcount(network_graph)),
  igraph::V(network_graph)$name
)

cumulative_length_m <- numeric(
  nrow(network_table)
)

for (node in node_order) {
  outgoing_reaches <- which(
    network_table$from_chr == node
  )
  
  if (length(outgoing_reaches) == 0) {
    next
  }
  
  for (i in outgoing_reaches) {
    downstream_node <- network_table$to_chr[i]
    
    candidate_distance <- node_distance_m[node] +
      network_table$length_m[i]
    
    cumulative_length_m[i] <- candidate_distance
    
    node_distance_m[downstream_node] <- max(
      node_distance_m[downstream_node],
      candidate_distance
    )
  }
}

network_routing <- network_table %>%
  mutate(
    cumulative_length_m = cumulative_length_m
  )

outlet_node <- as.character(outlet_nodes[1])

longest_network_path_m <- node_distance_m[outlet_node]

gage_reaches <- network_routing %>%
  filter(to_chr == outlet_node)

print(
  tibble(
    outlet_node = outlet_node,
    gage_reaches = nrow(gage_reaches),
    longest_network_path_m =
      as.numeric(longest_network_path_m)
  ),
  width = Inf
)



event_for_lag <- readr::read_csv(
  "data/event_prepared.csv",
  show_col_types = FALSE
)

rain_peak_time <- event_for_lag$time[
  which.max(event_for_lag$precip_mm)
]

discharge_peak_time <- event_for_lag$time[
  which.max(event_for_lag$discharge_m3s)
]

observed_lag_hr <- as.numeric(
  difftime(
    discharge_peak_time,
    rain_peak_time,
    units = "hours"
  )
)

tibble(
  rain_peak_time = rain_peak_time,
  discharge_peak_time = discharge_peak_time,
  observed_lag_hr = observed_lag_hr
)




observed_lag_hr <- as.numeric(
  difftime(
    discharge_peak_time,
    rain_peak_time,
    units = "hours"
  )
)

longest_network_path_m <- as.numeric(
  longest_network_path_m
)


# Effective travel-time assumption:
# The coefficient is calibrated so the longest synthetic-network path
# equals the observed rainfall-peak-to-discharge-peak lag.
# This is a modeling parameter for pulse visualization.
# It is not measured physical water velocity.

travel_time_coefficient_hr_per_m <-
  observed_lag_hr / longest_network_path_m

travel_time_coefficient_hr_per_km <-
  travel_time_coefficient_hr_per_m * 1000

travel_time_coefficient_hr_per_m
travel_time_coefficient_hr_per_km



network_routing <- network_routing %>%
  mutate(
    travel_time_hr =
      travel_time_coefficient_hr_per_m * length_m,
    cumulative_travel_time_hr =
      travel_time_coefficient_hr_per_m *
      cumulative_length_m
  )




network_routing %>%
  summarise(
    reaches = n(),
    minimum_travel_time_hr = min(
      travel_time_hr,
      na.rm = TRUE
    ),
    maximum_travel_time_hr = max(
      travel_time_hr,
      na.rm = TRUE
    ),
    longest_cumulative_travel_time_hr =
      max(
        cumulative_travel_time_hr,
        na.rm = TRUE
      )
  )



exists("network_routing")
exists("event_signal")
exists("routing_attributes")


library(tidyr)

event_signal <- readr::read_csv(
  "data/event_with_effective_precipitation.csv",
  show_col_types = FALSE
)

routing_attributes <- network_routing %>%
  select(
    reach_id,
    strahler_order,
    from_node,
    to_node,
    length_m,
    travel_time_hr,
    cumulative_length_m,
    cumulative_travel_time_hr
  )

pulse_frames <- tidyr::crossing(
  display_time = event_signal$time,
  routing_attributes
) %>%
  mutate(
    source_time =
      display_time -
      cumulative_travel_time_hr * 3600,
    
    pulse_value = approx(
      x = as.numeric(event_signal$time),
      y = event_signal$effective_precipitation_mm,
      xout = as.numeric(source_time),
      rule = 1
    )$y,
    
    pulse_state = case_when(
      is.na(pulse_value) ~ "not_received",
      pulse_value > 0 ~ "active",
      TRUE ~ "muted"
    )
  )


pulse_frames %>%
  summarise(
    records = n(),
    expected_records =
      nrow(event_signal) * nrow(routing_attributes),
    minimum_cumulative_time_hr =
      min(cumulative_travel_time_hr),
    maximum_cumulative_time_hr =
      max(cumulative_travel_time_hr),
    active_pulse_records =
      sum(pulse_state == "active"),
    muted_records =
      sum(pulse_state == "muted"),
    not_received_records =
      sum(pulse_state == "not_received")
  )



readr::write_csv(
  pulse_frames,
  "outputs/pulse_frames.csv"
)



frame_time <- event_signal$time[
  which.max(
    event_signal$effective_precipitation_mm
  )
]

test_frame <- reaches %>%
  left_join(
    pulse_frames %>%
      filter(display_time == frame_time) %>%
      select(
        reach_id,
        pulse_value,
        pulse_state
      ),
    by = "reach_id"
  )



library(ggplot2)

ggplot() +
  geom_sf(
    data = test_frame,
    aes(
      color = pulse_state,
      linewidth = strahler_order
    )
  ) +
  scale_color_manual(
    values = c(
      active = "red",
      muted = "grey70",
      not_received = "grey90"
    )
  ) +
  scale_linewidth_continuous(
    range = c(0.2, 1.8)
  ) +
  labs(
    title = "Static Pulse-Routing Test",
    subtitle = paste(
      "Display time:",
      format(frame_time, "%Y-%m-%d %H:%M UTC")
    ),
    color = "Pulse state",
    linewidth = "Strahler order"
  ) +
  theme_void()