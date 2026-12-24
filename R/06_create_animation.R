suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(gridExtra)
  library(grid)
  library(ggspatial)
})

plot_font <- "sans"

parse_utc <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(x, tz = "UTC"))
  }
  
  as.POSIXct(
    x,
    format = "%Y-%m-%d %H:%M:%S",
    tz = "UTC"
  )
}

event_prepared <- read_csv(
  "data/event_prepared.csv",
  show_col_types = FALSE
) %>%
  mutate(time = parse_utc(time))

event_signal <- read_csv(
  "data/event_with_effective_precipitation.csv",
  show_col_types = FALSE
) %>%
  mutate(time = parse_utc(time))

pulse_frames <- read_csv(
  "outputs/pulse_frames.csv",
  show_col_types = FALSE
) %>%
  mutate(display_time = parse_utc(display_time))

rain_peak <- event_signal %>%
  slice_max(precip_mm, n = 1, with_ties = FALSE)

discharge_peak <- event_prepared %>%
  slice_max(discharge_m3s, n = 1, with_ties = FALSE)

observed_lag_hr <- as.numeric(
  difftime(
    discharge_peak$time,
    rain_peak$time,
    units = "hours"
  )
)

lag_midpoint <- rain_peak$time +
  (discharge_peak$time - rain_peak$time) / 2



network_gdb <- paste0(
  "C:/Users/sophi/OneDrive/Documents/ArcGIS/Projects/",
  "GEOG_576_Final_Map/GEOG_576_Final_Map.gdb"
)

reaches <- st_read(
  network_gdb,
  layer = "Strahler_Stream_Order_Reach",
  quiet = TRUE
)

watershed_boundary <- st_read(
  network_gdb,
  layer = "Mill_Creek_Watershed_Buffer",
  quiet = TRUE
) %>%
  st_transform(st_crs(reaches))



# Add official USGS gage point
gage_wgs84 <- st_as_sf(
  data.frame(
    longitude = -122.024154148444,
    latitude = 40.0546022213626
  ),
  coords = c("longitude", "latitude"),
  crs = 4326
)

gage_point <- st_transform(
  gage_wgs84,
  st_crs(reaches)
)

# Output folder --------------------------------------------------------

dir.create("outputs/frames", showWarnings = FALSE)

frame_times <- sort(unique(
  as.POSIXct(pulse_frames$display_time, tz = "UTC")
))

pulse_scale_max <- max(
  pulse_frames$pulse_value,
  na.rm = TRUE
)

pulse_breaks <- seq(
  0,
  pulse_scale_max,
  length.out = 5
)


# Create one frame -----------------------------------------------------

extract_legend <- function(plot_object) {
  gtable::gtable_filter(
    ggplot2::ggplotGrob(plot_object),
    "guide-box"
  )
}

make_frame <- function(frame_time, frame_number) {
  
  frame_pulse <- pulse_frames %>%
    filter(display_time == frame_time) %>%
    select(
      reach_id,
      pulse_value,
      pulse_state
    )
  
  frame_reaches <- reaches %>%
    left_join(frame_pulse, by = "reach_id")
  
  active_reaches <- frame_reaches %>%
    filter(pulse_state == "active")
  
  legend_strahler_plot <- ggplot(
    data.frame(strahler_order = 1:6),
    aes(
      x = 0,
      xend = 1,
      y = strahler_order,
      yend = strahler_order,
      linewidth = strahler_order
    )
  ) +
    geom_segment(color = "#173F5F") +
    scale_linewidth_continuous(
      range = c(0.2, 1.8),
      breaks = 1:6,
      name = "Strahler order",
      guide = guide_legend(
        nrow = 1,
        byrow = TRUE
      )
    ) +
    theme_void() +
    theme(
      legend.position = "bottom",
      legend.justification = "left",
      legend.key = element_blank(),
      legend.title = element_text(size = 7),
      legend.text = element_text(size = 6),
      legend.margin = margin(0, 0, 0, 0)
    )
  
  legend_pulse_plot <- ggplot(
    data.frame(
      x = 1:5,
      y = 1,
      pulse_value = pulse_breaks
    ),
    aes(x = x, y = y, color = pulse_value)
  ) +
    geom_point(size = 3) +
    scale_color_gradientn(
      colors = c(
        "#176B87",
        "#2A9D8F",
        "#B8B96A",
        "#F4C95D",
        "#E76F51"
      ),
      limits = c(0, pulse_scale_max),
      breaks = pulse_breaks,
      labels = formatC(
        pulse_breaks,
        format = "f",
        digits = 1
      ),
      name = "Effective precipitation (mm/hr)",
      guide = guide_colorbar(
        direction = "horizontal",
        title.position = "top",
        barwidth = unit(1.7, "in"),
        barheight = unit(0.10, "in")
      )
    ) +
    
    theme_void() +
    theme(
      legend.position = "bottom",
      legend.justification = "left",
      legend.key = element_blank(),
      legend.title = element_text(
        size = 6,
        hjust = 0,
        margin = margin(b = 1)
      ),
      legend.text = element_text(size = 6),
      legend.margin = margin(0, 0, 0, 0)
    )
  
  legend_gage_plot <- ggplot(
    data.frame(
      x = 1,
      y = 1,
      gage = "USGS gage 11381500"
    ),
    aes(x = x, y = y, shape = gage)
  ) +
    geom_point(
      size = 3,
      fill = "#F4C95D",
      color = "#173F5F"
    ) +
    scale_shape_manual(
      values = c("USGS gage 11381500" = 21),
      name = NULL
    ) +
    theme_void() +
    theme(
      legend.position = "bottom",
      legend.justification = "left",
      legend.key = element_blank(),
      legend.text = element_text(size = 6),
      legend.margin = margin(0, 0, 0, 0)
    )
  
  legend_strahler <- extract_legend(legend_strahler_plot)
  legend_pulse <- extract_legend(legend_pulse_plot)
  legend_gage <- extract_legend(legend_gage_plot)
  
  lower_legends <- gridExtra::arrangeGrob(
    legend_pulse,
    legend_gage,
    ncol = 2,
    widths = c(1.7, 1.7),
    padding = unit(0, "pt")
  )
  
  legend_stack <- gridExtra::arrangeGrob(
    legend_strahler,
    lower_legends,
    ncol = 1,
    heights = c(0.45, 0.55)
  )
  
  legend_stack_aligned <- gridExtra::arrangeGrob(
    grid::nullGrob(),
    legend_stack,
    ncol = 2,
    widths = grid::unit.c(
      grid::unit(0.18, "in"),
      grid::unit(1, "null")
    ),
    padding = grid::unit(0, "pt")
  )
  
  network_plot <- ggplot() +
    
    geom_sf(
      data = watershed_boundary,
      fill = NA,
      color = "#8FA6B3",
      linewidth = 0.35,
      alpha = 0.7,
      inherit.aes = FALSE
    ) +
    
    geom_sf(
      data = frame_reaches,
      aes(linewidth = strahler_order),
      color = "#D7E2E8"
    ) +
    
    geom_sf(
      data = active_reaches,
      aes(
        color = pulse_value,
        linewidth = strahler_order
      ),
      show.legend = TRUE
    ) +
    
    geom_sf(
      data = gage_point,
      aes(shape = "USGS gage 11381500"),
      size = 3.5,
      fill = "#F4C95D",
      color = "#173F5F",
      stroke = 1,
      inherit.aes = FALSE
    ) +
    
    ggspatial::annotation_north_arrow(
      location = "tl",
      which_north = "true",
      height = unit(0.20, "in"),
      width = unit(0.20, "in"),
      pad_x = unit(0.00, "in"),
      pad_y = unit(0.35, "in"),
      style = ggspatial::north_arrow_fancy_orienteering
    ) +
    
    ggspatial::annotation_scale(
      location = "tl",
      width_hint = 0.07,
      height = unit(0.045, "in"),
      pad_x = unit(0.38, "in"),
      pad_y = unit(0.35, "in"),
      text_cex = 0.28
    ) +
    
    scale_color_gradientn(
      colors = c(
        "#176B87",
        "#2A9D8F",
        "#B8B96A",
        "#F4C95D",
        "#E76F51"
      ),
      limits = c(0, pulse_scale_max),
      breaks = pulse_breaks,
      labels = formatC(
        pulse_breaks,
        format = "f",
        digits = 1
      ),
      oob = scales::squish,
      name = "Effective precipitation (mm/hr)",
      guide = "none"
      ) +
    
    scale_linewidth_continuous(
      range = c(0.2, 1.8),
      guide = "none"
      ) +
    
    scale_shape_manual(
      values = c("USGS gage 11381500" = 21),
      guide = "none"
    ) +
    
    labs(
      title = NULL,
      subtitle = NULL
    ) +
    
    theme_void(base_family = plot_font) +
    
    theme(
      plot.title.position = "panel",
      
      plot.title = element_text(
        face = "bold",
        size = 14,
        hjust = 0.05,
        color = "#173F5F",
        margin = margin(t = 18, b = 1)
      ),
      
      plot.subtitle = element_text(
        size = 9,
        hjust = 0.05,
        color = "#52616B",
        margin = margin(t = 0, b = 6)
      ),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "vertical",
      legend.box.just = "left",
      legend.justification = "left",
      
      legend.key = element_blank(),
      legend.key.width = unit(0.20, "in"),
      legend.key.height = unit(0.10, "in"),
      legend.spacing.x = unit(0.03, "in"),
      legend.spacing.y = unit(0.01, "in"),
      
      legend.title = element_text(size = 7),
      legend.text = element_text(size = 6),
      legend.background = element_blank()
    )
  
  network_header <- gridExtra::arrangeGrob(
    grid::textGrob(
      "Modeled Network Pulse",
      x = 0.03,
      just = "left",
      gp = grid::gpar(
        fontfamily = plot_font,
        fontface = "bold",
        fontsize = 14,
        col = "#173F5F"
      )
    ),
    grid::textGrob(
      "Length-based effective travel-time model",
      x = 0.03,
      just = "left",
      gp = grid::gpar(
        fontfamily = plot_font,
        fontsize = 9,
        col = "#52616B"
      )
    ),
    ncol = 1,
    heights = c(0.62, 0.38)
  )
  
  network_panel <- gridExtra::arrangeGrob(
    network_header,
    network_plot,
    legend_stack_aligned,
    ncol = 1,
    heights = c(0.10, 0.76, 0.14)
  )
  
  
  
  
  

    hydrograph_plot <- ggplot(
    event_prepared,
    aes(x = time, y = discharge_m3s)
  ) +
    
    geom_line(
      color = "#173F5F",
      linewidth = 0.8
    ) +
    
    geom_vline(
      xintercept = rain_peak$time,
      color = "#E76F51",
      linetype = "dashed",
      linewidth = 0.6
    ) +
    
    geom_vline(
      xintercept = frame_time,
      color = "#173F5F",
      linetype = "solid",
      linewidth = 0.6
    ) +
    
    geom_point(
      data = discharge_peak,
      aes(x = time, y = discharge_m3s),
      color = "#E76F51",
      size = 2.5,
      inherit.aes = FALSE
    ) +
    
    annotate(
      "text",
      x = discharge_peak$time,
      y = discharge_peak$discharge_m3s,
      label = paste0(
        "Peak: ",
        round(discharge_peak$discharge_m3s, 1),
        " m³/s"
      ),
      hjust = 0,
      vjust = -0.8,
      size = 3,
      color = "#173F5F"
    ) +
    
    annotate(
      "segment",
      x = rain_peak$time,
      xend = discharge_peak$time,
      y = max(event_prepared$discharge_m3s) * 0.88,
      yend = max(event_prepared$discharge_m3s) * 0.88,
      color = "#E76F51",
      linewidth = 0.6
    ) +
    
    annotate(
      "text",
      x = lag_midpoint,
      y = max(event_prepared$discharge_m3s) * 0.92,
      label = paste0(
        "Lag: ",
        round(observed_lag_hr, 1),
        " hours"
      ),
      size = 3,
      color = "#E76F51"
    ) +
    
    labs(
      title = "Observed Discharge",
      subtitle = "USGS streamgage 11381500 | Observed only",
      x = "Time (UTC)",
      y = expression("Discharge (m"^3*"/s)")
    ) +
    
    scale_x_datetime(
      date_breaks = "12 hours",
      date_labels = "%b %d\n%H:%M",
      timezone = "UTC"
    ) +
    
    theme_minimal(base_family = plot_font) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 12,
        hjust = 0.5,
        color = "#173F5F"
      ),
      plot.subtitle = element_text(
        size = 8,
        hjust = 0.5,
        color = "#52616B"
      ),
      axis.title = element_text(size = 8),
      axis.text = element_text(size = 7),
      panel.grid.minor = element_blank(),
      
      panel.border = element_rect(
        color = "#D9E2E8",
        fill = NA,
        linewidth = 0.35
      ),
      plot.margin = margin(6, 6, 6, 6))
    
  
  precipitation_plot <- ggplot(
    event_signal,
    aes(x = time, y = precip_mm)
  ) +
    
    geom_col(
      fill = "#2A9D8F",
      width = 3600 * 0.8
    ) +
    
    geom_vline(
      xintercept = frame_time,
      color = "#E76F51",
      linetype = "dashed",
      linewidth = 0.6
    ) +
    
    geom_point(
      data = rain_peak,
      aes(x = time, y = precip_mm),
      color = "#E76F51",
      size = 2.5,
      inherit.aes = FALSE
    ) +
    
    annotate(
      "text",
      x = rain_peak$time,
      y = rain_peak$precip_mm,
      label = paste0(
        "Peak: ",
        round(rain_peak$precip_mm, 2),
        " mm/hr"
      ),
      hjust = 0,
      vjust = -0.8,
      size = 3,
      color = "#173F5F"
    ) +
    
    labs(
      title = "Observed Hourly Precipitation",
      subtitle = "Red Bluff precipitation station | Hourly observations",
      x = "Time (UTC)",
      y = "Precipitation (mm/hr)"
    ) +
    
    scale_x_datetime(
      date_breaks = "12 hours",
      date_labels = "%b %d\n%H:%M",
      timezone = "UTC"
    ) +
    
    theme_minimal(base_family = plot_font) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 12,
        hjust = 0.5,
        color = "#173F5F"
      ),
      plot.subtitle = element_text(
        size = 8,
        hjust = 0.5,
        color = "#52616B"
      ),
      axis.title = element_text(size = 8),
      axis.text = element_text(size = 7),
      panel.grid.minor = element_blank(),
      
      panel.border = element_rect(
        color = "#D9E2E8",
        fill = NA,
        linewidth = 0.35
      ),
      plot.margin = margin(6, 6, 6, 6)
    )
  
  
  right_panels <- gridExtra::arrangeGrob(
    hydrograph_plot,
    precipitation_plot,
    ncol = 1,
    heights = c(1, 1.05)
  )
  
  composite_body <- gridExtra::arrangeGrob(
    network_panel,
    right_panels,
    ncol = 2,
    widths = c(2.0, 1)
  )
  
  title_grob <- grid::textGrob(
    "Storm Pulse Through a Synthetic Stream Network",
    gp = grid::gpar(
      fontfamily = "sans",
      fontface = "bold",
      fontsize = 18,
      col = "#173F5F"
    ),
    x = 0.02,
    just = "left"
  )
  
  subtitle_grob <- grid::textGrob(
    paste(
      "Mill Creek Watershed | November 20–23, 2024 |",
      format(frame_time, "%Y-%m-%d %H:%M UTC")
    ),
    gp = grid::gpar(
      fontfamily = "sans",
      fontsize = 10,
      col = "#52616B"
    ),
    x = 0.02,
    just = "left"
  )
  
  header <- gridExtra::arrangeGrob(
    title_grob,
    subtitle_grob,
    ncol = 1,
    heights = c(0.65, 0.35)
  )
  
  footer_grob <- grid::textGrob(
    "Sources: USGS streamgage 11381500; Red Bluff precipitation station.",
    x = 0.02,
    just = "left",
    gp = grid::gpar(
      fontfamily = plot_font,
      fontsize = 7.5,
      col = "#52616B"
    )
  )
  
  composite_frame <- gridExtra::arrangeGrob(
    header,
    composite_body,
    footer_grob,
    ncol = 1,
    heights = c(0.08, 0.87, 0.05)
  )
  
  
  frame_file <- file.path(
    "outputs/frames",
    sprintf("frame_%03d.png", frame_number)
  )
  
  png(
    filename = frame_file,
    width = 1400,
    height = 850,
    res = 150
  )
  
  grid::grid.draw(composite_frame)
  
  dev.off()
  
  frame_file
}

# Generate PNG frames --------------------------------------------------

frame_files <- vapply(
  seq_along(frame_times),
  function(i) {
    make_frame(
      frame_time = frame_times[i],
      frame_number = i
    )
  },
  FUN.VALUE = character(1)
)

# Save a static preview ------------------------------------------------

file.copy(
  frame_files[1],
  "outputs/composite_frame_final.png",
  overwrite = TRUE
)

# Assemble GIF ---------------------------------------------------------

gifski::gifski(
  png_files = frame_files,
  gif_file = "outputs/storm_animation.gif",
  width = 1400,
  height = 850,
  delay = 0.15,
  loop = TRUE
)

message("Animation created: outputs/storm_animation.gif")
