
# ============================================================
# SDSU GEOG 576 | FINAL PROJECT
#
# VAN DUZEN RIVER WATERSHED
# JANUARY 2016 INDIVIDUAL PRECIPITATION PULSE
#
# SELECTED WINDOW:
# January 17, 2016, 09:00 UTC
# through
# January 18, 2016, 22:00 UTC
#
# One rainfall pulse and corresponding river response.
# NOT the complete multi-day storm.
#
# OUTPUT:
# 17 x 11 inch JPEG, 300 DPI
# Half-inch print margins
#
# INPUTS:
# Bridgeville hourly precipitation
# USGS 11478500 hourly discharge
#
# No interpolation or gap-filling.
# ============================================================


# ------------------------------------------------------------
# 1. REQUIRED PACKAGES
# ------------------------------------------------------------

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)
library(grid)


# ------------------------------------------------------------
# 2. REPOSITORY FILE LOCATIONS
# ------------------------------------------------------------

folder <- getwd()

stopifnot(dir.exists("data"))
stopifnot(dir.exists("figures"))

precip_file <- file.path(
  "data",
  "Bridgeville_Hourly_Precipitation_With_UTC.csv"
)

discharge_file <- file.path(
  "data",
  "VanDuzen_USGS11478500_Hourly_discharge_cfs_1996_thru_2026.csv"
)

output_file <- file.path(
  "figures",
  "VanDuzen_January_2016_Individual_Precipitation_Pulse.jpg"
)

if (!file.exists(precip_file)) {
  stop("Bridgeville precipitation CSV not found.")
}

if (!file.exists(discharge_file)) {
  stop("USGS hourly discharge CSV not found.")
}


# ------------------------------------------------------------
# 3. SELECTED EVENT WINDOW
# ------------------------------------------------------------

start_utc <- as.POSIXct(
  "2016-01-17 09:00:00",
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

end_utc <- as.POSIXct(
  "2016-01-18 22:00:00",
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

event_hours <- seq(
  start_utc,
  end_utc,
  by = "hour"
)

elapsed_hours <- as.numeric(
  difftime(
    event_hours,
    start_utc,
    units = "hours"
  )
)

last_hour <- max(elapsed_hours)

stopifnot(
  last_hour == 37,
  length(event_hours) == 38L
)


# ------------------------------------------------------------
# 4. FIGURE COLORS
# ------------------------------------------------------------

dark_blue <- "#193C59"

discharge_blue <- "#285C86"

precip_blue <- "#7CAACB"

muted_text <- "#687989"

grid_color <- "#E3EAF0"

date_divider <- "#C9D5DF"


# ------------------------------------------------------------
# 5. READ ORIGINAL CSV FILES
# ------------------------------------------------------------

b <- read.csv(
  precip_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

q <- read.csv(
  discharge_file,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

required_b <- c(
  "Date_Time_UTC",
  "Hourly_Precipitation_Inches",
  "Precipitation_QC"
)

required_q <- c(
  "time",
  "value"
)

if (!all(required_b %in% names(b))) {
  stop("Unexpected Bridgeville CSV columns.")
}

if (!all(required_q %in% names(q))) {
  stop("Unexpected USGS CSV columns.")
}


# ------------------------------------------------------------
# 6. BRIDGEVILLE PRECIPITATION
# ------------------------------------------------------------

b$UTC <- as.POSIXct(
  b$Date_Time_UTC,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

b$Rain <- suppressWarnings(
  as.numeric(b$Hourly_Precipitation_Inches)
)

# Use quality-controlled observations only.

b$Rain[
  is.na(b$Precipitation_QC) |
    trimws(as.character(b$Precipitation_QC)) != "Valid"
] <- NA_real_

b$Rain[
  !is.finite(b$Rain) | b$Rain < 0
] <- NA_real_

# Limit to the relevant dates.

b <- b[
  !is.na(b$UTC) &
    b$UTC >= start_utc &
    b$UTC <= end_utc,
  ,
  drop = FALSE
]

if (anyDuplicated(b$UTC)) {
  stop("Duplicate Bridgeville event timestamps.")
}


# ------------------------------------------------------------
# 7. USGS HOURLY DISCHARGE
# ------------------------------------------------------------

q_time <- as.character(q$time)

q$UTC <- as.POSIXct(
  substr(q_time, 1, 19),
  format = "%Y-%m-%dT%H:%M:%S",
  tz = "UTC"
)

q$Q <- suppressWarnings(
  as.numeric(q$value)
)

q$Q[
  !is.finite(q$Q) | q$Q < 0
] <- NA_real_

q <- q[
  !is.na(q$UTC) &
    q$UTC >= start_utc &
    q$UTC <= end_utc,
  ,
  drop = FALSE
]

if (anyDuplicated(q$UTC)) {
  stop("Duplicate USGS event timestamps.")
}


# ------------------------------------------------------------
# 8. ALIGN BOTH SERIES TO THE SAME 38 HOURS
# ------------------------------------------------------------

# Missing measurements remain NA.
# Nothing is interpolated or replaced with zero.

event_data <- data.frame(
  UTC = event_hours,
  Hour = elapsed_hours,
  Rain = b$Rain[
    match(event_hours, b$UTC)
  ],
  Q = q$Q[
    match(event_hours, q$UTC)
  ]
)

missing_rain <- sum(is.na(event_data$Rain))
missing_q <- sum(is.na(event_data$Q))

cat("\nDATA COMPLETENESS\n")

cat(
  "Hourly observations expected:",
  nrow(event_data),
  "\n"
)

cat(
  "Missing precipitation hours:",
  missing_rain,
  "\n"
)

cat(
  "Missing discharge hours:",
  missing_q,
  "\n"
)

if (!any(is.finite(event_data$Rain))) {
  stop("No valid precipitation in selected window.")
}

if (!any(is.finite(event_data$Q))) {
  stop("No valid discharge in selected window.")
}


# ------------------------------------------------------------
# 9. EVENT STATISTICS
# ------------------------------------------------------------

# These calculations use observed hourly values.

observed_rain_in <- sum(
  event_data$Rain,
  na.rm = TRUE
)

peak_rain_index <- which.max(
  event_data$Rain
)

peak_q_index <- which.max(
  event_data$Q
)

peak_rain <- event_data$Rain[peak_rain_index]
peak_rain_hour <- event_data$Hour[peak_rain_index]
peak_rain_time <- event_data$UTC[peak_rain_index]

peak_q <- event_data$Q[peak_q_index]
peak_q_hour <- event_data$Hour[peak_q_index]
peak_q_time <- event_data$UTC[peak_q_index]

lag_hours <- (
  peak_q_hour - peak_rain_hour
)

cat("\n")
cat("==========================================\n")
cat("JANUARY 2016 PRECIPITATION PULSE\n")
cat("==========================================\n")

cat(
  "\nWindow:",
  format(start_utc, "%Y-%m-%d %H:%M", tz = "UTC"),
  "through",
  format(end_utc, "%Y-%m-%d %H:%M", tz = "UTC"),
  "UTC\n"
)

cat(
  "\nObserved rainfall:",
  sprintf("%.2f", observed_rain_in),
  "inches\n"
)

cat(
  "Maximum hourly rainfall:",
  sprintf("%.2f", peak_rain),
  "inches/hour\n"
)

cat(
  "Rainfall peak:",
  format(
    peak_rain_time,
    "%Y-%m-%d %H:%M UTC",
    tz = "UTC"
  ),
  "\n"
)

cat(
  "Maximum discharge:",
  format(peak_q, big.mark = ","),
  "cfs\n"
)

cat(
  "Discharge peak:",
  format(
    peak_q_time,
    "%Y-%m-%d %H:%M UTC",
    tz = "UTC"
  ),
  "\n"
)

cat(
  "Peak-to-peak lag:",
  lag_hours,
  "hours\n"
)


# ------------------------------------------------------------
# 10. DISCHARGE SEGMENTS
# ------------------------------------------------------------

# Build segments ONLY between adjacent hourly
# observations when both discharge values exist.
#
# Do not draw solid lines across missing hours.

left <- seq_len(
  nrow(event_data) - 1L
)

right <- left + 1L

valid_pairs <- (
  is.finite(event_data$Q[left]) &
    is.finite(event_data$Q[right])
)

q_segments <- data.frame(
  x = event_data$Hour[left[valid_pairs]],
  xend = event_data$Hour[right[valid_pairs]],
  y = event_data$Q[left[valid_pairs]],
  yend = event_data$Q[right[valid_pairs]]
)


# ------------------------------------------------------------
# 11. INVERTED PRECIPITATION
# ------------------------------------------------------------

# Rainfall descends from zero, matching the
# presentation style of the earlier hydrographs.

precip_data <- event_data[
  is.finite(event_data$Rain) &
    event_data$Rain > 0,
  ,
  drop = FALSE
]

precip_data$PlotRain <- -precip_data$Rain

precip_axis_max <- max(
  0.2,
  ceiling(max(precip_data$Rain) * 10) / 10
)


# ------------------------------------------------------------
# 12. SHARED GRAPH SETTINGS
# ------------------------------------------------------------

# The January 18 UTC midnight boundary is
# 15 hours after the start of the plotted event.

midnight_boundary <- 15

hour_breaks <- seq(
  0,
  36,
  by = 3
)

common_theme <- theme_minimal(
  base_size = 12,
  base_family = "sans"
) +
  
  theme(
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_line(
      color = grid_color,
      linewidth = 0.30
    ),
    
    panel.grid.major.y = element_line(
      color = grid_color,
      linewidth = 0.40
    ),
    
    axis.title = element_text(
      color = dark_blue,
      size = 12,
      face = "bold"
    ),
    
    axis.text = element_text(
      color = "#526779",
      size = 10
    ),
    
    plot.margin = margin(
      t = 8,
      r = 18,
      b = 5,
      l = 12
    )
    
  )


# ------------------------------------------------------------
# 13. DISCHARGE HYDROGRAPH
# ------------------------------------------------------------

q_plot <- ggplot() +
  
  # Midnight date divider.
  
  geom_vline(
    xintercept = midnight_boundary,
    color = date_divider,
    linewidth = 0.65
  ) +
  
  # Observed hourly discharge trace.
  
  geom_segment(
    data = q_segments,
    aes(
      x = x,
      xend = xend,
      y = y,
      yend = yend
    ),
    color = discharge_blue,
    linewidth = 1.1,
    lineend = "round"
  ) +
  
  # Peak discharge marker.
  
  geom_point(
    data = event_data[peak_q_index, ],
    aes(
      x = Hour,
      y = Q
    ),
    shape = 21,
    size = 3.7,
    fill = "white",
    color = discharge_blue,
    stroke = 1.2
  ) +
  
  annotate(
    "label",
    x = peak_q_hour + 2.3,
    y = peak_q,
    label = paste0(
      format(peak_q, big.mark = ","),
      " cfs"
    ),
    label.size = 0,
    fill = "white",
    color = dark_blue,
    fontface = "bold",
    size = 4.2
  ) +
  
  scale_x_continuous(
    limits = c(0, last_hour),
    breaks = hour_breaks,
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(
      0,
      max(38000, peak_q * 1.15)
    ),
    labels = function(x) {
      format(
        x,
        big.mark = ",",
        scientific = FALSE,
        trim = TRUE
      )
    },
    expand = expansion(mult = 0)
  ) +
  
  labs(
    x = NULL,
    y = "Discharge (cfs)"
  ) +
  
  common_theme +
  
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )


# ------------------------------------------------------------
# 14. INVERTED PRECIPITATION HYETOGRAPH
# ------------------------------------------------------------

p_plot <- ggplot() +
  
  geom_vline(
    xintercept = midnight_boundary,
    color = date_divider,
    linewidth = 0.65
  ) +
  
  geom_segment(
    data = precip_data,
    aes(
      x = Hour,
      xend = Hour,
      y = 0,
      yend = PlotRain
    ),
    color = precip_blue,
    linewidth = 2.2,
    lineend = "butt"
  ) +
  
  # Peak hourly precipitation emphasized.
  
  geom_segment(
    data = precip_data[
      precip_data$Hour == peak_rain_hour,
      ,
      drop = FALSE
    ],
    aes(
      x = Hour,
      xend = Hour,
      y = 0,
      yend = PlotRain
    ),
    color = discharge_blue,
    linewidth = 2.8
  ) +
  
  geom_hline(
    yintercept = 0,
    color = "#92A5B5",
    linewidth = 0.55
  ) +
  
  scale_x_continuous(
    limits = c(0, last_hour),
    breaks = hour_breaks,
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    limits = c(-precip_axis_max, 0),
    breaks = pretty(
      c(-precip_axis_max, 0),
      n = 5
    ),
    labels = function(x) {
      sprintf("%.1f", abs(x))
    },
    expand = expansion(mult = 0)
  ) +
  
  labs(
    x = "Elapsed Time Since Event Start (hours)",
    y = "Hourly Precipitation (in.)"
  ) +
  
  common_theme +
  
  theme(
    axis.title.x = element_text(
      size = 12.5,
      margin = margin(t = 12)
    )
  )


# ------------------------------------------------------------
# 15. HEADER
# ------------------------------------------------------------

draw_header <- function() {
  
  grid.text(
    "Individual Precipitation Pulse and Discharge Response",
    x = unit(0.01, "npc"),
    y = unit(0.80, "npc"),
    just = "left",
    gp = gpar(
      fontsize = 22,
      fontface = "bold",
      col = dark_blue
    )
  )
  
  grid.text(
    "Van Duzen River Watershed | January 2016",
    x = unit(0.01, "npc"),
    y = unit(0.50, "npc"),
    just = "left",
    gp = gpar(
      fontsize = 14,
      col = dark_blue
    )
  )
  
  grid.text(
    paste(
      "17 January 2016, 09:00",
      "through",
      "18 January 2016, 22:00 UTC",
      "| 37 elapsed hours"
    ),
    x = unit(0.01, "npc"),
    y = unit(0.20, "npc"),
    just = "left",
    gp = gpar(
      fontsize = 10.5,
      col = muted_text
    )
  )
}


# ------------------------------------------------------------
# 16. SUMMARY STATISTICS
# ------------------------------------------------------------

draw_statistics <- function() {
  
  positions <- c(
    0.17,
    0.50,
    0.83
  )
  
  labels <- c(
    "OBSERVED PRECIPITATION",
    "PEAK DISCHARGE",
    "RAINFALL-TO-DISCHARGE LAG"
  )
  
  values <- c(
    sprintf("%.2f inches", observed_rain_in),
    paste0(
      format(peak_q, big.mark = ","),
      " cfs"
    ),
    sprintf("%.0f hours", lag_hours)
  )
  
  for (i in seq_along(positions)) {
    
    grid.text(
      labels[i],
      x = unit(positions[i], "npc"),
      y = unit(0.74, "npc"),
      gp = gpar(
        fontsize = 9,
        fontface = "bold",
        col = muted_text
      )
    )
    
    grid.text(
      values[i],
      x = unit(positions[i], "npc"),
      y = unit(0.25, "npc"),
      gp = gpar(
        fontsize = 18,
        fontface = "bold",
        col = dark_blue
      )
    )
  }
  
  grid.lines(
    x = unit(c(0.01, 0.99), "npc"),
    y = unit(c(0.02, 0.02), "npc"),
    gp = gpar(
      col = "#DCE5EC",
      lwd = 1
    )
  )
}


# ------------------------------------------------------------
# 17. FOOTER
# ------------------------------------------------------------

draw_footer <- function() {
  
  grid.text(
    paste(
      "Sources: CDEC Bridgeville (BGV)",
      "hourly precipitation;",
      "USGS 11478500 hourly discharge."
    ),
    x = unit(0.01, "npc"),
    y = unit(0.78, "npc"),
    just = "left",
    gp = gpar(
      fontsize = 9,
      col = muted_text
    )
  )
  
  grid.text(
    paste(
      "Selected pulse window, not the full",
      "January 2016 storm;",
      "rainfall-to-discharge lag measured",
      "between observed hourly peaks."
    ),
    x = unit(0.01, "npc"),
    y = unit(0.45, "npc"),
    just = "left",
    gp = gpar(
      fontsize = 9,
      col = muted_text
    )
  )
  
  grid.text(
    paste0(
      "Data completeness: ",
      missing_rain,
      " missing precipitation hours; ",
      missing_q,
      " missing discharge hours. ",
      "No interpolation."
    ),
    x = unit(0.01, "npc"),
    y = unit(0.12, "npc"),
    just = "left",
    gp = gpar(
      fontsize = 9,
      col = muted_text
    )
  )
}


# ------------------------------------------------------------
# 18. EXPORT PRINT-READY JPEG
# ------------------------------------------------------------

# Overall image:
#   17 inches wide
#   11 inches high
#   300 DPI
#
# Centered print area:
#   16 x 10 inches
#
# Margins:
#   0.5 inch on all four sides

jpeg(
  filename = output_file,
  width = 17,
  height = 11,
  units = "in",
  res = 300,
  quality = 98,
  bg = "white"
)

grid.newpage()

pushViewport(
  viewport(
    x = unit(0.5, "npc"),
    y = unit(0.5, "npc"),
    width = unit(16, "in"),
    height = unit(10, "in")
  )
)

pushViewport(
  viewport(
    layout = grid.layout(
      nrow = 5,
      ncol = 1,
      heights = unit(
        c(
          1.35,
          0.85,
          4.75,
          2.20,
          0.85
        ),
        "in"
      )
    )
  )
)


# HEADER

pushViewport(
  viewport(layout.pos.row = 1)
)

draw_header()

popViewport()


# SUMMARY STATISTICS

pushViewport(
  viewport(layout.pos.row = 2)
)

draw_statistics()

popViewport()


# DISCHARGE

print(
  q_plot,
  vp = viewport(layout.pos.row = 3)
)


# INVERTED PRECIPITATION

print(
  p_plot,
  vp = viewport(layout.pos.row = 4)
)


# FOOTER

pushViewport(
  viewport(layout.pos.row = 5)
)

draw_footer()

popViewport()


# CLOSE VIEWPORTS

popViewport()
popViewport()

dev.off()


# ------------------------------------------------------------
# 19. OUTPUT CONFIRMATION
# ------------------------------------------------------------

cat("\n")
cat("==========================================\n")
cat("JANUARY 2016 EVENT HYDROGRAPH COMPLETE\n")
cat("==========================================\n")

cat("\nSaved to:\n")
cat(output_file, "\n")

cat("\nImage: 17 x 11 inches\n")
cat("Resolution: 300 DPI\n")
cat("Margins: 0.5 inch\n")

cat(
  "\nRainfall total:",
  sprintf("%.2f", observed_rain_in),
  "inches\n"
)

cat(
  "Peak discharge:",
  format(peak_q, big.mark = ","),
  "cfs\n"
)

cat(
  "Peak-to-peak lag:",
  lag_hours,
  "hours\n"
)

cat("\nFinished.\n")
