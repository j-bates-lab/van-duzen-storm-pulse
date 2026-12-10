
# ============================================================
# SDSU GEOG 576 | FALL 2026
# STORM PULSE THROUGH A SYNTHETIC STREAM NETWORK
# VAN DUZEN RIVER WATERSHED
#
# Phase 5.2: Length-Based Storm Pulse Routing
# Revised publication-quality static visualization
#
# Author: Jacob Bates
#
# Objectives:
#   1. Import and validate the spatial network.
#   2. Calculate cumulative network flow-path lengths.
#   3. Reproduce the effective travel-time coefficient.
#   4. Calculate individual and cumulative travel times.
#   5. Translate hourly effective precipitation.
#   6. Export the required reach-level routing table.
#   7. Export a professional static pulse-state map.
#
# This is an effective travel-time visualization model.
# It does not estimate physical water velocity,
# channel depth, or absolute reach-scale discharge.
#
# All static figure exports:
#   17 x 11 inches
#   300 DPI
#   0.5-inch outer margins
# ============================================================


# ------------------------------------------------------------
# 1. PACKAGES AND WORKING DIRECTORY
# ------------------------------------------------------------

packages <- c(
  "sf",
  "igraph",
  "ggplot2",
  "data.table",
  "scales",
  "patchwork",
  "ggspatial"
)

for (pkg in packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  
}

library(sf)
library(igraph)
library(ggplot2)
library(data.table)
library(scales)
library(patchwork)
library(ggspatial)

folder <- getwd()

gpkg <- file.path("data",
  "Van_Duzen_Final_Project.gpkg")

effective_file <- file.path("data",
  "event_with_effective_precipitation.csv")

event_file <- file.path("data",
  "VanDuzen_January_2016_Hourly_Event_Data.csv")

stopifnot(
  file.exists(gpkg),
  file.exists(effective_file),
  file.exists(event_file)
)


# ------------------------------------------------------------
# 2. IMPORT AND VALIDATE SPATIAL NETWORK
# ------------------------------------------------------------

reaches <- st_read(
  gpkg,
  layer = "reaches",
  quiet = TRUE
)

gage <- st_read(
  gpkg,
  layer = "gage",
  quiet = TRUE
)

boundary <- st_read(
  gpkg,
  layer = "watershed_boundary",
  quiet = TRUE
)

network <- st_drop_geometry(reaches)

required_fields <- c(
  "reach_id",
  "from_node",
  "to_node",
  "length_m",
  "strahler_order"
)

stopifnot(
  all(required_fields %in% names(network)),
  !anyNA(network[, required_fields]),
  !anyDuplicated(network$reach_id),
  all(is.finite(network$length_m)),
  all(network$length_m > 0),
  all(network$strahler_order %in% 1:8),
  st_crs(reaches)$epsg == 26910,
  st_crs(reaches) == st_crs(gage),
  st_crs(reaches) == st_crs(boundary),
  nrow(network) == 33828L,
  nrow(gage) == 1L
)

basin <- st_union(
  st_geometry(boundary)
)

basin_sf <- st_sf(
  geometry = basin
)

area_km2 <- as.numeric(
  st_area(basin)
) / 1e6

cat("\nSPATIAL NETWORK VALIDATION\n")
cat("Total reaches:", nrow(network), "\n")
cat("Watershed area (km2):", area_km2, "\n")
cat("Coordinate reference system: EPSG 26910\n")
cat("Reach length units: meters\n")
cat("Required attributes: Verified\n")
cat("Unique reach identifiers: Verified\n")


# ------------------------------------------------------------
# 3. IMPORT EFFECTIVE PRECIPITATION
# ------------------------------------------------------------

effective <- read.csv(effective_file)

required_effective_fields <- c(
  "time",
  "precip_mm",
  "runoff_coefficient",
  "effective_precipitation_mm"
)

stopifnot(
  all(
    required_effective_fields %in%
      names(effective)
  )
)

effective$UTC <- as.POSIXct(
  effective$time,
  format = "%Y-%m-%dT%H:%M:%SZ",
  tz = "UTC"
)

effective <- effective[
  order(effective$UTC),
]

stopifnot(
  nrow(effective) == 38L,
  !anyNA(effective),
  !anyDuplicated(effective$UTC),
  
  all(
    as.numeric(
      diff(effective$UTC),
      units = "hours"
    ) == 1
  ),
  
  all(is.finite(effective$precip_mm)),
  
  all(
    is.finite(
      effective$effective_precipitation_mm
    )
  ),
  
  all(effective$precip_mm >= 0),
  
  all(
    effective$effective_precipitation_mm >= 0
  ),
  
  all(
    effective$effective_precipitation_mm <=
      effective$precip_mm
  ),
  
  length(
    unique(effective$runoff_coefficient)
  ) == 1L,
  
  all(
    abs(
      effective$effective_precipitation_mm -
        effective$runoff_coefficient *
        effective$precip_mm
    ) < 1e-8
  )
)

runoff_coefficient <- unique(
  effective$runoff_coefficient
)

stopifnot(
  is.finite(runoff_coefficient),
  runoff_coefficient > 0,
  runoff_coefficient <= 1
)

event_start <- min(effective$UTC)
event_end <- max(effective$UTC)

total_effective_mm <- sum(
  effective$effective_precipitation_mm
)

peak_effective_mm <- max(
  effective$effective_precipitation_mm
)

total_precip_mm <- sum(
  effective$precip_mm
)

cat("\nEFFECTIVE PRECIPITATION INPUT\n")
cat("Hourly records:", nrow(effective), "\n")
cat("Runoff coefficient:", runoff_coefficient, "\n")
cat("Total observed precipitation (mm):",
    total_precip_mm, "\n")
cat("Total effective precipitation (mm):",
    total_effective_mm, "\n")
cat("Peak effective precipitation (mm/hr):",
    peak_effective_mm, "\n")


# ------------------------------------------------------------
# 4. CONSTRUCT DIRECTED GRAPH
# ------------------------------------------------------------

edges <- data.frame(
  from = as.character(network$from_node),
  to = as.character(network$to_node),
  reach_id = network$reach_id,
  length_m = network$length_m
)

g <- igraph::graph_from_data_frame(
  edges,
  directed = TRUE
)

in_degree <- igraph::degree(
  g,
  mode = "in"
)

out_degree <- igraph::degree(
  g,
  mode = "out"
)

headwater_nodes <- names(in_degree)[
  in_degree == 0
]

terminal_nodes <- names(out_degree)[
  out_degree == 0
]

stopifnot(
  igraph::is_dag(g),
  igraph::vcount(g) == 33829L,
  igraph::ecount(g) == 33828L,
  all(out_degree <= 1),
  length(terminal_nodes) == 1L,
  terminal_nodes[1] == "9167",
  igraph::components(g, mode = "weak")$no == 1L
)

connected_nodes <- igraph::as_ids(
  igraph::subcomponent(
    g,
    v = terminal_nodes[1],
    mode = "in"
  )
)

stopifnot(
  length(connected_nodes) == igraph::vcount(g)
)

headwater_reaches <- which(
  edges$from %in% headwater_nodes
)

gage_reach <- which(
  edges$to == terminal_nodes[1]
)

stopifnot(
  length(headwater_reaches) == 16938L,
  length(gage_reach) == 1L,
  edges$reach_id[gage_reach] == 8852
)

cat("\nDIRECTED NETWORK VALIDATION\n")
cat("Directed acyclic graph: TRUE\n")
cat("Headwater reaches:",
    length(headwater_reaches), "\n")
cat("Gage reach:",
    edges$reach_id[gage_reach], "\n")
cat("Terminal node:", terminal_nodes[1], "\n")
cat("Connectivity to gage: 100%\n")


# ------------------------------------------------------------
# 5. TOPOLOGICAL ORDERING
# ------------------------------------------------------------

node_order <- igraph::as_ids(
  igraph::topo_sort(
    g,
    mode = "out"
  )
)

node_names <- igraph::V(g)$name

from_index <- match(
  edges$from,
  node_names
)

to_index <- match(
  edges$to,
  node_names
)

processing_order <- match(
  node_order,
  node_names
)

node_rank <- match(
  node_names,
  node_order
)

stopifnot(
  !anyNA(from_index),
  !anyNA(to_index),
  !anyNA(processing_order),
  length(node_order) == igraph::vcount(g),
  
  all(
    node_rank[from_index] <
      node_rank[to_index]
  )
)

outgoing_edge <- rep(
  NA_integer_,
  igraph::vcount(g)
)

outgoing_edge[from_index] <- seq_len(
  nrow(edges)
)

cat("\nTOPOLOGICAL ORDERING\n")
cat("Nodes successfully ordered:",
    length(node_order), "\n")


# ------------------------------------------------------------
# 6. REPRODUCE LONGEST NETWORK FLOW PATH
# ------------------------------------------------------------

node_length_m <- numeric(
  igraph::vcount(g)
)

cumulative_length_m <- rep(
  NA_real_,
  nrow(edges)
)

for (u in processing_order) {
  
  e <- outgoing_edge[u]
  
  if (is.na(e)) {
    next
  }
  
  v <- to_index[e]
  
  candidate_length <- (
    node_length_m[u] +
      edges$length_m[e]
  )
  
  cumulative_length_m[e] <- candidate_length
  
  node_length_m[v] <- max(
    node_length_m[v],
    candidate_length
  )
  
}

stopifnot(
  !anyNA(cumulative_length_m),
  all(cumulative_length_m > 0)
)

longest_path_m <- max(
  cumulative_length_m
)

stopifnot(
  abs(
    cumulative_length_m[gage_reach] -
      longest_path_m
  ) < 1e-6
)

cat("\nLONGEST NETWORK FLOW PATH\n")
cat("Length (m):", longest_path_m, "\n")
cat("Length (km):", longest_path_m / 1000, "\n")


# ------------------------------------------------------------
# 7. REPRODUCE EFFECTIVE TRAVEL-TIME COEFFICIENT
# ------------------------------------------------------------

observations <- read.csv(event_file)

storm <- observations[
  observations$in_event,
]

storm <- storm[
  order(storm$elapsed_hr),
]

stopifnot(
  nrow(storm) == 38L,
  all(storm$elapsed_hr == 0:37),
  identical(storm$time, effective$time),
  all(is.finite(storm$precip_mm)),
  all(is.finite(storm$discharge_m3s))
)

rainfall_peak <- which.max(
  storm$precip_mm
)

discharge_peak <- which.max(
  storm$discharge_m3s
)

reference_time_hr <- (
  storm$elapsed_hr[discharge_peak] -
    storm$elapsed_hr[rainfall_peak]
)

stopifnot(reference_time_hr == 11)

# The observed peak-to-peak lag is used as a
# reference timing assumption, not a measurement
# of physical channel travel time.

alpha <- reference_time_hr /
  longest_path_m

stopifnot(
  is.finite(alpha),
  alpha > 0,
  
  abs(
    alpha - 1.14682841692974e-04
  ) < 1e-12
)

cat("\nEFFECTIVE TRAVEL-TIME COEFFICIENT\n")
cat("Reference time (hours):",
    reference_time_hr, "\n")

cat(
  "Alpha (hr/m):",
  format(
    alpha,
    digits = 15,
    scientific = TRUE
  ),
  "\n"
)


# ------------------------------------------------------------
# 8. CALCULATE INDIVIDUAL REACH TRAVEL TIMES
# ------------------------------------------------------------

# Required equation:
#
# travel_time_hr = alpha * length_m

network$travel_time_hr <- (
  alpha * network$length_m
)

stopifnot(
  all(network$travel_time_hr > 0)
)


# ------------------------------------------------------------
# 9. CALCULATE CUMULATIVE TRAVEL TIMES
# ------------------------------------------------------------

# Headwater reaches:
# cumulative_time = reach_travel_time
#
# Downstream reaches:
# cumulative_time =
# max(upstream_cumulative_time) + reach_travel_time
#
# Retain fractional-hour precision.

node_time_hr <- numeric(
  igraph::vcount(g)
)

cumulative_travel_time_hr <- rep(
  NA_real_,
  nrow(edges)
)

for (u in processing_order) {
  
  e <- outgoing_edge[u]
  
  if (is.na(e)) {
    next
  }
  
  v <- to_index[e]
  
  candidate_time <- (
    node_time_hr[u] +
      network$travel_time_hr[e]
  )
  
  cumulative_travel_time_hr[e] <- candidate_time
  
  node_time_hr[v] <- max(
    node_time_hr[v],
    candidate_time
  )
  
}

network$cumulative_travel_time_hr <-
  cumulative_travel_time_hr

stopifnot(
  
  !anyNA(
    network$cumulative_travel_time_hr
  ),
  
  all(
    network$cumulative_travel_time_hr > 0
  ),
  
  max(
    abs(
      network$cumulative_travel_time_hr -
        alpha * cumulative_length_m
    )
  ) < 1e-8,
  
  all(
    abs(
      network$cumulative_travel_time_hr[
        headwater_reaches
      ] -
        network$travel_time_hr[
          headwater_reaches
        ]
    ) < 1e-8
  )
  
)

maximum_cumulative_time_hr <- max(
  network$cumulative_travel_time_hr
)

stopifnot(
  abs(
    maximum_cumulative_time_hr -
      reference_time_hr
  ) < 1e-8
)

cat("\nCUMULATIVE TRAVEL TIMES\n")
cat("Successfully processed reaches:",
    nrow(network), "\n")
cat("Maximum cumulative time (hours):",
    maximum_cumulative_time_hr, "\n")
cat("Gage cumulative time (hours):",
    network$cumulative_travel_time_hr[
      gage_reach
    ],
    "\n"
)

print(
  summary(network$cumulative_travel_time_hr)
)


# ------------------------------------------------------------
# 10. ALIGN CUMULATIVE DELAYS TO HOURLY TIMESTEPS
# ------------------------------------------------------------

# Phase 5.1 demonstrated that rounding individual
# reach travel times would reduce every reach
# travel time to zero.
#
# Round only the completed cumulative delay
# for hourly precipitation lookup.

network$lookup_delay_hr <- as.integer(
  round(network$cumulative_travel_time_hr)
)

maximum_lookup_delay_hr <- max(
  network$lookup_delay_hr
)

stopifnot(
  all(network$lookup_delay_hr >= 0),
  maximum_lookup_delay_hr == 11L
)

cat("\nHOURLY LOOKUP DELAY DISTRIBUTION\n")

print(
  table(network$lookup_delay_hr)
)


# ------------------------------------------------------------
# 11. ESTABLISH MODEL DISPLAY PERIOD
# ------------------------------------------------------------

# Extend the display period to accommodate the
# complete translated storm signal.
#
# Do not introduce subsequent storm precipitation.

display_start <- event_start

display_end <- event_end +
  maximum_lookup_delay_hr * 3600

display_times <- seq(
  from = display_start,
  to = display_end,
  by = "hour"
)

n_frames <- length(display_times)

stopifnot(n_frames == 49L)

cat("\nMODEL DISPLAY PERIOD\n")

cat(
  "Start:",
  format(
    display_start,
    tz = "UTC",
    usetz = TRUE
  ),
  "\n"
)

cat(
  "End:",
  format(
    display_end,
    tz = "UTC",
    usetz = TRUE
  ),
  "\n"
)

cat("Hourly display timesteps:",
    n_frames, "\n")


# ------------------------------------------------------------
# 12. GENERATE HOURLY REACH-LEVEL PULSE STATES
# ------------------------------------------------------------

# At display time t:
#
# source_time = display_time - rounded cumulative delay
#
# Every reach receives the same basin-wide effective
# precipitation signal with a different delay.
#
# Values are not summed at confluences.
#
# Source times outside the selected event receive
# zero modeled pulse intensity.

n_reaches <- nrow(network)

effective_time_numeric <- as.numeric(
  effective$UTC
)

pulse_frames <- vector(
  "list",
  n_frames
)

for (i in seq_along(display_times)) {
  
  display_time <- display_times[i]
  
  source_time <- display_time -
    network$lookup_delay_hr * 3600
  
  source_index <- match(
    as.numeric(source_time),
    effective_time_numeric
  )
  
  valid_source <- !is.na(source_index)
  
  pulse_value <- numeric(n_reaches)
  
  pulse_value[valid_source] <-
    effective$effective_precipitation_mm[
      source_index[valid_source]
    ]
  
  pulse_state <- ifelse(
    source_time < event_start,
    
    "Not yet arrived",
    
    ifelse(
      source_time > event_end,
      
      "Event passed",
      
      ifelse(
        pulse_value > 0,
        "Active pulse",
        "Inactive"
      )
    )
  )
  
  pulse_frames[[i]] <- data.table(
    
    time = rep(
      format(
        display_time,
        "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC"
      ),
      n_reaches
    ),
    
    reach_id = network$reach_id,
    
    strahler_order = network$strahler_order,
    
    cumulative_travel_time_hr =
      network$cumulative_travel_time_hr,
    
    source_time = format(
      source_time,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    ),
    
    pulse_value = pulse_value,
    
    lookup_delay_hr =
      network$lookup_delay_hr,
    
    pulse_state = pulse_state
  )
  
}

routing <- data.table::rbindlist(
  pulse_frames,
  use.names = TRUE
)

rm(pulse_frames)

cat("\nREACH-LEVEL ROUTING TABLE\n")
cat("Total reaches:", n_reaches, "\n")
cat("Display timesteps:", n_frames, "\n")
cat("Total routing records:", nrow(routing), "\n")
cat("Total table fields:", ncol(routing), "\n")


# ------------------------------------------------------------
# 13. VALIDATE ROUTING RESULTS
# ------------------------------------------------------------

stopifnot(
  
  nrow(routing) == n_reaches * n_frames,
  
  !anyNA(routing),
  
  all(is.finite(routing$pulse_value)),
  
  all(routing$pulse_value >= 0),
  
  all(
    routing$pulse_value <=
      peak_effective_mm + 1e-8
  ),
  
  all(
    routing$pulse_value[
      routing$pulse_state == "Not yet arrived"
    ] == 0
  ),
  
  all(
    routing$pulse_value[
      routing$pulse_state == "Event passed"
    ] == 0
  )
  
)

stopifnot(
  uniqueN(
    routing,
    by = c("time", "reach_id")
  ) == nrow(routing)
)

# Verify that each reach receives the complete
# translated effective-precipitation signal.
#
# This is a signal-accounting check,
# not a physical network water balance.

reach_signal_totals <- routing[
  ,
  .(
    total_pulse_mm = sum(pulse_value)
  ),
  by = reach_id
]

stopifnot(
  nrow(reach_signal_totals) == n_reaches,
  
  all(
    abs(
      reach_signal_totals$total_pulse_mm -
        total_effective_mm
    ) < 1e-6
  )
)

# Verify outlet pulse timing.

gage_signal <- routing[
  reach_id == 8852
]

gage_peak_index <- which.max(
  gage_signal$pulse_value
)

gage_pulse_peak_time <- as.POSIXct(
  gage_signal$time[gage_peak_index],
  format = "%Y-%m-%dT%H:%M:%SZ",
  tz = "UTC"
)

source_peak_time <- effective$UTC[
  which.max(
    effective$effective_precipitation_mm
  )
]

gage_peak_delay_hr <- as.numeric(
  difftime(
    gage_pulse_peak_time,
    source_peak_time,
    units = "hours"
  )
)

stopifnot(
  gage_peak_delay_hr ==
    maximum_lookup_delay_hr
)

cat("\nROUTING QUALITY ASSURANCE\n")
cat("Unique reach-time records: Verified\n")
cat("Missing values: None\n")
cat("Negative pulse values: None\n")
cat("Pulse intensity bounds: Verified\n")
cat("Inactive boundary conditions: Verified\n")
cat("Complete signal translation: Verified\n")

cat("\nGAGE PULSE TIMING\n")

cat(
  "Effective precipitation peak:",
  format(
    source_peak_time,
    tz = "UTC",
    usetz = TRUE
  ),
  "\n"
)

cat(
  "Modeled gage pulse peak:",
  format(
    gage_pulse_peak_time,
    tz = "UTC",
    usetz = TRUE
  ),
  "\n"
)

cat("Modeled peak delay (hours):",
    gage_peak_delay_hr, "\n")

cat(
  "Peak timing agreement is imposed by",
  "the selected alpha assumption.\n"
)


# ------------------------------------------------------------
# 14. EXPORT REQUIRED REACH-LEVEL TABLE
# ------------------------------------------------------------

routing_output <- file.path("data",
  "VanDuzen_Network_Pulse_Routing.csv")

data.table::fwrite(
  routing,
  routing_output
)

stopifnot(
  file.exists(routing_output)
)

cat("\nROUTING CSV EXPORTED\n")
cat(normalizePath(routing_output), "\n")

cat(
  "File size (MB):",
  round(
    file.info(routing_output)$size / 1e6,
    2
  ),
  "\n"
)


# ------------------------------------------------------------
# 15. SELECT STATIC TEST TIMESTEP
# ------------------------------------------------------------

# Retain the same previously verified test time.
#
# January 17, 2016, 19:00 UTC
# Event hour 10

test_time <- source_peak_time +
  floor(maximum_lookup_delay_hr / 2) * 3600

test_time_text <- format(
  test_time,
  "%Y-%m-%dT%H:%M:%SZ",
  tz = "UTC"
)

elapsed_test_hr <- as.numeric(
  difftime(
    test_time,
    event_start,
    units = "hours"
  )
)

test_frame <- routing[
  time == test_time_text
]

stopifnot(
  nrow(test_frame) == n_reaches,
  !anyDuplicated(test_frame$reach_id)
)

test_match <- match(
  reaches$reach_id,
  test_frame$reach_id
)

stopifnot(!anyNA(test_match))

plot_reaches <- reaches

plot_reaches$pulse_value <-
  test_frame$pulse_value[test_match]

plot_reaches$pulse_state <-
  test_frame$pulse_state[test_match]

plot_reaches$order_factor <- factor(
  plot_reaches$strahler_order,
  levels = 1:8
)

active_reaches <- plot_reaches[
  plot_reaches$pulse_value > 0,
]

active_reaches <- active_reaches[
  order(active_reaches$strahler_order),
]

active_count <- nrow(active_reaches)

muted_count <- nrow(plot_reaches) -
  active_count

active_percent <- (
  100 * active_count /
    nrow(plot_reaches)
)

cat("\nSTATIC TEST FRAME\n")
cat("Display time:", test_time_text, "\n")
cat("Elapsed event hour:", elapsed_test_hr, "\n")
cat("Total reaches:", nrow(plot_reaches), "\n")
cat("Active reaches:", active_count, "\n")
cat("Muted reaches:", muted_count, "\n")
cat("Active percentage:", active_percent, "\n")

print(
  table(test_frame$pulse_state)
)


# ------------------------------------------------------------
# 16. ESTABLISH CARTOGRAPHIC DESIGN
# ------------------------------------------------------------

# Professional, consistent color palette.

navy <- "#173650"
secondary_text <- "#53677A"
muted_color <- "#C9CDD2"
boundary_color <- "#8393A1"
basin_fill <- "#F8FAFB"
gage_color <- "#B43D37"
divider_color <- "#DCE4EA"

pulse_colors <- c(
  "#65B4DE",
  "#3895CB",
  "#216DA5",
  "#174D79",
  "#102F53"
)

# Fixed Strahler widths.
#
# Width values remain constant across all frames.

order_widths <- c(
  "1" = 0.10,
  "2" = 0.15,
  "3" = 0.22,
  "4" = 0.32,
  "5" = 0.46,
  "6" = 0.64,
  "7" = 0.88,
  "8" = 1.20
)

# Calculate fixed map extent with small padding.
# Preserve the projected geographic aspect ratio.

bbox <- st_bbox(basin)

x_span <- as.numeric(
  bbox["xmax"] - bbox["xmin"]
)

y_span <- as.numeric(
  bbox["ymax"] - bbox["ymin"]
)

xlim <- c(
  as.numeric(bbox["xmin"]) - x_span * 0.045,
  as.numeric(bbox["xmax"]) + x_span * 0.045
)

ylim <- c(
  as.numeric(bbox["ymin"]) - y_span * 0.045,
  as.numeric(bbox["ymax"]) + y_span * 0.045
)


# ------------------------------------------------------------
# 17. CREATE MAIN NETWORK MAP
# ------------------------------------------------------------

network_map <- ggplot() +
  
  # Watershed boundary
  
  geom_sf(
    data = basin_sf,
    fill = basin_fill,
    color = boundary_color,
    linewidth = 0.45
  ) +
  
  # Entire muted stream network
  
  geom_sf(
    data = plot_reaches,
    
    aes(
      linewidth = order_factor
    ),
    
    color = muted_color,
    show.legend = FALSE
  ) +
  
  # Active storm-pulse reaches
  
  geom_sf(
    data = active_reaches,
    
    aes(
      color = pulse_value,
      linewidth = order_factor
    ),
    
    show.legend = FALSE
  ) +
  
  # Discharge gage
  
  geom_sf(
    data = gage,
    shape = 21,
    fill = gage_color,
    color = "white",
    stroke = 0.7,
    size = 4.2
  ) +
  
  scale_linewidth_manual(
    values = order_widths,
    drop = FALSE,
    guide = "none"
  ) +
  
  scale_color_gradientn(
    colors = pulse_colors,
    limits = c(0, peak_effective_mm),
    guide = "none"
  ) +
  
  # Metric scale bar
  
  annotation_scale(
    location = "bl",
    width_hint = 0.24,
    unit_category = "metric",
    style = "bar",
    height = grid::unit(0.16, "cm"),
    pad_x = grid::unit(0.35, "cm"),
    pad_y = grid::unit(0.35, "cm"),
    text_cex = 0.9,
    line_width = 0.5,
    bar_cols = c(navy, "white")
  ) +
  
  # North arrow
  
  annotation_north_arrow(
    location = "tr",
    which_north = "true",
    
    style = north_arrow_orienteering(
      fill = c(navy, "white"),
      line_col = navy,
      text_col = navy,
      text_size = 10
    ),
    
    height = grid::unit(1.3, "cm"),
    width = grid::unit(1.0, "cm"),
    pad_x = grid::unit(0.4, "cm"),
    pad_y = grid::unit(0.4, "cm")
  ) +
  
  coord_sf(
    crs = st_crs(26910),
    xlim = xlim,
    ylim = ylim,
    expand = FALSE,
    datum = NA
  ) +
  
  theme_void() +
  
  theme(
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.margin = margin(
      t = 4,
      r = 12,
      b = 4,
      l = 0,
      unit = "pt"
    )
  )


# ------------------------------------------------------------
# 18. CREATE DEDICATED INFORMATION PANEL
# ------------------------------------------------------------

# A custom information panel separates all legends
# and key statistics from the geographic map.
#
# Coordinates below are normalized layout units,
# not geographic coordinates.

# Prepare graduated stream-order symbols.

order_legend <- data.frame(
  
  order = 1:8,
  
  x = rep(
    c(0.08, 0.55),
    each = 4
  ),
  
  y = rep(
    c(0.63, 0.59, 0.55, 0.51),
    times = 2
  ),
  
  width = unname(
    order_widths
  )
  
)

# Prepare continuous pulse color scale.

gradient_values <- seq(
  0,
  peak_effective_mm,
  length.out = 300
)

gradient_data <- data.frame(
  
  x = seq(
    0.08,
    0.92,
    length.out = length(gradient_values)
  ),
  
  value = gradient_values
  
)

gradient_data$y <- 0.355

gradient_breaks <- c(
  0,
  2,
  4,
  6,
  8
)

gradient_labels <- data.frame(
  
  x = 0.08 +
    gradient_breaks /
    peak_effective_mm * 0.84,
  
  y = 0.319,
  
  label = format(
    gradient_breaks,
    trim = TRUE
  )
  
)

info_panel <- ggplot() +
  
  # Main panel title
  
  annotate(
    "text",
    x = 0.08,
    y = 0.975,
    label = "NETWORK & MODEL",
    color = secondary_text,
    fontface = "bold",
    size = 4.0,
    hjust = 0
  ) +
  
  # Longest network flow path
  
  annotate(
    "text",
    x = 0.08,
    y = 0.920,
    label = sprintf(
      "%.2f km",
      longest_path_m / 1000
    ),
    size = 7.5,
    fontface = "bold",
    color = navy,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0.08,
    y = 0.875,
    label = "Longest connected flow path",
    size = 3.8,
    color = secondary_text,
    hjust = 0
  ) +
  
  # Maximum cumulative travel time
  
  annotate(
    "text",
    x = 0.08,
    y = 0.815,
    label = paste0(
      round(maximum_cumulative_time_hr),
      " hours"
    ),
    size = 7.5,
    fontface = "bold",
    color = navy,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0.08,
    y = 0.770,
    label = "Maximum modeled travel time",
    size = 3.8,
    color = secondary_text,
    hjust = 0
  ) +
  
  # Divider
  
  annotate(
    "segment",
    x = 0.08,
    xend = 0.92,
    y = 0.725,
    yend = 0.725,
    color = divider_color,
    linewidth = 0.5
  ) +
  
  # Strahler legend
  
  annotate(
    "text",
    x = 0.08,
    y = 0.682,
    label = "Strahler stream order",
    size = 4.6,
    fontface = "bold",
    color = navy,
    hjust = 0
  ) +
  
  geom_segment(
    data = order_legend,
    
    aes(
      x = x,
      xend = x + 0.22,
      y = y,
      yend = y,
      linewidth = width
    ),
    
    color = "#43576B",
    lineend = "round"
  ) +
  
  geom_text(
    data = order_legend,
    
    aes(
      x = x + 0.28,
      y = y,
      label = order
    ),
    
    size = 4,
    color = navy
  ) +
  
  scale_linewidth_identity() +
  
  # Divider
  
  annotate(
    "segment",
    x = 0.08,
    xend = 0.92,
    y = 0.468,
    yend = 0.468,
    color = divider_color,
    linewidth = 0.5
  ) +
  
  # Pulse intensity legend
  
  annotate(
    "text",
    x = 0.08,
    y = 0.425,
    label = "Lagged effective precipitation",
    size = 4.3,
    fontface = "bold",
    color = navy,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0.08,
    y = 0.392,
    label = "Pulse intensity (mm/hr)",
    size = 3.6,
    color = secondary_text,
    hjust = 0
  ) +
  
  geom_tile(
    data = gradient_data,
    
    aes(
      x = x,
      y = y,
      fill = value
    ),
    
    width = 0.84 / 299,
    height = 0.028
  ) +
  
  scale_fill_gradientn(
    colors = pulse_colors,
    limits = c(0, peak_effective_mm),
    guide = "none"
  ) +
  
  geom_text(
    data = gradient_labels,
    
    aes(
      x = x,
      y = y,
      label = label
    ),
    
    color = secondary_text,
    size = 3.6
  ) +
  
  # Explicit inactive-network symbol
  
  annotate(
    "segment",
    x = 0.08,
    xend = 0.24,
    y = 0.267,
    yend = 0.267,
    color = muted_color,
    linewidth = 1.2,
    lineend = "round"
  ) +
  
  annotate(
    "text",
    x = 0.29,
    y = 0.267,
    label = "No active pulse",
    size = 4,
    color = navy,
    hjust = 0
  ) +
  
  # Gage symbol
  
  annotate(
    "point",
    x = 0.16,
    y = 0.217,
    shape = 21,
    fill = gage_color,
    color = "white",
    stroke = 0.5,
    size = 4.0
  ) +
  
  annotate(
    "text",
    x = 0.29,
    y = 0.217,
    label = "USGS gage 11478500",
    size = 4,
    color = navy,
    hjust = 0
  ) +
  
  # Watershed boundary symbol
  
  annotate(
    "segment",
    x = 0.08,
    xend = 0.24,
    y = 0.167,
    yend = 0.167,
    color = boundary_color,
    linewidth = 0.6
  ) +
  
  annotate(
    "text",
    x = 0.29,
    y = 0.167,
    label = "Delineated watershed",
    size = 4,
    color = navy,
    hjust = 0
  ) +
  
  # Divider
  
  annotate(
    "segment",
    x = 0.08,
    xend = 0.92,
    y = 0.119,
    yend = 0.119,
    color = divider_color,
    linewidth = 0.5
  ) +
  
  # Current frame activity
  
  annotate(
    "text",
    x = 0.08,
    y = 0.073,
    label = paste0(
      scales::comma(active_count),
      " active reaches"
    ),
    size = 4.5,
    fontface = "bold",
    color = navy,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0.08,
    y = 0.031,
    label = paste0(
      sprintf("%.2f%%", active_percent),
      " of the synthetic network"
    ),
    size = 3.7,
    color = secondary_text,
    hjust = 0
  ) +
  
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0, 1.01),
    expand = FALSE,
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.margin = margin(
      t = 5,
      r = 8,
      b = 5,
      l = 8,
      unit = "pt"
    )
  )


# ------------------------------------------------------------
# 19. CREATE FULL-WIDTH DOCUMENT HEADER
# ------------------------------------------------------------

timestamp_label <- paste0(
  
  format(
    test_time,
    "%d %B %Y, %H:%M UTC",
    tz = "UTC"
  ),
  
  "  |  Event hour ",
  
  elapsed_test_hr
)

header <- ggplot() +
  
  annotate(
    "text",
    x = 0,
    y = 0.88,
    label = "Modeled Storm-Pulse Propagation",
    size = 10.0,
    color = navy,
    fontface = "bold",
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.53,
    label = "Van Duzen River Watershed | January 2016",
    size = 5.6,
    color = secondary_text,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.16,
    label = timestamp_label,
    size = 4.8,
    color = navy,
    fontface = "bold",
    hjust = 0
  ) +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.005,
    yend = 0.005,
    linewidth = 0.6,
    color = divider_color
  ) +
  
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0, 1.05),
    expand = FALSE,
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.margin = margin(
      t = 5,
      r = 0,
      b = 7,
      l = 0,
      unit = "pt"
    )
  )


# ------------------------------------------------------------
# 20. CREATE FULL-WIDTH DOCUMENT FOOTER
# ------------------------------------------------------------

footer_line_1 <- paste0(
  "Sources: USGS National Map LiDAR Explorer; ",
  "CDEC Bridgeville (BGV) precipitation; ",
  "USGS streamgage 11478500."
)

footer_line_2 <- paste0(
  "Method: One basin-wide effective-precipitation ",
  "signal translated through a directed network ",
  "using reach length and cumulative travel time."
)

footer_line_3 <- paste0(
  "Fractional travel times retained; cumulative ",
  "delays rounded for hourly lookup. ",
  "Pulse intensity does not represent ",
  "physical velocity or reach-scale discharge."
)

footer <- ggplot() +
  
  annotate(
    "segment",
    x = 0,
    xend = 1,
    y = 0.97,
    yend = 0.97,
    linewidth = 0.6,
    color = divider_color
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.72,
    label = footer_line_1,
    size = 3.8,
    color = secondary_text,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.42,
    label = footer_line_2,
    size = 3.8,
    color = secondary_text,
    hjust = 0
  ) +
  
  annotate(
    "text",
    x = 0,
    y = 0.12,
    label = footer_line_3,
    size = 3.8,
    color = secondary_text,
    hjust = 0
  ) +
  
  coord_cartesian(
    xlim = c(0, 1),
    ylim = c(0, 1),
    expand = FALSE,
    clip = "off"
  ) +
  
  theme_void() +
  
  theme(
    plot.margin = margin(
      t = 5,
      r = 0,
      b = 0,
      l = 0,
      unit = "pt"
    )
  )


# ------------------------------------------------------------
# 21. ASSEMBLE PUBLICATION-QUALITY FIGURE
# ------------------------------------------------------------

# Dedicated horizontal allocation:
#   Main map: approximately 71%
#   Information panel: approximately 29%
#
# Header and footer span the entire document width.
#
# Half-inch margins = 36 points on every side.

map_body <- patchwork::wrap_plots(
  
  network_map,
  
  info_panel,
  
  nrow = 1,
  
  widths = c(
    2.5,
    1
  )
)

final_figure <- patchwork::wrap_plots(
  
  header,
  
  map_body,
  
  footer,
  
  ncol = 1,
  
  heights = c(
    1.25,
    7.9,
    0.85
  )
  
) +
  
  patchwork::plot_annotation(
    
    theme = theme(
      
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin = margin(
        t = 36,
        r = 36,
        b = 36,
        l = 36,
        unit = "pt"
      )
      
    )
    
  )

print(final_figure)


# ------------------------------------------------------------
# 22. EXPORT HIGH-RESOLUTION STATIC TEST MAP
# ------------------------------------------------------------

map_output <- file.path("figures",
  "VanDuzen_Network_Pulse_Routing_Test.jpg")

ggsave(
  filename = map_output,
  plot = final_figure,
  width = 17,
  height = 11,
  units = "in",
  dpi = 300,
  bg = "white"
)

stopifnot(
  file.exists(map_output)
)

cat("\nSTATIC TEST MAP EXPORTED\n")
cat(normalizePath(map_output), "\n")
cat("Figure dimensions: 17 x 11 inches\n")
cat("Export resolution: 300 DPI\n")
cat("Pixel dimensions: 5100 x 3300\n")
cat("Outer margins: 0.5 inches\n")


# ------------------------------------------------------------
# 23. FINAL PHASE 5 CHECKPOINT
# ------------------------------------------------------------

cat("\n============================================\n")
cat("PHASE 5: NETWORK PULSE ROUTING RESULTS\n")
cat("============================================\n")

cat("Total stream reaches:",
    n_reaches, "\n")

cat("Headwater reaches:",
    length(headwater_reaches), "\n")

cat("Gage reach ID:",
    network$reach_id[gage_reach], "\n")

cat(
  "Longest network path (km):",
  round(longest_path_m / 1000, 4),
  "\n"
)

cat(
  "Effective travel-time coefficient (hr/m):",
  format(
    alpha,
    digits = 15,
    scientific = TRUE
  ),
  "\n"
)

cat(
  "Maximum cumulative travel time (hours):",
  maximum_cumulative_time_hr,
  "\n"
)

cat(
  "Total effective precipitation (mm):",
  round(total_effective_mm, 4),
  "\n"
)

cat(
  "Maximum effective precipitation (mm/hr):",
  round(peak_effective_mm, 4),
  "\n"
)

cat("Hourly display timesteps:",
    n_frames, "\n")

cat("Total routing records:",
    nrow(routing), "\n")

cat("Static test time:",
    test_time_text, "\n")

cat("Active reaches in test frame:",
    active_count, "\n")

cat("Muted reaches in test frame:",
    muted_count, "\n")

cat("\nFIRST SIX ROUTING RECORDS\n")

print(
  head(routing, 6)
)

cat("\nSAMPLE ACTIVE PULSE RECORDS\n")

print(
  head(
    routing[pulse_value > 0],
    6
  )
)

cat("\nEXPORTED FILES\n")
cat(routing_output, "\n")
cat(map_output, "\n")

cat("\nPHASE 5 CALCULATIONS COMPLETE\n")
cat("All routing validation checks passed.\n")
cat("No original source files modified.\n")
cat("No subfolders created.\n")
