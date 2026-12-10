
# ============================================================
# SDSU GEOG 576 | FALL 2026
# STORM PULSE THROUGH A SYNTHETIC STREAM NETWORK
# VAN DUZEN RIVER WATERSHED
#
# Phase 5.1: Network Travel Time Analysis
#
# Author: Jacob Bates
#
# Objectives:
#   1. Reconstruct and validate the directed stream network.
#   2. Identify headwater reaches and the gage reach.
#   3. Calculate cumulative upstream flow-path lengths.
#   4. Identify the longest headwater-to-gage path.
#   5. Estimate the effective travel-time coefficient.
#   6. Evaluate hourly rounding implications.
#
# No source files are modified.
# No additional data files are generated.
# ============================================================


# ------------------------------------------------------------
# 1. PACKAGES AND WORKING DIRECTORY
# ------------------------------------------------------------

packages <- c("sf", "igraph")

for (pkg in packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  
}

library(sf)
library(igraph)

folder <- getwd()

gpkg <- file.path("data",
  "Van_Duzen_Final_Project.gpkg")

event_file <- file.path("data",
  "VanDuzen_January_2016_Hourly_Event_Data.csv")

stopifnot(
  file.exists(gpkg),
  file.exists(event_file)
)


# ------------------------------------------------------------
# 2. IMPORT SPATIAL DATA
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

# Remove geometry from the working attribute table.
# Retain the original spatial object for mapping.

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
  nrow(network) == 33828L,
  nrow(gage) == 1L
)

cat("\nSPATIAL DATA VALIDATION\n")
cat("Total reaches:", nrow(network), "\n")
cat("Coordinate system: NAD83 / UTM Zone 10N\n")
cat("Reach length units: meters\n")
cat("Required fields: Present\n")
cat("Unique reach identifiers: Verified\n")
cat("Positive reach lengths: Verified\n")

cat("\nREACH LENGTH SUMMARY (meters)\n")
print(summary(network$length_m))

cat("\nSTRAHLER ORDER DISTRIBUTION\n")
print(table(network$strahler_order))


# ------------------------------------------------------------
# 3. CONSTRUCT DIRECTED STREAM NETWORK
# ------------------------------------------------------------

# Each reach is a directed edge:
# from_node = upstream
# to_node   = downstream

edges <- data.frame(
  
  from = as.character(network$from_node),
  
  to = as.character(network$to_node),
  
  reach_id = network$reach_id,
  
  length_m = network$length_m,
  
  strahler_order = network$strahler_order
)

g <- igraph::graph_from_data_frame(
  edges,
  directed = TRUE
)

# Calculate node degrees.

in_degree <- igraph::degree(g, mode = "in")

out_degree <- igraph::degree(g, mode = "out")

# Identify headwater and terminal nodes.

headwater_nodes <- names(in_degree)[
  in_degree == 0
]

terminal_nodes <- names(out_degree)[
  out_degree == 0
]

# Validate network topology.

stopifnot(
  igraph::is_dag(g),
  all(out_degree <= 1),
  length(terminal_nodes) == 1L,
  terminal_nodes[1] == "9167",
  igraph::components(g, mode = "weak")$no == 1L
)

# Identify all nodes draining to the terminal node.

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

# Identify headwater reaches.

headwater_reaches <- which(
  edges$from %in% headwater_nodes
)

# Identify the terminal gage reach.

gage_reach <- which(
  edges$to == terminal_nodes[1]
)

stopifnot(
  length(gage_reach) == 1L,
  edges$reach_id[gage_reach] == 8852,
  length(headwater_reaches) == 16938L
)

cat("\nDIRECTED NETWORK VALIDATION\n")
cat("Total nodes:", igraph::vcount(g), "\n")
cat("Total reaches:", igraph::ecount(g), "\n")
cat("Directed acyclic graph:", igraph::is_dag(g), "\n")
cat("Headwater reaches:", length(headwater_reaches), "\n")
cat("Terminal nodes:", length(terminal_nodes), "\n")
cat("Terminal node ID:", terminal_nodes, "\n")
cat("Gage reach ID:", edges$reach_id[gage_reach], "\n")
cat("Gage reach Strahler order:",
    edges$strahler_order[gage_reach], "\n")
cat("Network connectivity: 100%\n")


# ------------------------------------------------------------
# 4. TOPOLOGICAL ORDERING
# ------------------------------------------------------------

# Process nodes in upstream-to-downstream order.
#
# Every upstream contribution must be processed
# before calculating its downstream continuation.
#
# Correct igraph function: topo_sort()

node_order <- igraph::as_ids(
  igraph::topo_sort(
    g,
    mode = "out"
  )
)

stopifnot(
  length(node_order) == igraph::vcount(g),
  tail(node_order, 1) == terminal_nodes[1]
)

node_names <- igraph::V(g)$name

# Convert node identifiers to numeric indices.
# This makes network calculations more efficient.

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

stopifnot(
  !anyNA(from_index),
  !anyNA(to_index),
  !anyNA(processing_order)
)

# Each node has at most one outgoing reach.

outgoing_edge <- rep(
  NA_integer_,
  igraph::vcount(g)
)

outgoing_edge[from_index] <- seq_len(
  nrow(edges)
)

# Verify that all edges point downstream in the
# calculated topological ordering.

node_rank <- match(
  node_names,
  node_order
)

stopifnot(
  all(
    node_rank[from_index] <
      node_rank[to_index]
  )
)

cat("\nTOPOLOGICAL ORDERING\n")
cat("Nodes successfully ordered:", length(node_order), "\n")
cat("Expected network nodes:", igraph::vcount(g), "\n")
cat("Final node:", tail(node_order, 1), "\n")
cat("Upstream-to-downstream ordering: Verified\n")


# ------------------------------------------------------------
# 5. CALCULATE CUMULATIVE FLOW-PATH LENGTHS
# ------------------------------------------------------------

# The cumulative path length at a headwater node
# begins at zero.
#
# At downstream junctions, retain the maximum
# upstream cumulative length.
#
# This is the length-based equivalent of the
# professor's prescribed cumulative travel-time rule.

node_length_m <- numeric(
  igraph::vcount(g)
)

# Store the incoming reach responsible for each
# node's longest cumulative path.

predecessor_edge <- rep(
  NA_integer_,
  igraph::vcount(g)
)

# Store cumulative length at each reach's
# downstream endpoint.

cumulative_length_m <- rep(
  NA_real_,
  nrow(edges)
)

for (u in processing_order) {
  
  e <- outgoing_edge[u]
  
  # Terminal nodes have no outgoing reach.
  
  if (is.na(e)) {
    next
  }
  
  v <- to_index[e]
  
  candidate_length <- (
    node_length_m[u] +
      edges$length_m[e]
  )
  
  cumulative_length_m[e] <- candidate_length
  
  # At a confluence, retain the longest
  # upstream cumulative flow path.
  
  if (candidate_length > node_length_m[v]) {
    
    node_length_m[v] <- candidate_length
    
    predecessor_edge[v] <- e
    
  }
  
}

stopifnot(
  !anyNA(cumulative_length_m),
  all(cumulative_length_m > 0)
)

network$cumulative_length_m <- cumulative_length_m

# Headwater cumulative lengths must equal
# their individual reach lengths.

stopifnot(
  all(
    abs(
      cumulative_length_m[headwater_reaches] -
        network$length_m[headwater_reaches]
    ) < 1e-6
  )
)

cat("\nCUMULATIVE FLOW-PATH CALCULATION\n")
cat("Reaches successfully processed:",
    length(cumulative_length_m), "\n")
cat("Missing cumulative lengths: 0\n")
cat("Headwater cumulative lengths: Verified\n")


# ------------------------------------------------------------
# 6. IDENTIFY LONGEST HEADWATER-TO-GAGE PATH
# ------------------------------------------------------------

outlet_index <- match(
  terminal_nodes[1],
  node_names
)

longest_path_m <- node_length_m[
  outlet_index
]

longest_path_km <- longest_path_m / 1000

# Confirm that the maximum cumulative length
# occurs at the terminal gage reach.

stopifnot(
  
  abs(
    longest_path_m -
      max(cumulative_length_m)
  ) < 1e-6,
  
  abs(
    longest_path_m -
      cumulative_length_m[gage_reach]
  ) < 1e-6
  
)

# Reconstruct the actual longest path by tracing
# backward from the gage.

path_edges <- integer(0)

current_node <- outlet_index

repeat {
  
  e <- predecessor_edge[current_node]
  
  if (is.na(e)) {
    break
  }
  
  path_edges <- c(
    path_edges,
    e
  )
  
  current_node <- from_index[e]
  
}

# Reverse the traced path into downstream order.

path_edges <- rev(path_edges)

longest_path_reaches <- edges$reach_id[
  path_edges
]

longest_path_headwater <- (
  longest_path_reaches[1]
)

longest_path_headwater_node <- (
  node_names[current_node]
)

# Independently verify the reconstructed length.

reconstructed_length_m <- sum(
  edges$length_m[path_edges]
)

stopifnot(
  
  length(path_edges) > 0,
  
  longest_path_headwater_node %in%
    headwater_nodes,
  
  tail(longest_path_reaches, 1) == 8852,
  
  abs(
    reconstructed_length_m -
      longest_path_m
  ) < 1e-6
  
)

# Verify continuity between successive reaches
# along the reconstructed longest path.

if (length(path_edges) > 1L) {
  
  stopifnot(
    all(
      edges$to[head(path_edges, -1)] ==
        edges$from[tail(path_edges, -1)]
    )
  )
  
}

cat("\nLONGEST NETWORK FLOW PATH\n")
cat("Headwater node:", longest_path_headwater_node, "\n")
cat("Headwater reach:", longest_path_headwater, "\n")
cat("Terminal reach:", tail(longest_path_reaches, 1), "\n")
cat("Number of reaches in longest path:",
    length(path_edges), "\n")
cat("Longest flow path (m):",
    round(longest_path_m, 3), "\n")
cat("Longest flow path (km):",
    round(longest_path_km, 4), "\n")
cat("Path continuity: Verified\n")


# ------------------------------------------------------------
# 7. ESTABLISH REFERENCE TRAVEL TIME
# ------------------------------------------------------------

# Retrieve the previously verified observed
# rainfall-to-discharge peak lag from the event data.
#
# The observed lag is used as a reference timing
# assumption, not a measured physical channel
# travel time.

event <- read.csv(event_file)

storm <- event[event$in_event, ]

storm <- storm[
  order(storm$elapsed_hr),
]

stopifnot(
  nrow(storm) == 38L,
  all(storm$elapsed_hr == 0:37),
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

cat("\nOBSERVED EVENT TIMING\n")
cat("Rainfall peak:",
    storm$time[rainfall_peak], "\n")
cat("Discharge peak:",
    storm$time[discharge_peak], "\n")
cat("Observed peak-to-peak lag (hr):",
    reference_time_hr, "\n")


# ------------------------------------------------------------
# 8. ESTIMATE EFFECTIVE TRAVEL-TIME COEFFICIENT
# ------------------------------------------------------------

# alpha = Reference travel time / Longest path length
#
# Units: hours per meter
#
# This is a model timing assumption.
# It is not a measured physical flow velocity.

alpha <- (
  reference_time_hr /
    longest_path_m
)

stopifnot(
  is.finite(alpha),
  alpha > 0
)

# Individual reach travel times.

network$travel_time_hr <- (
  alpha * network$length_m
)

# Cumulative travel times.
#
# For a constant positive alpha, multiplying
# cumulative path lengths by alpha is equivalent
# to accumulating individual reach travel times
# using the maximum upstream arrival rule.

network$cumulative_travel_time_hr <- (
  alpha * network$cumulative_length_m
)

# Verify the longest cumulative travel time.

maximum_cumulative_time_hr <- max(
  network$cumulative_travel_time_hr
)

stopifnot(
  
  all(network$travel_time_hr > 0),
  
  all(
    network$cumulative_travel_time_hr > 0
  ),
  
  abs(
    maximum_cumulative_time_hr -
      reference_time_hr
  ) < 1e-8
  
)

cat("\n============================================\n")
cat("EFFECTIVE TRAVEL-TIME ANALYSIS\n")
cat("============================================\n")

cat(
  "Observed rainfall-to-discharge lag (hr):",
  reference_time_hr, "\n"
)

cat(
  "Longest network path (m):",
  round(longest_path_m, 3), "\n"
)

cat(
  "Longest network path (km):",
  round(longest_path_km, 4), "\n"
)

cat(
  "Effective travel-time coefficient (hr/m):",
  format(alpha, digits = 15, scientific = TRUE),
  "\n"
)

cat(
  "Effective travel-time coefficient (hr/km):",
  round(alpha * 1000, 6), "\n"
)

cat(
  "Maximum cumulative travel time (hr):",
  maximum_cumulative_time_hr, "\n"
)

cat(
  "Gage cumulative travel time (hr):",
  network$cumulative_travel_time_hr[gage_reach],
  "\n"
)

cat("\nINDIVIDUAL REACH TRAVEL TIMES (hours)\n")

print(
  summary(network$travel_time_hr)
)

cat("\nCUMULATIVE REACH TRAVEL TIMES (hours)\n")

print(
  summary(network$cumulative_travel_time_hr)
)


# ------------------------------------------------------------
# 9. EVALUATE HOURLY ROUNDING
# ------------------------------------------------------------

# Examine the consequences of rounding individual
# reach travel times before cumulative routing.
#
# This is a diagnostic comparison only.
# Fractional travel times remain unchanged.

zero_rounded_reaches <- sum(
  round(network$travel_time_hr) == 0
)

zero_rounded_percent <- (
  100 * zero_rounded_reaches /
    nrow(network)
)

cat("\nHOURLY ROUNDING DIAGNOSTIC\n")

cat(
  "Individual reach times rounding to zero hours:",
  zero_rounded_reaches, "\n"
)

cat(
  "Percentage of individual reach times rounding to zero:",
  round(zero_rounded_percent, 2), "%\n"
)

cat(
  "Fractional travel times retained:",
  "TRUE\n"
)


# ------------------------------------------------------------
# 10. VISUALIZE LONGEST NETWORK PATH
# ------------------------------------------------------------

# This is a diagnostic map in the RStudio Plots pane.
# No image file is exported.
#
# This is not yet the static pulse-state plot
# required for the final Phase 5 checkpoint.

path_geometry <- reaches[
  match(
    longest_path_reaches,
    reaches$reach_id
  ),
]

headwater_geometry <- reaches[
  reaches$reach_id == longest_path_headwater,
]

plot(
  st_geometry(reaches),
  col = "grey80",
  lwd = 0.4,
  main = "Van Duzen River - Longest Network Flow Path",
  axes = FALSE
)

plot(
  st_geometry(path_geometry),
  add = TRUE,
  col = "#285C86",
  lwd = 2.5
)

plot(
  st_geometry(headwater_geometry),
  add = TRUE,
  col = "#D49B32",
  lwd = 4
)

plot(
  st_geometry(gage),
  add = TRUE,
  col = "#C44E45",
  pch = 19,
  cex = 1.5
)

legend(
  "bottomleft",
  legend = c(
    "Synthetic stream network",
    "Longest flow path",
    "Originating headwater reach",
    "Discharge gage"
  ),
  col = c(
    "grey80",
    "#285C86",
    "#D49B32",
    "#C44E45"
  ),
  lwd = c(1, 2.5, 4, NA),
  pch = c(NA, NA, NA, 19),
  bty = "n",
  cex = 0.85
)

title(
  sub = paste0(
    "Longest connected flow path: ",
    round(longest_path_km, 2),
    " km | Reference travel time: ",
    reference_time_hr,
    " hours"
  )
)


# ------------------------------------------------------------
# 11. CHECKPOINT
# ------------------------------------------------------------

cat("\n============================================\n")
cat("PHASE 5.1 ANALYSIS COMPLETE\n")
cat("============================================\n")

cat("Directed network topology: Verified\n")
cat("Topological ordering: Verified\n")
cat("Longest connected flow path: Verified\n")
cat("Proposed coefficient: Calculated\n")
cat("Cumulative timing: Verified\n")
cat("Hourly rounding diagnostic: Complete\n")
cat("Diagnostic network map: Generated\n")

cat("\nNo source files modified.\n")
cat("No additional data files generated.\n")
cat("No subfolders created.\n")
cat("No final pulse-routing table generated yet.\n")
