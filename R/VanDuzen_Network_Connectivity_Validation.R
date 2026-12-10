
# ============================================================
# VAN DUZEN FINAL PROJECT
# Directed stream network connectivity validation
# ============================================================

if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph")
}

library(sf)
library(igraph)

# ------------------------------------------------------------
# 1. IMPORT NETWORK
# ------------------------------------------------------------

folder <- getwd()

gpkg <- file.path(
  "data",
  "Van_Duzen_Final_Project.gpkg"
)

reaches <- st_read(gpkg, layer = "reaches", quiet = TRUE)
gage <- st_read(gpkg, layer = "gage", quiet = TRUE)

attributes <- st_drop_geometry(reaches)

outlet_node <- "9167"
outlet_reach <- 8852

# ------------------------------------------------------------
# 2. CONSTRUCT DIRECTED NETWORK
# ------------------------------------------------------------

edges <- data.frame(
  from = as.character(attributes$from_node),
  to = as.character(attributes$to_node),
  reach_id = attributes$reach_id,
  length_m = attributes$length_m
)

network <- graph_from_data_frame(
  edges,
  directed = TRUE
)

cat("\nNETWORK INVENTORY\n")
cat("Reaches:", ecount(network), "\n")
cat("Unique nodes:", vcount(network), "\n")

# ------------------------------------------------------------
# 3. CHECK FOR CIRCULAR FLOW PATHS
# ------------------------------------------------------------

cat("\nCIRCULAR FLOW CHECK\n")

cat(
  "Directed acyclic graph:",
  is_dag(network),
  "\n"
)

cat(
  "Self-loop reaches:",
  sum(edges$from == edges$to),
  "\n"
)

# ------------------------------------------------------------
# 4. IDENTIFY HEADWATER AND TERMINAL NODES
# ------------------------------------------------------------

headwater_nodes <- names(
  which(degree(network, mode = "in") == 0)
)

terminal_nodes <- names(
  which(degree(network, mode = "out") == 0)
)

headwater_reaches <- edges$reach_id[
  edges$from %in% headwater_nodes
]

cat("\nHEADWATERS AND OUTLETS\n")

cat(
  "Headwater nodes:",
  length(headwater_nodes),
  "\n"
)

cat(
  "Headwater reaches:",
  length(headwater_reaches),
  "\n"
)

cat(
  "Terminal nodes:",
  length(terminal_nodes),
  "\n"
)

cat("Terminal node IDs:\n")
print(terminal_nodes)

# Check for nodes with multiple downstream reaches.

cat(
  "Nodes with multiple downstream reaches:",
  sum(degree(network, mode = "out") > 1),
  "\n"
)

# ------------------------------------------------------------
# 5. CHECK CONNECTED COMPONENTS
# ------------------------------------------------------------

network_components <- components(
  network,
  mode = "weak"
)

cat("\nNETWORK COMPONENTS\n")

cat(
  "Connected components:",
  network_components$no,
  "\n"
)

cat(
  "Largest component (nodes):",
  max(network_components$csize),
  "\n"
)

# ------------------------------------------------------------
# 6. CHECK DOWNSTREAM ACCESS TO THE GAGE
# ------------------------------------------------------------

stopifnot(outlet_node %in% V(network)$name)

# Trace backward from the outlet to identify
# all upstream nodes capable of reaching it.

upstream_nodes <- as_ids(
  subcomponent(
    network,
    v = outlet_node,
    mode = "in"
  )
)

reaches_connected_to_gage <- (
  edges$from %in% upstream_nodes &
    edges$to %in% upstream_nodes
)

disconnected_reaches <- reaches[
  !reaches_connected_to_gage,
  ,
  drop = FALSE
]

cat("\nGAGE CONNECTIVITY\n")

cat(
  "Reaches connected to gage:",
  sum(reaches_connected_to_gage),
  "\n"
)

cat(
  "Reaches not connected to gage:",
  nrow(disconnected_reaches),
  "\n"
)

cat(
  "Percentage connected:",
  round(100 * mean(reaches_connected_to_gage), 4),
  "%\n"
)

if (nrow(disconnected_reaches) > 0) {
  
  cat("\nDisconnected reach attributes:\n")
  
  print(
    head(
      st_drop_geometry(disconnected_reaches),
      20
    )
  )
}

# ------------------------------------------------------------
# 7. VERIFY OUTLET REACH LOCATION
# ------------------------------------------------------------

outlet_feature <- reaches[
  reaches$reach_id == outlet_reach,
  ,
  drop = FALSE
]

stopifnot(nrow(outlet_feature) == 1L)

cat("\nOUTLET REACH\n")

print(
  st_drop_geometry(outlet_feature)[
    c("reach_id", "from_node", "to_node",
      "strahler_order", "length_m")
  ]
)

# Check distance between the downstream
# endpoint of the outlet reach and the gage.

outlet_parts <- st_cast(
  st_geometry(outlet_feature),
  "LINESTRING"
)

if (length(outlet_parts) == 1L) {
  
  coords <- st_coordinates(outlet_parts)
  
  outlet_endpoint <- st_sfc(
    st_point(
      as.numeric(
        coords[nrow(coords), c("X", "Y")]
      )
    ),
    crs = st_crs(reaches)
  )
  
  gage_distance <- st_distance(
    outlet_endpoint,
    st_geometry(st_transform(gage, st_crs(reaches)))
  )
  
  cat(
    "Outlet endpoint distance from gage:",
    as.numeric(gage_distance),
    "meters\n"
  )
  
} else {
  
  cat("Outlet reach has multiple geometry parts.\n")
}

# ------------------------------------------------------------
# 8. VISUALIZE CONNECTIVITY
# ------------------------------------------------------------

plot(
  st_geometry(reaches),
  col = "steelblue",
  lwd = 0.4,
  main = "Van Duzen River - Network Connectivity"
)

if (nrow(disconnected_reaches) > 0) {
  
  plot(
    st_geometry(disconnected_reaches),
    add = TRUE,
    col = "orange",
    lwd = 2
  )
}

plot(
  st_geometry(st_transform(gage, st_crs(reaches))),
  add = TRUE,
  col = "red",
  pch = 19,
  cex = 1.5
)

legend(
  "topright",
  legend = c(
    "Network reaches",
    "Disconnected reaches",
    "Discharge gage"
  ),
  col = c("steelblue", "orange", "red"),
  lwd = c(1, 2, NA),
  pch = c(NA, NA, 19),
  bty = "n"
)

cat("\nCONNECTIVITY VALIDATION FINISHED\n")
