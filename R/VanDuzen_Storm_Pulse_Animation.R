
# ============================================================
# SDSU GEOG 576 | FALL 2026
# GRADUATE ADVANCED HYDROLOGY GIS PROJECT
#
# STORM PULSE THROUGH A SYNTHETIC STREAM NETWORK
# VAN DUZEN RIVER WATERSHED
#
# Author: Jacob Bates
#
# PHASE 6: SYNCHRONIZED THREE-PANEL ANIMATION
#
# ============================================================
#
# PURPOSE
#
# This script produces a synchronized animation of the
# modeled propagation of a storm pulse through a synthetic
# stream network within the gage-delineated Van Duzen River
# watershed in northern California.
#
# The animation combines three complementary components:
#
#   Panel 1:
#     Spatial visualization of lagged effective precipitation
#     throughout the synthetic stream network.
#
#   Panel 2:
#     Observed discharge at USGS streamgage 11478500.
#
#   Panel 3:
#     Observed hourly precipitation at the California Data
#     Exchange Center Bridgeville station (BGV).
#
# All three panels use a common hourly UTC timestamp.
#
#
# SCIENTIFIC METHODOLOGY
#
# Effective precipitation is represented using one basin-wide
# runoff coefficient applied to observed hourly precipitation.
#
# The effective precipitation signal is translated through
# the network according to previously calculated cumulative
# length-based travel times.
#
# Stream color represents the intensity of the lagged
# effective precipitation signal in millimeters per hour.
#
# Stream line width represents Strahler stream order.
#
# The animation does not calculate physical flow velocity,
# channel depth, inundation, or reach-scale discharge.
#
# No modeled discharge hydrograph is generated.
#
#
# ANALYTICAL EVENT PERIOD
#
# Start: January 17, 2016, 09:00 UTC
# End:   January 18, 2016, 22:00 UTC
#
# The full analytical event and associated routing records
# are retained in the input datasets.
#
#
# ANIMATION VISUALIZATION PERIOD
#
# Start: January 17, 2016, 09:00 UTC
# End:   January 18, 2016, 17:00 UTC
#
# The visualization period encompasses the observed storm
# precipitation, peak observed discharge, and complete
# propagation of the positive modeled storm-pulse signal.
#
# The complete routing dataset is inspected to confirm that
# the visualization period does not exclude any positive
# modeled pulse values.
#
#
# INPUT DATASETS
#
# Van_Duzen_Final_Project.gpkg
#   Validated spatial stream network, discharge gage,
#   and watershed boundary.
#
# VanDuzen_Network_Pulse_Routing.csv
#   Previously calculated hourly reach-level pulse states.
#
# VanDuzen_January_2016_Hourly_Event_Data.csv
#   Observed hourly precipitation and discharge.
#
# event_with_effective_precipitation.csv
#   Calculated basin-wide effective precipitation.
#
#
# PERMANENT OUTPUT
#
# VanDuzen_Storm_Pulse_Animation.mp4
#
# Video dimensions: 1920 x 1080 pixels
# Frame rate:       2 frames per second
# Scientific states: 33 hourly frames
# Expected duration: 16.5 seconds
# Video codec:      H.264
#
# Individual animation frames are stored temporarily and
# removed following successful video production.
#
# Original input datasets remain unchanged.
# ============================================================


# ------------------------------------------------------------
# 1. INSTALL AND LOAD REQUIRED R PACKAGES
# ------------------------------------------------------------

packages <- c(
  
  "sf",
  
  "ggplot2",
  
  "data.table",
  
  "scales",
  
  "patchwork",
  
  "ggspatial",
  
  "cowplot",
  
  "ragg",
  
  "av"
  
)


# Install packages only when they are not already available
# in the current R environment.

for (pkg in packages) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    
    install.packages(
      
      pkg,
      
      dependencies = NA
      
    )
    
  }
  
}


# Load required packages.

library(sf)

library(ggplot2)

library(data.table)

library(scales)

library(patchwork)

library(ggspatial)

library(cowplot)

library(ragg)

library(av)


# ------------------------------------------------------------
# 2. ESTABLISH PROJECT WORKING DIRECTORY
# ------------------------------------------------------------

# Execute from the repository root in RStudio.

folder <- getwd()

stopifnot(dir.exists("data"))
stopifnot(dir.exists("outputs"))

# Define input filenames.

gpkg <- file.path("data",
  "Van_Duzen_Final_Project.gpkg")

routing_file <- file.path("data",
  "VanDuzen_Network_Pulse_Routing.csv")

event_file <- file.path("data",
  "VanDuzen_January_2016_Hourly_Event_Data.csv")

effective_file <- file.path("data",
  "event_with_effective_precipitation.csv")

# Define the permanent animation output.

animation_output <- file.path("outputs",
  "VanDuzen_Storm_Pulse_Animation.mp4")


# Confirm that all required input datasets exist.

required_files <- c(
  
  gpkg,
  
  routing_file,
  
  event_file,
  
  effective_file
  
)

missing_files <- required_files[
  
  !file.exists(required_files)
  
]

if (length(missing_files) > 0) {
  
  stop(
    
    paste(
      
      "Required input files are missing:",
      
      paste(
        
        missing_files,
        
        collapse = ", "
        
      )
      
    )
    
  )
  
}


cat("\n============================================================\n")

cat("PHASE 6: SYNCHRONIZED STORM-PULSE ANIMATION\n")

cat("============================================================\n")

cat("\nWorking directory:\n")

cat(getwd(), "\n")

cat("\nRequired input files: Verified\n")


# ------------------------------------------------------------
# 3. IMPORT AND VALIDATE SPATIAL DATA
# ------------------------------------------------------------

# Import the synthetic stream network.

reaches <- st_read(
  
  gpkg,
  
  layer = "reaches",
  
  quiet = TRUE
  
)


# Import the USGS discharge gage.

gage <- st_read(
  
  gpkg,
  
  layer = "gage",
  
  quiet = TRUE
  
)


# Import the gage-delineated watershed boundary.

boundary <- st_read(
  
  gpkg,
  
  layer = "watershed_boundary",
  
  quiet = TRUE
  
)


# Confirm that the spatial stream network contains the
# required identifying and topological attributes.

required_reach_fields <- c(
  
  "reach_id",
  
  "from_node",
  
  "to_node",
  
  "strahler_order",
  
  "length_m"
  
)


stopifnot(
  
  all(
    
    required_reach_fields %in%
      
      names(reaches)
    
  ),
  
  nrow(reaches) == 33828L,
  
  nrow(gage) == 1L,
  
  !anyNA(reaches$reach_id),
  
  !anyNA(reaches$from_node),
  
  !anyNA(reaches$to_node),
  
  !anyNA(reaches$strahler_order),
  
  !anyNA(reaches$length_m),
  
  !anyDuplicated(reaches$reach_id),
  
  all(
    
    reaches$strahler_order %in% 1:8
    
  ),
  
  all(
    
    is.finite(reaches$length_m)
    
  ),
  
  all(
    
    reaches$length_m > 0
    
  )
  
)


# Confirm that the spatial layers contain nonempty,
# valid geometries.

stopifnot(
  
  !any(st_is_empty(reaches)),
  
  !any(st_is_empty(gage)),
  
  !any(st_is_empty(boundary)),
  
  all(st_is_valid(reaches)),
  
  all(st_is_valid(gage)),
  
  all(st_is_valid(boundary))
  
)


# Confirm that all spatial datasets use the same projected
# coordinate reference system.
#
# EPSG 26910:
# NAD83 / UTM Zone 10N
#
# Projected coordinates are measured in meters.

stopifnot(
  
  st_crs(reaches)$epsg == 26910,
  
  st_crs(reaches) == st_crs(gage),
  
  st_crs(reaches) == st_crs(boundary)
  
)


# Combine all watershed boundary features into one basin
# geometry for cartographic visualization and area calculation.

basin <- st_union(
  
  st_geometry(boundary)
  
)

basin_sf <- st_sf(
  
  geometry = basin
  
)


# Calculate watershed area directly from the dissolved
# projected basin geometry.
#
# One square kilometer equals 1,000,000 square meters.

watershed_area_m2 <- as.numeric(
  
  st_area(basin)
  
)

watershed_area_km2 <- watershed_area_m2 / 1e6


# Confirm agreement with the previously established
# gage-delineated watershed area.

stopifnot(
  
  length(watershed_area_km2) == 1L,
  
  is.finite(watershed_area_km2),
  
  watershed_area_km2 > 0,
  
  abs(
    
    watershed_area_km2 - 572.8117
    
  ) < 0.01
  
)


# Format the watershed area for the animation subtitle.
#
# The underlying area calculation retains full precision.

watershed_area_label <- paste0(
  
  formatC(
    
    watershed_area_km2,
    
    format = "f",
    
    digits = 2
    
  ),
  
  " km\u00B2"
  
)


# Represent Strahler stream order as a categorical variable
# so that all eight classes retain fixed graphical widths.

reaches$order_factor <- factor(
  
  reaches$strahler_order,
  
  levels = 1:8
  
)


# Arrange stream geometries from lower to higher Strahler
# order so that higher-order channels are drawn above
# lower-order tributaries.

reaches <- reaches[
  
  order(
    
    reaches$strahler_order,
    
    reaches$reach_id
    
  ),
  
]


# Record the validated spatial feature count.

n_reaches <- nrow(reaches)


cat("\nSPATIAL DATA VALIDATION\n")

cat("Total reaches:", n_reaches, "\n")

cat("Strahler order range: 1-8\n")

cat("Gage features:", nrow(gage), "\n")

cat("Coordinate reference system: EPSG 26910\n")

cat(
  
  "Watershed area (km2):",
  
  round(watershed_area_km2, 4),
  
  "\n"
  
)

cat("Spatial geometries: Verified\n")


# ------------------------------------------------------------
# 4. IMPORT AND VALIDATE NETWORK ROUTING RESULTS
# ------------------------------------------------------------

# The routing dataset contains the previously calculated
# modeled pulse state for each stream reach and hourly
# timestamp.
#
# No network routing calculations are repeated during
# animation production.

routing <- data.table::fread(
  
  routing_file,
  
  showProgress = TRUE
  
)


# Confirm the presence of all required routing attributes.

required_routing_fields <- c(
  
  "time",
  
  "reach_id",
  
  "strahler_order",
  
  "cumulative_travel_time_hr",
  
  "source_time",
  
  "pulse_value",
  
  "lookup_delay_hr",
  
  "pulse_state"
  
)


stopifnot(
  
  all(
    
    required_routing_fields %in%
      
      names(routing)
    
  ),
  
  nrow(routing) == 1657572L,
  
  !anyNA(
    
    routing[, ..required_routing_fields]
    
  ),
  
  all(
    
    is.finite(routing$pulse_value)
    
  ),
  
  all(
    
    routing$pulse_value >= 0
    
  ),
  
  all(
    
    routing$strahler_order %in% 1:8
    
  ),
  
  all(
    
    is.finite(
      
      routing$cumulative_travel_time_hr
      
    )
    
  ),
  
  all(
    
    routing$cumulative_travel_time_hr > 0
    
  ),
  
  all(
    
    routing$lookup_delay_hr >= 0
    
  ),
  
  all(
    
    routing$lookup_delay_hr ==
      
      round(
        
        routing$cumulative_travel_time_hr
        
      )
    
  )
  
)


# Convert timestamps to a consistent POSIXct UTC
# representation.
#
# data.table may automatically recognize ISO timestamps
# during CSV import. The function accommodates both
# character timestamps and recognized POSIXct timestamps.

parse_utc <- function(x) {
  
  if (inherits(x, "POSIXt")) {
    
    return(
      
      as.POSIXct(
        
        as.numeric(x),
        
        origin = "1970-01-01",
        
        tz = "UTC"
        
      )
      
    )
    
  }
  
  
  x <- as.character(x)
  
  x <- sub(
    
    "T",
    
    " ",
    
    x,
    
    fixed = TRUE
    
  )
  
  x <- sub(
    
    "(Z|\\+00:00| UTC)$",
    
    "",
    
    x
    
  )
  
  
  as.POSIXct(
    
    x,
    
    format = "%Y-%m-%d %H:%M:%S",
    
    tz = "UTC"
    
  )
  
}


# Parse routing timestamps.

routing[, UTC := parse_utc(time)]


stopifnot(
  
  !anyNA(routing$UTC)
  
)


# Confirm that every reach-time combination is unique.

stopifnot(
  
  data.table::uniqueN(
    
    routing,
    
    by = c(
      
      "UTC",
      
      "reach_id"
      
    )
    
  ) == nrow(routing)
  
)


# Confirm that the routing reach identifiers agree exactly
# with the spatial reach identifiers.

stopifnot(
  
  setequal(
    
    unique(routing$reach_id),
    
    reaches$reach_id
    
  )
  
)


# Establish a numeric timestamp key for efficient extraction
# of individual hourly routing states.

routing[, time_key := as.numeric(UTC)]

data.table::setkey(
  
  routing,
  
  time_key
  
)


# Confirm that every hourly routing state contains one
# observation for every spatial reach.

frame_counts <- routing[
  
  ,
  
  .N,
  
  by = time_key
  
]


stopifnot(
  
  nrow(frame_counts) == 49L,
  
  all(
    
    frame_counts$N == n_reaches
    
  )
  
)


# Verify that stream-order classifications remain consistent
# between the spatial network and routing records.

routing_orders <- unique(
  
  routing[
    
    ,
    
    .(
      
      reach_id,
      
      strahler_order
      
    )
    
  ]
  
)


stopifnot(
  
  nrow(routing_orders) == n_reaches
  
)


order_match <- match(
  
  reaches$reach_id,
  
  routing_orders$reach_id
  
)


stopifnot(
  
  !anyNA(order_match),
  
  all(
    
    reaches$strahler_order ==
      
      routing_orders$strahler_order[
        
        order_match
        
      ]
    
  )
  
)


cat("\nROUTING DATA VALIDATION\n")

cat(
  
  "Total routing records:",
  
  nrow(routing),
  
  "\n"
  
)

cat("Complete routing states: 49\n")

cat("Required routing fields: Verified\n")

cat("Unique reach-time combinations: Verified\n")

cat("Reach identifiers: Verified\n")

cat("Stream-order classifications: Verified\n")

cat(
  
  "Records per hourly routing state:",
  
  n_reaches,
  
  "\n"
  
)


# ------------------------------------------------------------
# 5. ESTABLISH COMPLETE ROUTING TIME INDEX
# ------------------------------------------------------------

# Retain the complete temporal extent of the existing
# network routing dataset for validation.
#
# This full time index remains separate from the shorter
# animation visualization period.

full_routing_times <- as.POSIXct(
  
  sort(
    
    unique(
      
      routing$time_key
      
    )
    
  ),
  
  origin = "1970-01-01",
  
  tz = "UTC"
  
)

n_full_routing_frames <- length(
  
  full_routing_times
  
)

full_routing_start <- min(
  
  full_routing_times
  
)

full_routing_end <- max(
  
  full_routing_times
  
)


# Confirm the expected complete routing period.

expected_routing_start <- as.POSIXct(
  
  "2016-01-17 09:00:00",
  
  tz = "UTC"
  
)

expected_routing_end <- as.POSIXct(
  
  "2016-01-19 09:00:00",
  
  tz = "UTC"
  
)


stopifnot(
  
  n_full_routing_frames == 49L,
  
  full_routing_start == expected_routing_start,
  
  full_routing_end == expected_routing_end,
  
  all(
    
    as.numeric(
      
      diff(full_routing_times),
      
      units = "hours"
      
    ) == 1
    
  )
  
)


cat("\nCOMPLETE ROUTING TIME INDEX\n")

cat(
  
  "First routing timestamp:",
  
  format(
    
    full_routing_start,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Final routing timestamp:",
  
  format(
    
    full_routing_end,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Complete hourly routing states:",
  
  n_full_routing_frames,
  
  "\n"
  
)

cat("Temporal interval: 1 hour\n")

cat("Time zone: UTC\n")


# ------------------------------------------------------------
# 6. IMPORT OBSERVED PRECIPITATION AND DISCHARGE
# ------------------------------------------------------------

# Import the prepared hourly hydrological observations.
#
# Precipitation represents observed hourly rainfall depth.
#
# Discharge represents observed streamflow measured at
# USGS streamgage 11478500.

observations <- read.csv(
  
  event_file,
  
  stringsAsFactors = FALSE
  
)


required_observation_fields <- c(
  
  "time",
  
  "precip_mm",
  
  "discharge_m3s",
  
  "elapsed_hr",
  
  "in_event"
  
)


stopifnot(
  
  all(
    
    required_observation_fields %in%
      
      names(observations)
    
  )
  
)


# Parse observed timestamps.

observations$UTC <- parse_utc(
  
  observations$time
  
)


# Arrange all observations chronologically.

observations <- observations[
  
  order(observations$UTC),
  
]


# Confirm data completeness and physical validity.

stopifnot(
  
  !anyNA(observations$UTC),
  
  !anyDuplicated(observations$UTC),
  
  all(
    
    is.finite(
      
      observations$precip_mm
      
    )
    
  ),
  
  all(
    
    is.finite(
      
      observations$discharge_m3s
      
    )
    
  ),
  
  all(
    
    observations$precip_mm >= 0
    
  ),
  
  all(
    
    observations$discharge_m3s >= 0
    
  ),
  
  !anyNA(observations$in_event),
  
  all(
    
    observations$in_event %in%
      
      c(TRUE, FALSE)
    
  )
  
)


# Isolate the complete selected analytical storm.
#
# This operation is performed before establishing the
# shorter animation visualization period.

storm <- observations[
  
  observations$in_event == TRUE,
  
]


# Confirm the established analytical event duration.

event_start <- min(
  
  storm$UTC
  
)

event_end <- max(
  
  storm$UTC
  
)

event_duration_hr <- as.numeric(
  
  difftime(
    
    event_end,
    
    event_start,
    
    units = "hours"
    
  )
  
)


stopifnot(
  
  nrow(storm) == 38L,
  
  event_start == as.POSIXct(
    
    "2016-01-17 09:00:00",
    
    tz = "UTC"
    
  ),
  
  event_end == as.POSIXct(
    
    "2016-01-18 22:00:00",
    
    tz = "UTC"
    
  ),
  
  event_duration_hr == 37,
  
  all(
    
    storm$elapsed_hr == 0:37
    
  ),
  
  all(
    
    as.numeric(
      
      diff(storm$UTC),
      
      units = "hours"
      
    ) == 1
    
  )
  
)


# Confirm the complete selected storm precipitation depth.

total_observed_precip_mm <- sum(
  
  storm$precip_mm
  
)


stopifnot(
  
  abs(
    
    total_observed_precip_mm - 86.36
    
  ) < 1e-6
  
)


cat("\nOBSERVED HYDROLOGICAL DATA\n")

cat(
  
  "Complete analytical event observations:",
  
  nrow(storm),
  
  "\n"
  
)

cat(
  
  "Analytical event start:",
  
  format(
    
    event_start,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Analytical event end:",
  
  format(
    
    event_end,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Elapsed analytical event duration:",
  
  event_duration_hr,
  
  "hours\n"
  
)

cat(
  
  "Total observed event precipitation (mm):",
  
  round(
    
    total_observed_precip_mm,
    
    4
    
  ),
  
  "\n"
  
)

cat("Missing selected-event observations: None\n")

cat("Hourly observation alignment: Verified\n")


# ------------------------------------------------------------
# 7. IMPORT AND VALIDATE EFFECTIVE PRECIPITATION
# ------------------------------------------------------------

# Import the previously calculated basin-wide effective
# precipitation series.
#
# Effective precipitation is not recalculated during the
# production of the animation.
#
# The imported values are used to establish the fixed
# pulse-color scale and verify routing consistency.

effective <- read.csv(
  
  effective_file,
  
  stringsAsFactors = FALSE
  
)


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


# Standardize effective precipitation timestamps.

effective$UTC <- parse_utc(
  
  effective$time
  
)


# Arrange observations chronologically.

effective <- effective[
  
  order(effective$UTC),
  
]


# Verify effective precipitation values and their agreement
# with the complete selected observational event.

stopifnot(
  
  nrow(effective) == 38L,
  
  !anyNA(
    
    effective[, required_effective_fields]
    
  ),
  
  !anyNA(effective$UTC),
  
  !anyDuplicated(effective$UTC),
  
  all(
    
    as.numeric(effective$UTC) ==
      
      as.numeric(storm$UTC)
    
  ),
  
  all(
    
    abs(
      
      effective$precip_mm -
        
        storm$precip_mm
      
    ) < 1e-8
    
  ),
  
  all(
    
    is.finite(
      
      effective$effective_precipitation_mm
      
    )
    
  ),
  
  all(
    
    effective$effective_precipitation_mm >= 0
    
  ),
  
  all(
    
    effective$effective_precipitation_mm <=
      
      effective$precip_mm + 1e-8
    
  ),
  
  length(
    
    unique(
      
      effective$runoff_coefficient
      
    )
    
  ) == 1L
  
)


# Confirm the established basin-wide runoff coefficient.

runoff_coefficient <- unique(
  
  effective$runoff_coefficient
  
)


stopifnot(
  
  is.finite(runoff_coefficient),
  
  runoff_coefficient >= 0,
  
  runoff_coefficient <= 1,
  
  abs(
    
    runoff_coefficient - 0.691543
    
  ) < 1e-5
  
)


# Verify consistency with the effective precipitation
# equation:
#
# Effective precipitation = C * Observed precipitation
#
# This is an internal validation of the existing effective
# precipitation dataset, not a new runoff calculation.

stopifnot(
  
  max(
    
    abs(
      
      effective$effective_precipitation_mm -
        
        runoff_coefficient *
        
        effective$precip_mm
      
    )
    
  ) < 1e-6
  
)


# Establish the fixed pulse-color limits using the
# full-precision maximum effective precipitation.

peak_effective_mm <- max(
  
  effective$effective_precipitation_mm
  
)

total_effective_mm <- sum(
  
  effective$effective_precipitation_mm
  
)


stopifnot(
  
  abs(
    
    peak_effective_mm - 8.431292
    
  ) < 1e-5,
  
  abs(
    
    max(routing$pulse_value) -
      
      peak_effective_mm
    
  ) < 1e-8,
  
  all(
    
    routing$pulse_value <=
      
      peak_effective_mm + 1e-8
    
  )
  
)


# Confirm the previously calculated maximum cumulative
# network travel time.

maximum_cumulative_time_hr <- max(
  
  routing$cumulative_travel_time_hr
  
)

maximum_lookup_delay_hr <- max(
  
  routing$lookup_delay_hr
  
)


stopifnot(
  
  abs(
    
    maximum_cumulative_time_hr - 11
    
  ) < 1e-8,
  
  maximum_lookup_delay_hr == 11L
  
)


# Verify that the complete routing period extends through
# the analytical event end plus the maximum hourly delay.

stopifnot(
  
  full_routing_start == event_start,
  
  full_routing_end ==
    
    event_end +
    
    maximum_lookup_delay_hr * 3600
  
)


# Independently confirm the consistency of the imported
# routing values with their corresponding source timestamps.
#
# A reach displays the effective precipitation value
# associated with its lagged source time.
#
# Source times outside the selected analytical event
# correspond to zero modeled pulse intensity.

source_keys <- as.numeric(
  
  parse_utc(
    
    routing$source_time
    
  )
  
)


stopifnot(
  
  !anyNA(source_keys),
  
  all(
    
    source_keys ==
      
      routing$time_key -
      
      routing$lookup_delay_hr * 3600
    
  )
  
)


effective_match <- match(
  
  source_keys,
  
  as.numeric(effective$UTC)
  
)


expected_pulse <- numeric(
  
  nrow(routing)
  
)

valid_source <- !is.na(
  
  effective_match
  
)

expected_pulse[valid_source] <-
  
  effective$effective_precipitation_mm[
    
    effective_match[valid_source]
    
  ]


stopifnot(
  
  max(
    
    abs(
      
      routing$pulse_value -
        
        expected_pulse
      
    )
    
  ) < 1e-6
  
)


# Remove temporary validation vectors.

rm(
  
  source_keys,
  
  effective_match,
  
  expected_pulse,
  
  valid_source
  
)

invisible(gc())


cat("\nEFFECTIVE PRECIPITATION AND ROUTING VALIDATION\n")

cat(
  
  "Basin-wide runoff coefficient:",
  
  round(
    
    runoff_coefficient,
    
    6
    
  ),
  
  "\n"
  
)

cat(
  
  "Total effective precipitation (mm):",
  
  round(
    
    total_effective_mm,
    
    4
    
  ),
  
  "\n"
  
)

cat(
  
  "Maximum pulse intensity (mm/hr):",
  
  peak_effective_mm,
  
  "\n"
  
)

cat(
  
  "Maximum cumulative modeled time (hours):",
  
  maximum_cumulative_time_hr,
  
  "\n"
  
)

cat("Effective precipitation values: Verified\n")

cat("Lagged source timestamps: Verified\n")

cat("Complete routing consistency: Verified\n")


# ------------------------------------------------------------
# 8. ESTABLISH THE ANIMATION VISUALIZATION PERIOD
# ------------------------------------------------------------

# Define the common temporal window displayed by all three
# animation panels.
#
# The visualization period is shorter than the complete
# analytical and routing periods.
#
# No input observations or routing records are deleted.
#
# The animation ends after complete propagation of the
# positive modeled effective precipitation signal.

display_start <- as.POSIXct(
  
  "2016-01-17 09:00:00",
  
  tz = "UTC"
  
)

display_end <- as.POSIXct(
  
  "2016-01-18 17:00:00",
  
  tz = "UTC"
  
)


# Determine the final timestamp containing positive observed
# precipitation within the selected analytical event.

positive_precipitation <- storm[
  
  storm$precip_mm > 0,
  
]


stopifnot(
  
  nrow(positive_precipitation) > 0
  
)


last_positive_precip_time <- max(
  
  positive_precipitation$UTC
  
)


# Determine the final timestamp containing positive
# effective precipitation.

positive_effective <- effective[
  
  effective$effective_precipitation_mm > 0,
  
]


stopifnot(
  
  nrow(positive_effective) > 0
  
)


last_positive_effective_time <- max(
  
  positive_effective$UTC
  
)


# Inspect the complete routing dataset to determine the
# number of active reaches at every modeled timestep.

hourly_activity <- routing[
  
  ,
  
  .(
    
    active_reaches = sum(
      
      pulse_value > 0
      
    ),
    
    maximum_pulse = max(
      
      pulse_value
      
    )
    
  ),
  
  by = time_key
  
]


hourly_activity[, UTC := as.POSIXct(
  
  time_key,
  
  origin = "1970-01-01",
  
  tz = "UTC"
  
)]


# Identify the final positive modeled pulse anywhere
# within the synthetic stream network.

positive_routing_hours <- hourly_activity[
  
  active_reaches > 0
  
]


stopifnot(
  
  nrow(positive_routing_hours) > 0
  
)


last_positive_routing_time <- max(
  
  positive_routing_hours$UTC
  
)


# Determine the theoretical latest arrival of the final
# positive effective precipitation value under the maximum
# hourly network delay.

latest_expected_positive_arrival <-
  
  last_positive_effective_time +
  
  maximum_lookup_delay_hr * 3600


# Confirm that the observed final routed arrival agrees
# with the expected maximum-delay arrival.

stopifnot(
  
  last_positive_routing_time ==
    
    latest_expected_positive_arrival
  
)


# Confirm that no positive observed precipitation within
# the selected event occurs after the visualization ends.

omitted_positive_precipitation <- sum(
  
  storm$precip_mm[
    
    storm$UTC > display_end
    
  ]
  
)


# Confirm that no positive modeled pulse occurs outside
# the selected visualization period.

omitted_positive_routing <- routing[
  
  (
    
    UTC < display_start |
      
      UTC > display_end
    
  ) &
    
    pulse_value > 0,
  
  .N
  
]


# Report the temporal validation before applying the
# visualization cutoff.

cat("\nVISUALIZATION WINDOW VALIDATION\n")

cat(
  
  "Final positive observed precipitation:",
  
  format(
    
    last_positive_precip_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Final positive effective precipitation:",
  
  format(
    
    last_positive_effective_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Final positive modeled network pulse:",
  
  format(
    
    last_positive_routing_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Latest expected positive pulse arrival:",
  
  format(
    
    latest_expected_positive_arrival,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Omitted selected-event precipitation (mm):",
  
  omitted_positive_precipitation,
  
  "\n"
  
)

cat(
  
  "Positive routing records outside display period:",
  
  omitted_positive_routing,
  
  "\n"
  
)


# Stop execution if the proposed visualization period
# would exclude any portion of the positive modeled pulse.

if (omitted_positive_routing > 0) {
  
  stop(
    
    "The visualization period excludes positive modeled ",
    
    "pulse values. Review the reported final positive ",
    
    "routing timestamp before rendering the animation."
    
  )
  
}


stopifnot(
  
  display_start == event_start,
  
  display_end <= event_end,
  
  display_end > last_positive_routing_time,
  
  omitted_positive_precipitation == 0,
  
  omitted_positive_routing == 0L
  
)


# Construct the common hourly UTC animation index.

display_times <- seq(
  
  from = display_start,
  
  to = display_end,
  
  by = "hour"
  
)

n_frames <- length(
  
  display_times
  
)

display_duration_hr <- as.numeric(
  
  difftime(
    
    display_end,
    
    display_start,
    
    units = "hours"
    
  )
  
)


# Confirm the intended temporal extent.

stopifnot(
  
  n_frames == 33L,
  
  display_duration_hr == 32,
  
  all(
    
    as.numeric(display_times) %in%
      
      as.numeric(full_routing_times)
    
  ),
  
  all(
    
    as.numeric(
      
      diff(display_times),
      
      units = "hours"
      
    ) == 1
    
  )
  
)


# Establish elapsed event hours.

elapsed_hours <- as.numeric(
  
  difftime(
    
    display_times,
    
    event_start,
    
    units = "hours"
    
  )
  
)


stopifnot(
  
  all(
    
    elapsed_hours == 0:32
    
  )
  
)


# Confirm that the final animation state contains no
# remaining positive modeled pulse values.

final_frame_activity <- hourly_activity[
  
  time_key == as.numeric(display_end),
  
  active_reaches
  
]


stopifnot(
  
  length(final_frame_activity) == 1L,
  
  final_frame_activity == 0L
  
)


cat("\nCOMMON ANIMATION TIME INDEX\n")

cat(
  
  "First animation frame:",
  
  format(
    
    display_start,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Final animation frame:",
  
  format(
    
    display_end,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Elapsed visualization duration:",
  
  display_duration_hr,
  
  "hours\n"
  
)

cat(
  
  "Hourly scientific frames:",
  
  n_frames,
  
  "\n"
  
)

cat(
  
  "Active reaches in final frame:",
  
  final_frame_activity,
  
  "\n"
  
)

cat("Complete positive pulse propagation: Verified\n")


# ------------------------------------------------------------
# 9. PREPARE OBSERVATIONS FOR THE TEMPORAL PANELS
# ------------------------------------------------------------

# Match observed precipitation and discharge to the exact
# common animation timestamps.
#
# The temporal panels display only observations within
# the specified visualization period.

observation_match <- match(
  
  as.numeric(display_times),
  
  as.numeric(observations$UTC)
  
)


stopifnot(
  
  !anyNA(observation_match)
  
)


plot_observations <- observations[
  
  observation_match,
  
]


# Confirm that the temporal panels contain exactly one
# observation for every animation timestamp.

stopifnot(
  
  nrow(plot_observations) == n_frames,
  
  all(
    
    as.numeric(plot_observations$UTC) ==
      
      as.numeric(display_times)
    
  ),
  
  all(
    
    plot_observations$in_event == TRUE
    
  ),
  
  all(
    
    is.finite(
      
      plot_observations$precip_mm
      
    )
    
  ),
  
  all(
    
    is.finite(
      
      plot_observations$discharge_m3s
      
    )
    
  )
  
)


# Confirm that the shorter precipitation display retains
# the complete selected-event precipitation depth.

stopifnot(
  
  abs(
    
    sum(
      
      plot_observations$precip_mm
      
    ) -
      
      total_observed_precip_mm
    
  ) < 1e-8
  
)


cat("\nTEMPORAL PANEL DATA VALIDATION\n")

cat(
  
  "Displayed precipitation observations:",
  
  nrow(plot_observations),
  
  "\n"
  
)

cat(
  
  "Displayed discharge observations:",
  
  nrow(plot_observations),
  
  "\n"
  
)

cat(
  
  "Displayed precipitation total (mm):",
  
  sum(
    
    plot_observations$precip_mm
    
  ),
  
  "\n"
  
)

cat("Common hourly observation alignment: Verified\n")

cat("Complete selected rainfall depth retained: Verified\n")


# ------------------------------------------------------------
# 10. IDENTIFY OBSERVED STORM PEAKS AND LAG TIME
# ------------------------------------------------------------

# Calculate peak observed precipitation and discharge
# from the complete analytical event rather than from
# the shortened visualization period.

rainfall_peak_index <- which.max(
  
  storm$precip_mm
  
)

discharge_peak_index <- which.max(
  
  storm$discharge_m3s
  
)


rainfall_peak_time <- storm$UTC[
  
  rainfall_peak_index
  
]

discharge_peak_time <- storm$UTC[
  
  discharge_peak_index
  
]


rainfall_peak_mm <- storm$precip_mm[
  
  rainfall_peak_index
  
]

discharge_peak_m3s <- storm$discharge_m3s[
  
  discharge_peak_index
  
]


# Calculate the observed rainfall-to-discharge peak lag.
#
# This is the time difference between the maximum hourly
# precipitation and maximum observed discharge.

lag_hr <- as.numeric(
  
  difftime(
    
    discharge_peak_time,
    
    rainfall_peak_time,
    
    units = "hours"
    
  )
  
)


# Confirm consistency with the established storm metrics.

stopifnot(
  
  lag_hr == 11,
  
  abs(
    
    rainfall_peak_mm - 12.192
    
  ) < 1e-6,
  
  abs(
    
    discharge_peak_m3s - 911.0945
    
  ) < 0.001,
  
  rainfall_peak_time == as.POSIXct(
    
    "2016-01-17 14:00:00",
    
    tz = "UTC"
    
  ),
  
  discharge_peak_time == as.POSIXct(
    
    "2016-01-18 01:00:00",
    
    tz = "UTC"
    
  )
  
)


# Confirm that both observed peaks are included within
# the common animation visualization period.

stopifnot(
  
  rainfall_peak_time >= display_start,
  
  rainfall_peak_time <= display_end,
  
  discharge_peak_time >= display_start,
  
  discharge_peak_time <= display_end,
  
  max(
    
    plot_observations$precip_mm
    
  ) == rainfall_peak_mm,
  
  max(
    
    plot_observations$discharge_m3s
    
  ) == discharge_peak_m3s
  
)


cat("\nOBSERVED STORM PEAKS\n")

cat(
  
  "Maximum hourly precipitation (mm/hr):",
  
  rainfall_peak_mm,
  
  "\n"
  
)

cat(
  
  "Rainfall peak:",
  
  format(
    
    rainfall_peak_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Peak observed discharge (m3/s):",
  
  discharge_peak_m3s,
  
  "\n"
  
)

cat(
  
  "Discharge peak:",
  
  format(
    
    discharge_peak_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Observed peak-to-peak lag (hours):",
  
  lag_hr,
  
  "\n"
  
)


# ------------------------------------------------------------
# 11. ESTABLISH CARTOGRAPHIC DESIGN
# ------------------------------------------------------------

# Establish a consistent scientific color palette for
# the network, temporal graphs, cartographic reference
# elements, and document typography.

navy <- "#173650"

secondary_text <- "#53677A"

muted_color <- "#C9CDD2"

boundary_color <- "#8393A1"

basin_fill <- "#F8FAFB"

gage_color <- "#B43D37"

cursor_color <- "#B43D37"

divider_color <- "#DCE4EA"

grid_color <- "#E7EDF2"

precip_color <- "#65B4DE"


# Fixed continuous pulse intensity gradient.
#
# Lighter blue indicates lower positive effective
# precipitation intensity.
#
# Darker blue indicates higher positive effective
# precipitation intensity.

pulse_colors <- c(
  
  "#65B4DE",
  
  "#3895CB",
  
  "#216DA5",
  
  "#174D79",
  
  "#102F53"
  
)


# Establish categorical stream line widths.
#
# Line width represents Strahler stream order and remains
# independent of pulse intensity.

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


# Establish a fixed geographic extent based on the
# watershed bounding box.

bbox <- st_bbox(
  
  basin
  
)


x_span <- as.numeric(
  
  bbox["xmax"] -
    
    bbox["xmin"]
  
)

y_span <- as.numeric(
  
  bbox["ymax"] -
    
    bbox["ymin"]
  
)


# Retain geographic padding around the watershed to
# prevent clipping and provide space for the cartographic
# reference elements.

map_xlim <- c(
  
  as.numeric(bbox["xmin"]) -
    
    x_span * 0.045,
  
  as.numeric(bbox["xmax"]) +
    
    x_span * 0.045
  
)

map_ylim <- c(
  
  as.numeric(bbox["ymin"]) -
    
    y_span * 0.045,
  
  as.numeric(bbox["ymax"]) +
    
    y_span * 0.045
  
)


stopifnot(
  
  all(
    
    is.finite(map_xlim)
    
  ),
  
  all(
    
    is.finite(map_ylim)
    
  ),
  
  diff(map_xlim) > 0,
  
  diff(map_ylim) > 0
  
)


# ------------------------------------------------------------
# 12. ESTABLISH FIXED TEMPORAL GRAPH AXES
# ------------------------------------------------------------

# Both temporal panels use identical horizontal limits.
#
# Half-hour padding prevents clipping of the first and
# final precipitation bars and moving time cursors.

graph_xlim <- c(
  
  display_start - 1800,
  
  display_end + 1800
  
)


# Establish UTC tick positions at 12-hour intervals.

graph_breaks <- seq(
  
  from = display_start,
  
  to = display_end,
  
  by = "12 hours"
  
)


# Explicitly identify the final displayed timestamp.

graph_breaks <- sort(
  
  unique(
    
    c(
      
      graph_breaks,
      
      display_end
      
    )
    
  )
  
)


# Establish a fixed discharge axis with sufficient
# vertical space above the observed peak for the peak
# annotation and rainfall-to-discharge lag bracket.

discharge_upper <- ceiling(
  
  discharge_peak_m3s *
    
    1.35 / 100
  
) * 100


# Establish a fixed precipitation axis with sufficient
# vertical space for the maximum precipitation annotation.

precip_upper <- ceiling(
  
  rainfall_peak_mm *
    
    1.25 / 2
  
) * 2


# Position the lag bracket above the hydrograph.
#
# Its horizontal endpoints correspond exactly to the
# observed precipitation and discharge peak timestamps.

lag_y <- discharge_upper * 0.91


lag_midpoint <- rainfall_peak_time +
  
  as.numeric(
    
    difftime(
      
      discharge_peak_time,
      
      rainfall_peak_time,
      
      units = "secs"
      
    )
    
  ) / 2


# Establish fixed peak annotation positions.

discharge_label_y <- discharge_peak_m3s +
  
  discharge_upper * 0.045

precip_label_y <- rainfall_peak_mm +
  
  precip_upper * 0.045


stopifnot(
  
  lag_y > discharge_peak_m3s,
  
  lag_y + discharge_upper * 0.035 <
    
    discharge_upper,
  
  discharge_label_y < discharge_upper,
  
  precip_label_y < precip_upper
  
)


# ------------------------------------------------------------
# 13. CREATE SHARED TEMPORAL GRAPH THEME
# ------------------------------------------------------------

# Consistent typography, axis styling, and graphical
# spacing establish a common visual structure for
# the precipitation and discharge panels.

graph_theme <- theme_minimal(
  
  base_size = 12
  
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
    
    plot.title = element_text(
      
      color = navy,
      
      face = "bold",
      
      size = 15,
      
      margin = margin(
        
        b = 5
        
      )
      
    ),
    
    plot.subtitle = element_text(
      
      color = secondary_text,
      
      size = 10,
      
      margin = margin(
        
        b = 9
        
      )
      
    ),
    
    axis.title = element_text(
      
      color = navy,
      
      size = 11
      
    ),
    
    axis.text = element_text(
      
      color = secondary_text,
      
      size = 10
      
    ),
    
    axis.line = element_line(
      
      color = boundary_color,
      
      linewidth = 0.35
      
    ),
    
    axis.ticks = element_line(
      
      color = boundary_color,
      
      linewidth = 0.3
      
    ),
    
    panel.grid.major.y = element_line(
      
      color = grid_color,
      
      linewidth = 0.35
      
    ),
    
    panel.grid.major.x = element_blank(),
    
    panel.grid.minor = element_blank(),
    
    plot.margin = margin(
      
      t = 5,
      
      r = 12,
      
      b = 5,
      
      l = 5
      
    )
    
  )


# ------------------------------------------------------------
# 14. CREATE STATIC MAP COMPONENTS
# ------------------------------------------------------------

# The watershed boundary, muted synthetic network,
# geographic extent, and fixed color scale remain
# consistent throughout the animation.
#
# This allows temporal changes in the modeled pulse
# to be interpreted without changes in map scale
# or symbology.

map_base <- ggplot() +
  
  geom_sf(
    
    data = basin_sf,
    
    fill = basin_fill,
    
    color = boundary_color,
    
    linewidth = 0.45
    
  ) +
  
  geom_sf(
    
    data = reaches,
    
    aes(
      
      linewidth = order_factor
      
    ),
    
    color = muted_color,
    
    show.legend = FALSE
    
  ) +
  
  scale_linewidth_manual(
    
    values = order_widths,
    
    drop = FALSE,
    
    guide = "none"
    
  ) +
  
  scale_color_gradientn(
    
    colors = pulse_colors,
    
    limits = c(
      
      0,
      
      peak_effective_mm
      
    ),
    
    guide = "none"
    
  ) +
  
  coord_sf(
    
    crs = st_crs(26910),
    
    xlim = map_xlim,
    
    ylim = map_ylim,
    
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
      
      t = 0,
      
      r = 0,
      
      b = 0,
      
      l = 0
      
    )
    
  )


# ------------------------------------------------------------
# 15. CREATE FIXED NETWORK LEGENDS
# ------------------------------------------------------------

# The network legend communicates three independent
# cartographic components:
#
#   1. Strahler stream order through line width.
#
#   2. Lagged effective precipitation through a
#      continuous blue intensity gradient.
#
#   3. Muted-network and discharge-gage reference
#      symbols.
#
# Legend arrangement and scale remain fixed across
# all animation frames.


# Prepare Strahler stream-order symbols.

order_legend <- data.frame(
  
  order = 1:8,
  
  x = seq(
    
    0.065,
    
    0.935,
    
    length.out = 8
    
  ),
  
  width = unname(
    
    order_widths
    
  )
  
)


# Generate the continuous effective precipitation gradient.

gradient_values <- seq(
  
  0,
  
  peak_effective_mm,
  
  length.out = 300
  
)


gradient_data <- data.frame(
  
  x = seq(
    
    0.025,
    
    0.60,
    
    length.out = length(
      
      gradient_values
      
    )
    
  ),
  
  y = 0.29,
  
  value = gradient_values
  
)


# Establish readable tick values for the fixed
# effective precipitation gradient.

gradient_breaks <- c(
  
  0,
  
  2,
  
  4,
  
  6,
  
  8
  
)


gradient_labels <- data.frame(
  
  x = 0.025 +
    
    gradient_breaks /
    
    peak_effective_mm * 0.575,
  
  y = 0.13,
  
  label = gradient_breaks
  
)


# Assemble the complete network legend.

network_legend <- ggplot() +
  
  # Strahler stream-order legend heading.
  
  annotate(
    
    "text",
    
    x = 0.025,
    
    y = 0.92,
    
    label = "Strahler stream order",
    
    size = 3.8,
    
    color = navy,
    
    fontface = "bold",
    
    hjust = 0
    
  ) +
  
  
  # Stream-width symbols.
  
  geom_segment(
    
    data = order_legend,
    
    aes(
      
      x = x - 0.035,
      
      xend = x + 0.035,
      
      y = 0.73,
      
      yend = 0.73,
      
      linewidth = width
      
    ),
    
    color = "#43576B",
    
    lineend = "round"
    
  ) +
  
  
  # Strahler order labels.
  
  geom_text(
    
    data = order_legend,
    
    aes(
      
      x = x,
      
      y = 0.60,
      
      label = order
      
    ),
    
    color = secondary_text,
    
    size = 3.4
    
  ) +
  
  scale_linewidth_identity() +
  
  
  # Effective precipitation legend heading.
  
  annotate(
    
    "text",
    
    x = 0.025,
    
    y = 0.44,
    
    label = "Lagged effective precipitation (mm/hr)",
    
    size = 3.55,
    
    color = navy,
    
    fontface = "bold",
    
    hjust = 0
    
  ) +
  
  
  # Continuous pulse intensity gradient.
  
  geom_tile(
    
    data = gradient_data,
    
    aes(
      
      x = x,
      
      y = y,
      
      fill = value
      
    ),
    
    width = 0.575 / 299,
    
    height = 0.09
    
  ) +
  
  scale_fill_gradientn(
    
    colors = pulse_colors,
    
    limits = c(
      
      0,
      
      peak_effective_mm
      
    ),
    
    guide = "none"
    
  ) +
  
  
  # Effective precipitation intensity labels.
  
  geom_text(
    
    data = gradient_labels,
    
    aes(
      
      x = x,
      
      y = y,
      
      label = label
      
    ),
    
    color = secondary_text,
    
    size = 3.1
    
  ) +
  
  
  # Muted-network reference symbol.
  
  annotate(
    
    "segment",
    
    x = 0.67,
    
    xend = 0.72,
    
    y = 0.33,
    
    yend = 0.33,
    
    color = muted_color,
    
    linewidth = 1.1,
    
    lineend = "round"
    
  ) +
  
  annotate(
    
    "text",
    
    x = 0.74,
    
    y = 0.33,
    
    label = "No active pulse",
    
    color = navy,
    
    size = 3.2,
    
    hjust = 0
    
  ) +
  
  
  # USGS discharge-gage reference symbol.
  
  annotate(
    
    "point",
    
    x = 0.695,
    
    y = 0.12,
    
    shape = 21,
    
    fill = gage_color,
    
    color = "white",
    
    stroke = 0.5,
    
    size = 3.3
    
  ) +
  
  annotate(
    
    "text",
    
    x = 0.74,
    
    y = 0.12,
    
    label = "USGS gage 11478500",
    
    color = navy,
    
    size = 3.1,
    
    hjust = 0
    
  ) +
  
  
  # Fixed normalized legend coordinates.
  
  coord_cartesian(
    
    xlim = c(
      
      0,
      
      1
      
    ),
    
    ylim = c(
      
      0,
      
      1
      
    ),
    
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
      
      t = 0,
      
      r = 5,
      
      b = 0,
      
      l = 5
      
    )
    
  )


# ------------------------------------------------------------
# 16. CREATE OBSERVED DISCHARGE PANEL
# ------------------------------------------------------------

# The discharge panel represents observed streamflow at
# USGS streamgage 11478500.
#
# The discharge curve is not derived from the modeled
# effective precipitation series.
#
# The fixed lag bracket represents the observed
# rainfall-to-discharge peak time difference.


create_discharge_panel <- function(current_time) {
  
  
  discharge_panel <- ggplot(
    
    plot_observations,
    
    aes(
      
      x = UTC,
      
      y = discharge_m3s
      
    )
    
  ) +
    
    
    # Moving hourly time cursor.
    #
    # The cursor is placed below subsequent annotation
    # layers so that peak markers and text remain legible.
    
    geom_vline(
      
      xintercept = as.numeric(
        
        current_time
        
      ),
      
      color = cursor_color,
      
      linewidth = 0.65
      
    ) +
    
    
    # Observed discharge hydrograph.
    
    geom_line(
      
      color = navy,
      
      linewidth = 0.85
      
    ) +
    
    
    # Maximum observed discharge marker.
    
    annotate(
      
      "point",
      
      x = discharge_peak_time,
      
      y = discharge_peak_m3s,
      
      shape = 21,
      
      fill = navy,
      
      color = "white",
      
      stroke = 0.6,
      
      size = 3.2
      
    ) +
    
    
    # Maximum observed discharge annotation.
    
    annotate(
      
      "text",
      
      x = discharge_peak_time + 2400,
      
      y = discharge_label_y,
      
      label = paste0(
        
        "Peak: ",
        
        sprintf(
          
          "%.2f",
          
          discharge_peak_m3s
          
        ),
        
        " m\u00B3/s"
        
      ),
      
      color = navy,
      
      fontface = "bold",
      
      size = 3.35,
      
      hjust = 0
      
    ) +
    
    
    # Horizontal rainfall-to-discharge lag bracket.
    
    annotate(
      
      "segment",
      
      x = rainfall_peak_time,
      
      xend = discharge_peak_time,
      
      y = lag_y,
      
      yend = lag_y,
      
      color = secondary_text,
      
      linewidth = 0.45
      
    ) +
    
    
    # Left bracket endpoint:
    # observed precipitation peak timestamp.
    
    annotate(
      
      "segment",
      
      x = rainfall_peak_time,
      
      xend = rainfall_peak_time,
      
      y = lag_y -
        
        discharge_upper * 0.025,
      
      yend = lag_y +
        
        discharge_upper * 0.025,
      
      color = secondary_text,
      
      linewidth = 0.45
      
    ) +
    
    
    # Right bracket endpoint:
    # observed discharge peak timestamp.
    
    annotate(
      
      "segment",
      
      x = discharge_peak_time,
      
      xend = discharge_peak_time,
      
      y = lag_y -
        
        discharge_upper * 0.025,
      
      yend = lag_y +
        
        discharge_upper * 0.025,
      
      color = secondary_text,
      
      linewidth = 0.45
      
    ) +
    
    
    # Lag duration label above the bracket.
    
    annotate(
      
      "text",
      
      x = lag_midpoint,
      
      y = lag_y +
        
        discharge_upper * 0.035,
      
      label = paste0(
        
        lag_hr,
        
        "-hour lag"
        
      ),
      
      color = navy,
      
      size = 3.5,
      
      fontface = "bold"
      
    ) +
    
    
    # Fixed shared hourly UTC axis.
    
    scale_x_datetime(
      
      limits = graph_xlim,
      
      breaks = graph_breaks,
      
      date_labels = "%b %d\n%H:%M",
      
      timezone = "UTC",
      
      expand = expansion(
        
        mult = 0
        
      )
      
    ) +
    
    
    # Fixed observed discharge axis.
    
    scale_y_continuous(
      
      limits = c(
        
        0,
        
        discharge_upper
        
      ),
      
      breaks = scales::breaks_pretty(
        
        n = 5
        
      ),
      
      labels = scales::label_comma(),
      
      expand = expansion(
        
        mult = 0
        
      )
      
    ) +
    
    
    # Scientific panel labels.
    
    labs(
      
      title = "2. Observed discharge",
      
      subtitle = paste0(
        
        "USGS streamgage 11478500 | Observed only"
        
      ),
      
      x = NULL,
      
      y = expression(
        
        Discharge~(m^3/s)
        
      )
      
    ) +
    
    graph_theme +
    
    theme(
      
      axis.text.x = element_blank(),
      
      axis.ticks.x = element_blank(),
      
      plot.margin = margin(
        
        t = 0,
        
        r = 12,
        
        b = 10,
        
        l = 5
        
      )
      
    )
  
  
  return(
    
    discharge_panel
    
  )
  
}


# ------------------------------------------------------------
# 17. CREATE OBSERVED PRECIPITATION PANEL
# ------------------------------------------------------------

# The precipitation panel displays actual observed hourly
# precipitation rather than effective precipitation.
#
# Precipitation depths are represented as vertical bars
# corresponding to hourly observation intervals.
#
# The precipitation and discharge panels use identical
# horizontal time limits.

create_precipitation_panel <- function(current_time) {
  
  
  precip_panel <- ggplot(
    
    plot_observations,
    
    aes(
      
      x = UTC,
      
      y = precip_mm
      
    )
    
  ) +
    
    
    # Observed hourly precipitation bars.
    
    geom_col(
      
      fill = precip_color,
      
      color = NA,
      
      width = 3600 * 0.84
      
    ) +
    
    
    # Moving hourly time cursor.
    
    geom_vline(
      
      xintercept = as.numeric(
        
        current_time
        
      ),
      
      color = cursor_color,
      
      linewidth = 0.65
      
    ) +
    
    
    # Maximum observed hourly precipitation marker.
    
    annotate(
      
      "point",
      
      x = rainfall_peak_time,
      
      y = rainfall_peak_mm,
      
      shape = 21,
      
      fill = navy,
      
      color = "white",
      
      stroke = 0.5,
      
      size = 3.0
      
    ) +
    
    
    # Maximum hourly precipitation annotation.
    
    annotate(
      
      "text",
      
      x = rainfall_peak_time + 2400,
      
      y = precip_label_y,
      
      label = paste0(
        
        "Peak: ",
        
        sprintf(
          
          "%.3f",
          
          rainfall_peak_mm
          
        ),
        
        " mm/hr"
        
      ),
      
      size = 3.35,
      
      color = navy,
      
      fontface = "bold",
      
      hjust = 0
      
    ) +
    
    
    # Common hourly UTC axis.
    
    scale_x_datetime(
      
      limits = graph_xlim,
      
      breaks = graph_breaks,
      
      date_labels = "%b %d\n%H:%M",
      
      timezone = "UTC",
      
      expand = expansion(
        
        mult = 0
        
      )
      
    ) +
    
    
    # Fixed precipitation intensity axis.
    
    scale_y_continuous(
      
      limits = c(
        
        0,
        
        precip_upper
        
      ),
      
      breaks = scales::breaks_pretty(
        
        n = 5
        
      ),
      
      expand = expansion(
        
        mult = 0
        
      )
      
    ) +
    
    
    # Scientific panel labels.
    
    labs(
      
      title = "3. Observed hourly precipitation",
      
      subtitle = "CDEC Bridgeville station (BGV)",
      
      x = "Time (UTC)",
      
      y = "Precipitation (mm/hr)"
      
    ) +
    
    graph_theme +
    
    theme(
      
      plot.margin = margin(
        
        t = 8,
        
        r = 12,
        
        b = 3,
        
        l = 5
        
      )
      
    )
  
  
  return(
    
    precip_panel
    
  )
  
}


# ------------------------------------------------------------
# 18. CREATE ONE HOURLY NETWORK PANEL
# ------------------------------------------------------------

# This function extracts the previously calculated
# reach-level storm-pulse values associated with a
# single shared animation timestamp.
#
# The function does not modify the underlying routing
# dataset or perform new routing calculations.

create_network_panel <- function(current_time) {
  
  
  # Convert the current timestamp into the numeric
  # routing lookup key.
  
  current_key <- as.numeric(
    
    current_time
    
  )
  
  
  # Extract exactly one complete hourly routing state.
  
  frame_data <- routing[
    
    .(current_key)
    
  ]
  
  
  # Confirm that the hourly routing state contains
  # exactly one record for every spatial reach.
  
  stopifnot(
    
    nrow(frame_data) == n_reaches,
    
    !anyDuplicated(
      
      frame_data$reach_id
      
    ),
    
    all(
      
      frame_data$time_key ==
        
        current_key
      
    )
    
  )
  
  
  # Match routing values to the spatial stream geometry
  # using unique reach identifiers.
  
  frame_match <- match(
    
    reaches$reach_id,
    
    frame_data$reach_id
    
  )
  
  
  stopifnot(
    
    !anyNA(frame_match)
    
  )
  
  
  # Confirm that the spatial and routing Strahler
  # classifications agree for every reach.
  
  stopifnot(
    
    all(
      
      reaches$strahler_order ==
        
        frame_data$strahler_order[
          
          frame_match
          
        ]
      
    )
    
  )
  
  
  # Construct a temporary spatial copy for the current
  # animation state.
  
  plot_reaches <- reaches
  
  plot_reaches$pulse_value <-
    
    frame_data$pulse_value[
      
      frame_match
      
    ]
  
  
  # Only reaches containing positive modeled effective
  # precipitation are highlighted with the continuous
  # blue pulse gradient.
  
  active_reaches <- plot_reaches[
    
    plot_reaches$pulse_value > 0,
    
  ]
  
  
  # Begin with the complete muted synthetic network.
  
  network_plot <- map_base
  
  
  # Overlay active stream reaches.
  
  if (nrow(active_reaches) > 0) {
    
    network_plot <- network_plot +
      
      geom_sf(
        
        data = active_reaches,
        
        aes(
          
          color = pulse_value,
          
          linewidth = order_factor
          
        ),
        
        show.legend = FALSE
        
      )
    
  }
  
  
  # Draw the discharge gage above the complete
  # synthetic network.
  
  network_plot <- network_plot +
    
    geom_sf(
      
      data = gage,
      
      shape = 21,
      
      fill = gage_color,
      
      color = "white",
      
      stroke = 0.6,
      
      size = 3.8
      
    ) +
    
    
    # Metric scale bar.
    
    ggspatial::annotation_scale(
      
      location = "bl",
      
      width_hint = 0.24,
      
      unit_category = "metric",
      
      style = "bar",
      
      height = grid::unit(
        
        0.13,
        
        "cm"
        
      ),
      
      pad_x = grid::unit(
        
        0.20,
        
        "cm"
        
      ),
      
      pad_y = grid::unit(
        
        0.20,
        
        "cm"
        
      ),
      
      text_cex = 0.80,
      
      line_width = 0.40,
      
      bar_cols = c(
        
        navy,
        
        "white"
        
      )
      
    ) +
    
    
    # True-north arrow.
    
    ggspatial::annotation_north_arrow(
      
      location = "tr",
      
      which_north = "true",
      
      style = ggspatial::north_arrow_orienteering(
        
        fill = c(
          
          navy,
          
          "white"
          
        ),
        
        line_col = navy,
        
        text_col = navy,
        
        text_size = 9
        
      ),
      
      height = grid::unit(
        
        1.0,
        
        "cm"
        
      ),
      
      width = grid::unit(
        
        0.8,
        
        "cm"
        
      ),
      
      pad_x = grid::unit(
        
        0.20,
        
        "cm"
        
      ),
      
      pad_y = grid::unit(
        
        0.20,
        
        "cm"
        
      )
      
    )
  
  
  # Assemble the complete network panel.
  #
  # The panel contains a heading, methodological
  # subtitle, geographic map, and fixed legends.
  #
  # Geographic proportions are preserved by the
  # projected coordinate system.
  
  network_panel <- cowplot::ggdraw() +
    
    cowplot::draw_label(
      
      "1. Modeled network pulse",
      
      x = 0.02,
      
      y = 0.982,
      
      hjust = 0,
      
      vjust = 1,
      
      fontface = "bold",
      
      size = 15,
      
      color = navy
      
    ) +
    
    cowplot::draw_label(
      
      "Length-based effective travel-time model",
      
      x = 0.02,
      
      y = 0.940,
      
      hjust = 0,
      
      vjust = 1,
      
      size = 10,
      
      color = secondary_text
      
    ) +
    
    
    # Geographic stream network.
    
    cowplot::draw_plot(
      
      network_plot,
      
      x = 0.015,
      
      y = 0.195,
      
      width = 0.97,
      
      height = 0.725
      
    ) +
    
    
    # Fixed two-row network legend.
    
    cowplot::draw_plot(
      
      network_legend,
      
      x = 0.015,
      
      y = 0.015,
      
      width = 0.97,
      
      height = 0.165
      
    )
  
  
  return(
    
    network_panel
    
  )
  
}


# ------------------------------------------------------------
# 19. CREATE SYNCHRONIZED COMPOSITE ANIMATION FRAME
# ------------------------------------------------------------

# A single hourly UTC timestamp controls all animated
# elements:
#
#   - Modeled network pulse.
#   - Observed discharge time cursor.
#   - Observed precipitation time cursor.
#   - Document timestamp and elapsed event hour.
#
# All graphical dimensions and axis limits remain fixed
# throughout the animation.

create_composite_frame <- function(current_time) {
  
  
  # Verify that the requested frame belongs to the
  # established visualization time index.
  
  stopifnot(
    
    as.numeric(current_time) %in%
      
      as.numeric(display_times)
    
  )
  
  
  # Calculate elapsed event time.
  
  elapsed_hr <- as.numeric(
    
    difftime(
      
      current_time,
      
      event_start,
      
      units = "hours"
      
    )
    
  )
  
  
  # Format the shared dynamic document timestamp.
  
  timestamp_label <- paste0(
    
    format(
      
      current_time,
      
      "%d %B %Y, %H:%M UTC",
      
      tz = "UTC"
      
    ),
    
    "  |  Event hour ",
    
    sprintf(
      
      "%02d",
      
      as.integer(elapsed_hr)
      
    )
    
  )
  
  
  # Establish the fixed geographic subtitle.
  
  subtitle_label <- paste0(
    
    "Van Duzen River Watershed",
    
    " | ",
    
    watershed_area_label,
    
    " | January 2016"
    
  )
  
  
  # Panel 1: Modeled network pulse.
  
  network_panel <- create_network_panel(
    
    current_time
    
  )
  
  
  # Panel 2: Observed discharge.
  
  discharge_panel <- create_discharge_panel(
    
    current_time
    
  )
  
  
  # Panel 3: Observed hourly precipitation.
  
  precip_panel <- create_precipitation_panel(
    
    current_time
    
  )
  
  
  # Vertically align the two temporal panels.
  #
  # Alignment ensures that the moving time cursors and
  # shared temporal axis correspond precisely between
  # discharge and precipitation.
  
  temporal_panels <- cowplot::plot_grid(
    
    discharge_panel,
    
    precip_panel,
    
    ncol = 1,
    
    align = "v",
    
    axis = "lr",
    
    rel_heights = c(
      
      1,
      
      1
      
    )
    
  )
  
  
  # Assemble the final scientific composition.
  #
  # The geographic network occupies the dominant
  # left-hand portion of the canvas.
  #
  # The supporting hydrological observations occupy
  # the right-hand portion.
  #
  # Fixed normalized canvas coordinates provide
  # consistent composition throughout the animation.
  
  composite <- cowplot::ggdraw() +
    
    
    # --------------------------------------------------------
  # Document title
  # --------------------------------------------------------
  
  cowplot::draw_label(
    
    "Storm Pulse Through a Synthetic Stream Network",
    
    x = 0.028,
    
    y = 0.962,
    
    hjust = 0,
    
    vjust = 1,
    
    fontface = "bold",
    
    size = 24,
    
    color = navy
    
  ) +
    
    
    # --------------------------------------------------------
  # Geographic subtitle and watershed area
  # --------------------------------------------------------
  
  cowplot::draw_label(
    
    subtitle_label,
    
    x = 0.028,
    
    y = 0.908,
    
    hjust = 0,
    
    vjust = 1,
    
    size = 14,
    
    color = secondary_text
    
  ) +
    
    
    # --------------------------------------------------------
  # Shared hourly timestamp
  # --------------------------------------------------------
  
  cowplot::draw_label(
    
    timestamp_label,
    
    x = 0.028,
    
    y = 0.864,
    
    hjust = 0,
    
    vjust = 1,
    
    fontface = "bold",
    
    size = 12,
    
    color = navy
    
  ) +
    
    
    # --------------------------------------------------------
  # Header divider
  # --------------------------------------------------------
  
  cowplot::draw_line(
    
    x = c(
      
      0.028,
      
      0.972
      
    ),
    
    y = c(
      
      0.824,
      
      0.824
      
    ),
    
    color = divider_color,
    
    linewidth = 0.5
    
  ) +
    
    
    # --------------------------------------------------------
  # Panel 1: Animated geographic network
  # --------------------------------------------------------
  
  cowplot::draw_plot(
    
    network_panel,
    
    x = 0.028,
    
    y = 0.125,
    
    width = 0.600,
    
    height = 0.685
    
  ) +
    
    
    # --------------------------------------------------------
  # Vertical panel divider
  # --------------------------------------------------------
  
  cowplot::draw_line(
    
    x = c(
      
      0.641,
      
      0.641
      
    ),
    
    y = c(
      
      0.135,
      
      0.795
      
    ),
    
    color = divider_color,
    
    linewidth = 0.4
    
  ) +
    
    
    # --------------------------------------------------------
  # Panels 2 and 3: Observed hydrological data
  # --------------------------------------------------------
  
  cowplot::draw_plot(
    
    temporal_panels,
    
    x = 0.652,
    
    y = 0.172,
    
    width = 0.320,
    
    height = 0.630
    
  ) +
    
    
    # --------------------------------------------------------
  # Footer divider
  # --------------------------------------------------------
  
  cowplot::draw_line(
    
    x = c(
      
      0.028,
      
      0.972
      
    ),
    
    y = c(
      
      0.103,
      
      0.103
      
    ),
    
    color = divider_color,
    
    linewidth = 0.5
    
  ) +
    
    
    # --------------------------------------------------------
  # Lag-time definition
  # --------------------------------------------------------
  
  cowplot::draw_label(
    
    paste0(
      
      "Lag time: ",
      
      lag_hr,
      
      " hours between peak observed precipitation ",
      
      "and peak observed discharge."
      
    ),
    
    x = 0.028,
    
    y = 0.083,
    
    hjust = 0,
    
    size = 9,
    
    color = secondary_text
    
  ) +
    
    
    # --------------------------------------------------------
  # Scientific interpretation and model limitation
  # --------------------------------------------------------
  
  cowplot::draw_label(
    
    paste0(
      
      "Network color represents lagged effective ",
      
      "precipitation, not physical velocity or ",
      
      "reach-scale discharge."
      
    ),
    
    x = 0.028,
    
    y = 0.058,
    
    hjust = 0,
    
    size = 9,
    
    color = secondary_text
    
  ) +
    
    
    # --------------------------------------------------------
  # Data source attribution
  # --------------------------------------------------------
  
  cowplot::draw_label(
    
    paste0(
      
      "Sources: USGS National Map LiDAR Explorer; ",
      
      "CDEC Bridgeville precipitation; ",
      
      "USGS streamgage 11478500."
      
    ),
    
    x = 0.028,
    
    y = 0.033,
    
    hjust = 0,
    
    size = 8.5,
    
    color = secondary_text
    
  ) +
    
    
    # Fixed white document background.
    
    theme(
      
      plot.background = element_rect(
        
        fill = "white",
        
        color = NA
        
      )
      
    )
  
  
  return(
    
    composite
    
  )
  
}


# ------------------------------------------------------------
# 20. VERIFY REPRESENTATIVE HOURLY ROUTING STATES
# ------------------------------------------------------------

# The representative spatial test frame corresponds
# to January 17, 2016, at 19:00 UTC.
#
# This timestamp was used to establish the consistency
# of the network pulse-routing implementation.

test_time <- as.POSIXct(
  
  "2016-01-17 19:00:00",
  
  tz = "UTC"
  
)


# Extract the representative routing state.

test_frame <- routing[
  
  .(
    
    as.numeric(test_time)
    
  )
  
]


stopifnot(
  
  nrow(test_frame) == n_reaches,
  
  !anyDuplicated(
    
    test_frame$reach_id
    
  )
  
)


# Determine active and muted reach counts.

test_active_count <- sum(
  
  test_frame$pulse_value > 0
  
)

test_muted_count <- sum(
  
  test_frame$pulse_value == 0
  
)


# Confirm the established representative routing state.

stopifnot(
  
  test_active_count == 33730L,
  
  test_muted_count == 98L,
  
  test_active_count +
    
    test_muted_count == n_reaches
  
)


# Extract the complete modeled signal at the terminal
# reach associated with the USGS discharge gage.
#
# Terminal gage reach identifier: 8852.

gage_signal <- routing[
  
  reach_id == 8852
  
]


stopifnot(
  
  nrow(gage_signal) ==
    
    n_full_routing_frames
  
)


# Confirm the timing of the modeled terminal pulse peak.

gage_pulse_peak_time <- gage_signal$UTC[
  
  which.max(
    
    gage_signal$pulse_value
    
  )
  
]


stopifnot(
  
  gage_pulse_peak_time ==
    
    discharge_peak_time
  
)


# Determine the final positive terminal pulse timestamp.

gage_last_positive_time <- max(
  
  gage_signal$UTC[
    
    gage_signal$pulse_value > 0
    
  ]
  
)


stopifnot(
  
  gage_last_positive_time <=
    
    last_positive_routing_time,
  
  gage_last_positive_time <
    
    display_end
  
)


# Confirm that the complete positive terminal signal
# occurs within the animation visualization period.

displayed_gage_signal <- gage_signal[
  
  UTC >= display_start &
    
    UTC <= display_end
  
]


stopifnot(
  
  nrow(displayed_gage_signal) == n_frames,
  
  abs(
    
    sum(
      
      displayed_gage_signal$pulse_value
      
    ) -
      
      total_effective_mm
    
  ) < 1e-6
  
)


cat("\nREPRESENTATIVE FRAME VALIDATION\n")

cat(
  
  "Static verification time:",
  
  format(
    
    test_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Active reaches:",
  
  test_active_count,
  
  "\n"
  
)

cat(
  
  "Muted reaches:",
  
  test_muted_count,
  
  "\n"
  
)

cat(
  
  "Modeled terminal pulse peak:",
  
  format(
    
    gage_pulse_peak_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Final positive terminal pulse:",
  
  format(
    
    gage_last_positive_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat("Representative routing state: Verified\n")

cat("Terminal pulse timing: Verified\n")

cat("Complete displayed terminal signal: Verified\n")


# ------------------------------------------------------------
# 21. ESTABLISH VIDEO EXPORT SETTINGS
# ------------------------------------------------------------

# The animation is exported using a fixed widescreen
# canvas suitable for scientific presentations,
# browser playback, and portfolio publication.

video_width <- 1920L

video_height <- 1080L


# Two scientific hourly states are displayed per second.
#
# No interpolated hydrological states are generated
# between the hourly observations.

frames_per_second <- 2


# Rendering resolution establishes the relationship
# between graphical text dimensions and video pixels.
#
# Video output is specified in pixels rather than
# static-image print DPI.

render_res <- 120


# Calculate the expected scientific playback duration.

expected_duration <- n_frames /
  
  frames_per_second


stopifnot(
  
  video_width == 1920L,
  
  video_height == 1080L,
  
  n_frames == 33L,
  
  expected_duration == 16.5
  
)


cat("\nANIMATION EXPORT SETTINGS\n")

cat(
  
  "Video dimensions:",
  
  video_width,
  
  "x",
  
  video_height,
  
  "pixels\n"
  
)

cat(
  
  "Hourly scientific frames:",
  
  n_frames,
  
  "\n"
  
)

cat(
  
  "Scientific playback rate:",
  
  frames_per_second,
  
  "frames per second\n"
  
)

cat(
  
  "Expected scientific duration:",
  
  expected_duration,
  
  "seconds\n"
  
)

cat("Video codec: H.264\n")

cat("Output format: MP4\n")


# ------------------------------------------------------------
# 22. RENDER HOURLY FRAMES AND ENCODE MP4
# ------------------------------------------------------------

# Animation frames are rendered as temporary PNG files
# using the ragg graphics device.
#
# The PNG frames are subsequently assembled into an
# H.264 MP4 animation.
#
# Temporary files are removed when the rendering
# function exits, including after an execution error.

render_animation <- function() {
  
  
  # ----------------------------------------------------------
  # Establish temporary frame directory
  # ----------------------------------------------------------
  
  frame_dir <- tempfile(
    
    pattern = "VanDuzen_Phase6_Frames_"
    
  )
  
  
  stopifnot(
    
    dir.create(frame_dir)
    
  )
  
  
  # Automatically remove the temporary directory when
  # the function completes.
  
  on.exit(
    
    unlink(
      
      frame_dir,
      
      recursive = TRUE,
      
      force = TRUE
      
    ),
    
    add = TRUE
    
  )
  
  
  # Establish sequential filenames for all hourly
  # animation frames.
  
  frame_files <- file.path(
    
    frame_dir,
    
    sprintf(
      
      "frame_%03d.png",
      
      seq_len(n_frames)
      
    )
    
  )
  
  
  cat(
    
    "\nRENDERING SYNCHRONIZED HOURLY FRAMES\n"
    
  )
  
  
  # ----------------------------------------------------------
  # Render the complete scientific frame sequence
  # ----------------------------------------------------------
  
  for (i in seq_along(display_times)) {
    
    
    # Select the shared current animation timestamp.
    
    current_time <- display_times[i]
    
    
    # Open the temporary high-quality graphics device.
    #
    # The graphics device is opened before constructing
    # the composite so that graphical dimensions are
    # evaluated using the intended export resolution.
    
    ragg::agg_png(
      
      filename = frame_files[i],
      
      width = video_width,
      
      height = video_height,
      
      units = "px",
      
      res = render_res,
      
      background = "white"
      
    )
    
    
    # Construct and render the synchronized composite.
    #
    # Ensure that the graphics device is closed even
    # if an error occurs during frame production.
    
    tryCatch(
      
      {
        
        composite <- create_composite_frame(
          
          current_time
          
        )
        
        print(composite)
        
      },
      
      finally = {
        
        grDevices::dev.off()
        
      }
      
    )
    
    
    # Confirm successful frame production.
    
    stopifnot(
      
      file.exists(
        
        frame_files[i]
        
      ),
      
      file.info(
        
        frame_files[i]
        
      )$size > 0
      
    )
    
    
    # Report temporal rendering progress.
    
    cat(
      
      sprintf(
        
        "Rendered frame %02d of %02d | %s\n",
        
        i,
        
        n_frames,
        
        format(
          
          current_time,
          
          "%Y-%m-%d %H:%M UTC",
          
          tz = "UTC"
          
        )
        
      )
      
    )
    
    
    # Release completed graphical objects before
    # constructing subsequent animation frames.
    
    rm(composite)
    
    
    if (i %% 10 == 0) {
      
      invisible(gc())
      
    }
    
  }
  
  
  # ----------------------------------------------------------
  # Validate the complete temporary frame sequence
  # ----------------------------------------------------------
  
  stopifnot(
    
    length(frame_files) == n_frames,
    
    !anyDuplicated(frame_files),
    
    all(
      
      file.exists(frame_files)
      
    ),
    
    all(
      
      file.info(frame_files)$size > 0
      
    )
    
  )
  
  
  cat(
    
    "\nAll hourly scientific frames rendered successfully.\n"
    
  )
  
  cat(
    
    "Encoding MP4 animation...\n"
    
  )
  
  
  # ----------------------------------------------------------
  # Assemble H.264 MP4 animation
  # ----------------------------------------------------------
  
  # Encode the scientific frame sequence using a
  # standard YUV420 pixel format for compatibility
  # with common browser and video playback systems.
  
  temporary_video <- file.path(
    
    frame_dir,
    
    "VanDuzen_Storm_Pulse_Animation.mp4"
    
  )
  
  
  av::av_encode_video(
    
    input = frame_files,
    
    output = temporary_video,
    
    framerate = frames_per_second,
    
    codec = "libx264",
    
    vfilter = "format=yuv420p",
    
    verbose = TRUE
    
  )
  
  
  # ----------------------------------------------------------
  # Validate temporary video output
  # ----------------------------------------------------------
  
  stopifnot(
    
    file.exists(temporary_video),
    
    file.info(temporary_video)$size > 0
    
  )
  
  
  # Inspect the encoded video properties.
  
  video_info <- av::av_media_info(
    
    temporary_video
    
  )
  
  
  stopifnot(
    
    !is.null(video_info$video),
    
    nrow(video_info$video) >= 1L,
    
    video_info$video$width[1] ==
      
      video_width,
    
    video_info$video$height[1] ==
      
      video_height
    
  )
  
  
  cat("\nENCODED VIDEO PROPERTIES\n")
  
  print(video_info)
  
  
  # ----------------------------------------------------------
  # Export permanent MP4
  # ----------------------------------------------------------
  
  # Transfer the successfully encoded video to the
  # project working directory.
  #
  # The completed MP4 is the only permanent output
  # produced during animation rendering.
  
  copied <- file.copy(
    
    from = temporary_video,
    
    to = animation_output,
    
    overwrite = TRUE
    
  )
  
  
  stopifnot(
    
    copied,
    
    file.exists(animation_output),
    
    file.info(animation_output)$size > 0
    
  )
  
  
  return(
    
    invisible(video_info)
    
  )
  
}


# ------------------------------------------------------------
# 23. EXECUTE ANIMATION RENDERING
# ------------------------------------------------------------

video_info <- render_animation()


# ------------------------------------------------------------
# 24. FINAL ANIMATION EXPORT VERIFICATION
# ------------------------------------------------------------

# Confirm the existence and validity of the permanent
# animation output.

stopifnot(
  
  file.exists(animation_output),
  
  file.info(animation_output)$size > 0
  
)


# Inspect the permanent video metadata.

final_info <- av::av_media_info(
  
  animation_output
  
)


stopifnot(
  
  !is.null(final_info$video),
  
  nrow(final_info$video) >= 1L,
  
  final_info$video$width[1] ==
    
    video_width,
  
  final_info$video$height[1] ==
    
    video_height
  
)


# Calculate the permanent output file size.

output_size_mb <- file.info(
  
  animation_output
  
)$size / 1e6


# ------------------------------------------------------------
# 25. REPORT FINAL SCIENTIFIC AND EXPORT CHECKPOINT
# ------------------------------------------------------------

cat("\n============================================================\n")

cat("PHASE 6: SYNCHRONIZED STORM-PULSE ANIMATION COMPLETE\n")

cat("============================================================\n")


cat("\nWATERSHED CHARACTERISTICS\n")

cat(
  
  "Watershed area (km2):",
  
  round(
    
    watershed_area_km2,
    
    4
    
  ),
  
  "\n"
  
)

cat(
  
  "Synthetic stream reaches:",
  
  n_reaches,
  
  "\n"
  
)

cat("Strahler stream orders: 1-8\n")

cat("Discharge gage: USGS 11478500\n")

cat("Precipitation station: CDEC Bridgeville (BGV)\n")


cat("\nANALYTICAL STORM CHARACTERISTICS\n")

cat(
  
  "Analytical event start:",
  
  format(
    
    event_start,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Analytical event end:",
  
  format(
    
    event_end,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Analytical event observations:",
  
  nrow(storm),
  
  "\n"
  
)

cat(
  
  "Total observed precipitation (mm):",
  
  total_observed_precip_mm,
  
  "\n"
  
)

cat(
  
  "Runoff coefficient:",
  
  round(
    
    runoff_coefficient,
    
    6
    
  ),
  
  "\n"
  
)

cat(
  
  "Total effective precipitation (mm):",
  
  round(
    
    total_effective_mm,
    
    4
    
  ),
  
  "\n"
  
)

cat(
  
  "Maximum hourly precipitation (mm/hr):",
  
  rainfall_peak_mm,
  
  "\n"
  
)

cat(
  
  "Maximum observed discharge (m3/s):",
  
  round(
    
    discharge_peak_m3s,
    
    4
    
  ),
  
  "\n"
  
)

cat(
  
  "Maximum effective precipitation (mm/hr):",
  
  round(
    
    peak_effective_mm,
    
    4
    
  ),
  
  "\n"
  
)

cat(
  
  "Observed rainfall-to-discharge peak lag (hours):",
  
  lag_hr,
  
  "\n"
  
)


cat("\nANIMATION VISUALIZATION CHARACTERISTICS\n")

cat(
  
  "Visualization start:",
  
  format(
    
    display_start,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Visualization end:",
  
  format(
    
    display_end,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Elapsed visualization duration (hours):",
  
  display_duration_hr,
  
  "\n"
  
)

cat(
  
  "Hourly scientific animation states:",
  
  n_frames,
  
  "\n"
  
)

cat(
  
  "Complete analytical routing states:",
  
  n_full_routing_frames,
  
  "\n"
  
)

cat(
  
  "Final positive modeled network pulse:",
  
  format(
    
    last_positive_routing_time,
    
    tz = "UTC",
    
    usetz = TRUE
    
  ),
  
  "\n"
  
)

cat(
  
  "Positive modeled pulse records omitted:",
  
  omitted_positive_routing,
  
  "\n"
  
)

cat(
  
  "Active stream reaches in final animation frame:",
  
  final_frame_activity,
  
  "\n"
  
)


cat("\nVIDEO EXPORT PROPERTIES\n")

cat(
  
  "Video dimensions:",
  
  video_width,
  
  "x",
  
  video_height,
  
  "pixels\n"
  
)

cat(
  
  "Playback rate:",
  
  frames_per_second,
  
  "frames per second\n"
  
)

cat(
  
  "Expected scientific duration:",
  
  expected_duration,
  
  "seconds\n"
  
)

cat(
  
  "Permanent output size (MB):",
  
  round(
    
    output_size_mb,
    
    2
    
  ),
  
  "\n"
  
)

cat("\nEncoded video metadata:\n")

print(final_info$video)


cat("\nPERMANENT OUTPUT FILE\n")

cat(
  
  normalizePath(animation_output),
  
  "\n"
  
)


cat("\nQUALITY ASSURANCE\n")

cat("Spatial input validation: Passed\n")

cat("Reach identifier validation: Passed\n")

cat("Hourly routing validation: Passed\n")

cat("Observed hydrological data validation: Passed\n")

cat("Effective precipitation validation: Passed\n")

cat("Common UTC time index validation: Passed\n")

cat("Representative routing state validation: Passed\n")

cat("Observed peak timing validation: Passed\n")

cat("Visualization cutoff validation: Passed\n")

cat("Complete positive pulse propagation: Verified\n")

cat("Permanent video output validation: Passed\n")


cat("\nDATA PRESERVATION\n")

cat("Complete analytical event retained.\n")

cat("Complete routing dataset retained.\n")

cat("Original input datasets unchanged.\n")

cat("Temporary rendering files removed.\n")

cat("No permanent project subfolders created.\n")


cat("\n============================================================\n")

cat("MP4 ANIMATION EXPORTED SUCCESSFULLY\n")

cat("============================================================\n")
