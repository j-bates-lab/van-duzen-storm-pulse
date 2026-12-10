
# ============================================================
# SDSU GEOG 576 | FALL 2026
# STORM PULSE THROUGH A SYNTHETIC STREAM NETWORK
# VAN DUZEN RIVER WATERSHED
#
# Phase 4: Effective Precipitation
#
# Author: Jacob Bates
#
# Method:
#   1. Verify hourly event data.
#   2. Calculate watershed area.
#   3. Estimate direct runoff using linear baseflow separation.
#   4. Calculate one basin-wide runoff coefficient.
#   5. Calculate hourly effective precipitation.
#   6. Validate and export the required CSV.
# ============================================================


# ------------------------------------------------------------
# 1. PACKAGES AND WORKING DIRECTORY
# ------------------------------------------------------------

library(sf)

folder <- getwd()

stopifnot(dir.exists("data"))

# Input files

event_file <- file.path("data",
  "VanDuzen_January_2016_Hourly_Event_Data.csv")

gpkg <- file.path("data",
  "Van_Duzen_Final_Project.gpkg")

stopifnot(
  file.exists(event_file),
  file.exists(gpkg)
)


# ------------------------------------------------------------
# 2. IMPORT AND VERIFY HOURLY EVENT DATA
# ------------------------------------------------------------

event <- read.csv(event_file)

event$UTC <- as.POSIXct(
  event$time,
  format = "%Y-%m-%dT%H:%M:%SZ",
  tz = "UTC"
)

event <- event[order(event$UTC), ]

# Verify completeness and hourly temporal resolution

stopifnot(
  nrow(event) == 62L,
  !anyNA(event$UTC),
  !anyDuplicated(event$UTC),
  all(as.numeric(diff(event$UTC), units = "hours") == 1),
  all(event$precip_valid),
  all(event$discharge_valid),
  all(is.finite(event$precip_mm)),
  all(is.finite(event$discharge_m3s)),
  all(event$precip_mm >= 0),
  all(event$discharge_m3s >= 0),
  !anyNA(event$in_event)
)

# Isolate the selected precipitation pulse.
# Exclude the surrounding contextual observations.

storm <- event[event$in_event, ]

stopifnot(
  nrow(storm) == 38L,
  all(storm$elapsed_hr == 0:37),
  storm$time[1] == "2016-01-17T09:00:00Z",
  tail(storm$time, 1) == "2016-01-18T22:00:00Z"
)

cat("\nEVENT DATA VALIDATION\n")
cat("Total source records:", nrow(event), "\n")
cat("Selected event records:", nrow(storm), "\n")
cat("Missing observations: None\n")
cat("Duplicate timestamps: None\n")
cat("Hourly intervals: Verified\n")


# ------------------------------------------------------------
# 3. CALCULATE WATERSHED AREA
# ------------------------------------------------------------

boundary <- st_read(
  gpkg,
  layer = "watershed_boundary",
  quiet = TRUE
)

stopifnot(st_crs(boundary)$epsg == 26910)

# Unite the watershed polygons before calculating area

basin <- st_union(st_geometry(boundary))

area_m2 <- as.numeric(st_area(basin))
area_km2 <- area_m2 / 1e6

stopifnot(
  is.finite(area_m2),
  area_m2 > 0
)

cat("\nWATERSHED AREA\n")
cat("Area (km2):", round(area_km2, 4), "\n")


# ------------------------------------------------------------
# 4. OBSERVED EVENT CHARACTERISTICS
# ------------------------------------------------------------

Q <- storm$discharge_m3s
P <- storm$precip_mm

total_precip_mm <- sum(P)

duration_hr <- as.numeric(
  difftime(
    tail(storm$UTC, 1),
    storm$UTC[1],
    units = "hours"
  )
)

peak_precip_index <- which.max(P)
peak_discharge_index <- which.max(Q)

lag_hr <- (
  storm$elapsed_hr[peak_discharge_index] -
    storm$elapsed_hr[peak_precip_index]
)

# Equivalent basin-wide precipitation volume (m3)

precip_volume_m3 <- (
  total_precip_mm / 1000
) * area_m2

stopifnot(
  duration_hr == 37,
  precip_volume_m3 > 0
)


# ------------------------------------------------------------
# 5. LINEAR BASEFLOW SEPARATION
# ------------------------------------------------------------

# Estimate baseflow using a straight line connecting
# initial and final observed event discharge.
#
# This is a simplified approximation because the
# selected event has an incomplete recession.

initial_Q <- Q[1]
final_Q <- tail(Q, 1)

baseflow_linear <- seq(
  from = initial_Q,
  to = final_Q,
  length.out = nrow(storm)
)

# Constrain the baseline so that it cannot exceed
# observed discharge during the initial hydrograph dip.

adjusted_records <- sum(baseflow_linear > Q)

baseflow <- pmin(baseflow_linear, Q)

# Estimated direct runoff discharge

direct_runoff <- Q - baseflow

stopifnot(
  all(baseflow >= 0),
  all(direct_runoff >= 0),
  all(baseflow <= Q)
)


# ------------------------------------------------------------
# 6. CALCULATE DISCHARGE AND RUNOFF VOLUMES
# ------------------------------------------------------------

# Trapezoidal integration over the 37 hourly intervals.
#
# Discharge: m3/s
# Time intervals: seconds
# Integrated volume: m3

integrate_discharge <- function(flow, time) {
  
  dt <- as.numeric(
    diff(time),
    units = "secs"
  )
  
  mean_flow <- (
    head(flow, -1) +
      tail(flow, -1)
  ) / 2
  
  sum(mean_flow * dt)
}

observed_volume_m3 <- integrate_discharge(
  Q,
  storm$UTC
)

baseflow_volume_m3 <- integrate_discharge(
  baseflow,
  storm$UTC
)

direct_runoff_volume_m3 <- integrate_discharge(
  direct_runoff,
  storm$UTC
)

# Verify volume accounting

stopifnot(
  abs(
    observed_volume_m3 -
      baseflow_volume_m3 -
      direct_runoff_volume_m3
  ) < 0.01
)

# Convert direct runoff volume to equivalent depth

direct_runoff_depth_mm <- (
  direct_runoff_volume_m3 / area_m2
) * 1000


# ------------------------------------------------------------
# 7. CALCULATE BASIN-WIDE RUNOFF COEFFICIENT
# ------------------------------------------------------------

# C = Direct runoff depth / Observed precipitation depth

runoff_coefficient <- (
  direct_runoff_depth_mm /
    total_precip_mm
)

cat("\nRUNOFF COEFFICIENT ESTIMATION\n")
cat("Method: Linear baseflow separation\n")
cat("Initial discharge (m3/s):", initial_Q, "\n")
cat("Final discharge (m3/s):", final_Q, "\n")
cat("Adjusted baseline records:", adjusted_records, "\n")

cat(
  "Total observed discharge volume (m3):",
  round(observed_volume_m3, 2), "\n"
)

cat(
  "Estimated baseflow volume (m3):",
  round(baseflow_volume_m3, 2), "\n"
)

cat(
  "Estimated direct runoff volume (m3):",
  round(direct_runoff_volume_m3, 2), "\n"
)

cat(
  "Estimated direct runoff depth (mm):",
  round(direct_runoff_depth_mm, 4), "\n"
)

cat(
  "Runoff coefficient:",
  round(runoff_coefficient, 6), "\n"
)

cat(
  "Runoff percentage:",
  round(runoff_coefficient * 100, 2), "%\n"
)

# A valid model coefficient must be between 0 and 1.
# Do not silently cap or replace invalid estimates.

if (
  !is.finite(runoff_coefficient) ||
  runoff_coefficient < 0 ||
  runoff_coefficient > 1
) {
  
  stop(
    paste(
      "Estimated runoff coefficient is outside 0-1.",
      "Investigate the event and baseflow assumptions",
      "before calculating effective precipitation."
    )
  )
}


# ------------------------------------------------------------
# 8. CALCULATE EFFECTIVE PRECIPITATION
# ------------------------------------------------------------

# Required assignment formula:
#
# Effective precipitation = C * Observed precipitation
#
# Use the full-precision calculated runoff coefficient.
# Rounding is used only for console presentation.

effective_precipitation_mm <- (
  runoff_coefficient * P
)

# Construct the exact four-column table required
# by the assignment.

effective_event <- data.frame(
  
  time = storm$time,
  
  precip_mm = P,
  
  runoff_coefficient = rep(
    runoff_coefficient,
    nrow(storm)
  ),
  
  effective_precipitation_mm =
    effective_precipitation_mm
)


# ------------------------------------------------------------
# 9. QUALITY ASSURANCE
# ------------------------------------------------------------

stopifnot(
  
  nrow(effective_event) == 38L,
  
  !anyNA(effective_event),
  
  !anyDuplicated(effective_event$time),
  
  length(
    unique(effective_event$runoff_coefficient)
  ) == 1L,
  
  all(
    effective_event$effective_precipitation_mm >= 0
  ),
  
  all(
    effective_event$effective_precipitation_mm <=
      effective_event$precip_mm
  )
  
)

cat("\nEFFECTIVE PRECIPITATION VALIDATION\n")
cat("Missing values: None\n")
cat("Negative effective precipitation values: None\n")
cat("Effective precipitation exceeding observed: None\n")
cat("Single basin-wide runoff coefficient: Verified\n")
cat("All validation checks passed.\n")


# ------------------------------------------------------------
# 10. CALCULATE REQUIRED SUMMARY METRICS
# ------------------------------------------------------------

total_effective_mm <- sum(
  effective_event$effective_precipitation_mm
)

peak_effective_index <- which.max(
  effective_event$effective_precipitation_mm
)

peak_effective_mm <- (
  effective_event$effective_precipitation_mm[
    peak_effective_index
  ]
)

peak_effective_time <- (
  effective_event$time[peak_effective_index]
)

# Verify that total effective precipitation is
# consistent with the estimated direct runoff depth.
#
# This is an internal accounting check, not an
# independent validation of the runoff coefficient.

stopifnot(
  abs(
    total_effective_mm - direct_runoff_depth_mm
  ) < 1e-6
)

cat("\n============================================\n")
cat("PHASE 4: EFFECTIVE PRECIPITATION RESULTS\n")
cat("============================================\n")

cat("Event start:", storm$time[1], "\n")
cat("Event end:", tail(storm$time, 1), "\n")
cat("Elapsed event duration (hr):", duration_hr, "\n")
cat("Hourly event records:", nrow(storm), "\n")

cat(
  "Watershed area (km2):",
  round(area_km2, 4), "\n"
)

cat(
  "Total observed precipitation (mm):",
  round(total_precip_mm, 4), "\n"
)

cat(
  "Basin-wide runoff coefficient:",
  round(runoff_coefficient, 6), "\n"
)

cat(
  "Total effective precipitation (mm):",
  round(total_effective_mm, 4), "\n"
)

cat(
  "Maximum hourly effective precipitation (mm/hr):",
  round(peak_effective_mm, 4), "\n"
)

cat(
  "Maximum effective precipitation time:",
  peak_effective_time, "\n"
)

cat(
  "Maximum observed precipitation (mm/hr):",
  max(P), "\n"
)

cat(
  "Maximum observed precipitation time:",
  storm$time[peak_precip_index], "\n"
)

cat(
  "Peak observed discharge (m3/s):",
  round(max(Q), 4), "\n"
)

cat(
  "Peak observed discharge time:",
  storm$time[peak_discharge_index], "\n"
)

cat(
  "Rainfall-to-discharge lag (hr):",
  lag_hr, "\n"
)


# ------------------------------------------------------------
# 11. EXPORT REQUIRED ASSIGNMENT CSV
# ------------------------------------------------------------

# Export effective precipitation to the data directory.

output_file <- file.path("data",
  "event_with_effective_precipitation.csv")

write.csv(
  effective_event,
  output_file,
  row.names = FALSE
)

stopifnot(file.exists(output_file))


# ------------------------------------------------------------
# 12. REQUIRED ASSIGNMENT CHECKPOINT
# ------------------------------------------------------------

cat("\nFIRST TEN ROWS OF OUTPUT TABLE\n")

print(
  head(effective_event, 10),
  row.names = FALSE
)

cat("\nOUTPUT FILE\n")
cat(normalizePath(output_file), "\n")

cat("\nTotal exported records:", nrow(effective_event), "\n")
cat("Total exported fields:", ncol(effective_event), "\n")

cat("\nPHASE 4 CALCULATIONS COMPLETE\n")
cat("All validation checks passed.\n")
cat("One CSV exported.\n")
cat("No subfolders created.\n")
cat("No original source files modified.\n")
