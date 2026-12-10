
# ============================================================
# SDSU GEOG 576 | FINAL PROJECT
# VAN DUZEN RIVER WATERSHED
#
# STEPS 1 AND 2:
# STORM SELECTION AND HOURLY EVENT DATA PREPARATION
#
# Selected precipitation pulse:
# January 17, 2016, 09:00 UTC
# through
# January 18, 2016, 22:00 UTC
#
# Includes 12 hours of context on either side.
#
# OUTPUTS:
#   1. Hourly event data CSV
#   2. Event metrics and documentation CSV
#
# All timestamps are UTC.
# No interpolation or baseflow subtraction.
# ============================================================


# ------------------------------------------------------------
# 1. FILE LOCATIONS
# ------------------------------------------------------------

folder <- getwd()

stopifnot(dir.exists("data"))
stopifnot(dir.exists("outputs"))

precip_file <- file.path(
  "data",
  "Bridgeville_Hourly_Precipitation_With_UTC.csv"
)

discharge_file <- file.path(
  "data",
  "VanDuzen_USGS11478500_Hourly_discharge_cfs_1996_thru_2026.csv"
)

hourly_output <- file.path(
  "data",
  "VanDuzen_January_2016_Hourly_Event_Data.csv"
)

summary_output <- file.path(
  "outputs",
  "VanDuzen_January_2016_Event_Metrics_and_Metadata.csv"
)

if (!file.exists(precip_file)) {
  stop("Bridgeville precipitation CSV not found.")
}

if (!file.exists(discharge_file)) {
  stop("USGS discharge CSV not found.")
}


# ------------------------------------------------------------
# 2. SELECTED EVENT AND CONTEXT WINDOWS
# ------------------------------------------------------------

# Instructor-guided selection of one distinct
# rainfall pulse and associated discharge response.
#
# This is not the entire multi-day January storm.

event_start <- as.POSIXct(
  "2016-01-17 09:00:00",
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

event_end <- as.POSIXct(
  "2016-01-18 22:00:00",
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

context_hours <- 12L

seconds_per_hour <- 3600

data_start <- (
  event_start -
    context_hours * seconds_per_hour
)

data_end <- (
  event_end +
    context_hours * seconds_per_hour
)

hourly_time <- seq(
  from = data_start,
  to = data_end,
  by = "hour"
)

elapsed_hr <- as.numeric(
  difftime(
    hourly_time,
    event_start,
    units = "hours"
  )
)

# Event phases are kept separate so additional
# contextual rainfall is not included in the
# selected event's precipitation total.

event_phase <- ifelse(
  hourly_time < event_start,
  "Pre-event",
  ifelse(
    hourly_time > event_end,
    "Post-event",
    "Selected event"
  )
)

in_event <- (
  hourly_time >= event_start &
    hourly_time <= event_end
)

stopifnot(
  length(hourly_time) == 62L,
  sum(in_event) == 38L
)


# ------------------------------------------------------------
# 3. UNIT CONVERSION CONSTANTS
# ------------------------------------------------------------

# Inches to millimeters.

inches_to_mm <- 25.4

# Cubic feet per second to cubic meters per second.

cfs_to_m3s <- 0.028316846592

# UTC timestamp formatting function.

format_utc <- function(x) {
  
  format(
    x,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  )
}


# ------------------------------------------------------------
# 4. IMPORT ORIGINAL SOURCE DATA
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
# 5. PROCESS BRIDGEVILLE PRECIPITATION
# ------------------------------------------------------------

b$UTC <- as.POSIXct(
  b$Date_Time_UTC,
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

b$precip_in <- suppressWarnings(
  as.numeric(
    b$Hourly_Precipitation_Inches
  )
)

# Preserve the original precipitation QC flag.

b$precip_qc <- trimws(
  as.character(b$Precipitation_QC)
)

# Use only valid, nonnegative observations.

b$precip_in[
  is.na(b$precip_qc) |
    b$precip_qc != "Valid" |
    !is.finite(b$precip_in) |
    b$precip_in < 0
] <- NA_real_

# Restrict the data to the required window.

b <- b[
  !is.na(b$UTC) &
    b$UTC >= data_start &
    b$UTC <= data_end,
  ,
  drop = FALSE
]

if (anyDuplicated(b$UTC)) {
  stop("Duplicate Bridgeville timestamps.")
}


# ------------------------------------------------------------
# 6. PROCESS USGS DISCHARGE
# ------------------------------------------------------------

q_time_text <- as.character(q$time)

# Confirm the original timestamps use UTC.

if (any(
  !is.na(q_time_text) &
  !grepl("(\\+00:00|Z)$", q_time_text)
)) {
  
  stop("Unexpected USGS timestamp timezone.")
}

q$UTC <- as.POSIXct(
  substr(q_time_text, 1, 19),
  format = "%Y-%m-%dT%H:%M:%S",
  tz = "UTC"
)

q$discharge_cfs <- suppressWarnings(
  as.numeric(q$value)
)

# Missing, nonnumeric, or negative measurements
# are retained as NA rather than replaced with zero.

q$discharge_cfs[
  !is.finite(q$discharge_cfs) |
    q$discharge_cfs < 0
] <- NA_real_

# Restrict discharge to the required time window.

q <- q[
  !is.na(q$UTC) &
    q$UTC >= data_start &
    q$UTC <= data_end,
  ,
  drop = FALSE
]

if (anyDuplicated(q$UTC)) {
  stop("Duplicate USGS discharge timestamps.")
}


# ------------------------------------------------------------
# 7. ALIGN HOURLY OBSERVATIONS
# ------------------------------------------------------------

# Match both source files to exactly the same
# hourly UTC timeline.

precip_in <- b$precip_in[
  match(hourly_time, b$UTC)
]

discharge_cfs <- q$discharge_cfs[
  match(hourly_time, q$UTC)
]

precip_qc <- b$precip_qc[
  match(hourly_time, b$UTC)
]

# Convert original observations to metric units.

precip_mm <- precip_in * inches_to_mm

discharge_m3s <- discharge_cfs * cfs_to_m3s

# Measurement validity flags.

precip_valid <- is.finite(precip_mm)

discharge_valid <- is.finite(discharge_m3s)


# ------------------------------------------------------------
# 8. CREATE ORGANIZED HOURLY DATA TABLE
# ------------------------------------------------------------

# The first three columns match the professor's
# required event-data structure:
#
#   time
#   precip_mm
#   discharge_m3s
#
# Additional columns provide documentation,
# original units, and event-window identification.

hourly_data <- data.frame(
  
  time = format_utc(hourly_time),
  
  precip_mm = precip_mm,
  
  discharge_m3s = discharge_m3s,
  
  elapsed_hr = elapsed_hr,
  
  event_phase = event_phase,
  
  in_event = in_event,
  
  precip_in = precip_in,
  
  discharge_cfs = discharge_cfs,
  
  precip_qc = precip_qc,
  
  precip_valid = precip_valid,
  
  discharge_valid = discharge_valid,
  
  stringsAsFactors = FALSE
  
)


# ------------------------------------------------------------
# 9. DATA COMPLETENESS CHECKS
# ------------------------------------------------------------

event_data <- hourly_data[
  hourly_data$in_event,
  ,
  drop = FALSE
]

event_missing_precip <- sum(
  !event_data$precip_valid
)

event_missing_discharge <- sum(
  !event_data$discharge_valid
)

full_missing_precip <- sum(
  !hourly_data$precip_valid
)

full_missing_discharge <- sum(
  !hourly_data$discharge_valid
)

event_complete_pct <- 100 * mean(
  event_data$precip_valid &
    event_data$discharge_valid
)

full_complete_pct <- 100 * mean(
  hourly_data$precip_valid &
    hourly_data$discharge_valid
)

# Require complete observations for the selected
# precipitation pulse before reporting its metrics.

if (
  event_missing_precip > 0L ||
  event_missing_discharge > 0L
) {
  
  stop(
    paste(
      "Selected event contains missing observations.",
      "Review data before calculating storm metrics."
    )
  )
}


# ------------------------------------------------------------
# 10. CALCULATE SELECTED EVENT METRICS
# ------------------------------------------------------------

# Contextual hours are EXCLUDED from all
# event-specific calculations.

event_duration_hr <- as.numeric(
  difftime(
    event_end,
    event_start,
    units = "hours"
  )
)

total_precip_mm <- sum(
  event_data$precip_mm
)

total_precip_in <- sum(
  event_data$precip_in
)

peak_precip_index <- which.max(
  event_data$precip_mm
)

peak_discharge_index <- which.max(
  event_data$discharge_m3s
)

maximum_precip_mm <- event_data$precip_mm[
  peak_precip_index
]

maximum_precip_in <- event_data$precip_in[
  peak_precip_index
]

maximum_discharge_m3s <- event_data$discharge_m3s[
  peak_discharge_index
]

maximum_discharge_cfs <- event_data$discharge_cfs[
  peak_discharge_index
]

peak_precip_time <- event_data$time[
  peak_precip_index
]

peak_discharge_time <- event_data$time[
  peak_discharge_index
]

lag_hours <- (
  event_data$elapsed_hr[peak_discharge_index] -
    event_data$elapsed_hr[peak_precip_index]
)

initial_discharge_m3s <- event_data$discharge_m3s[1]

final_discharge_m3s <- tail(
  event_data$discharge_m3s,
  1
)

# Identify first and last positive rainfall
# observations within the selected event.

wet_positions <- which(
  event_data$precip_mm > 0
)

if (length(wet_positions) == 0L) {
  stop("No positive rainfall in selected event.")
}

first_rain_time <- event_data$time[
  min(wet_positions)
]

last_rain_time <- event_data$time[
  max(wet_positions)
]


# ------------------------------------------------------------
# 11. CREATE EVENT METRICS TABLE
# ------------------------------------------------------------

# Organized in a long-format table:
#
# Category | Metric | Value | Unit | Description

metric_row <- function(
    category,
    metric,
    value,
    unit,
    description
) {
  
  data.frame(
    Category = category,
    Metric = metric,
    Value = as.character(value),
    Unit = unit,
    Description = description,
    stringsAsFactors = FALSE
  )
}

metrics <- do.call(
  rbind,
  list(
    
    # --------------------------------------------------------
    # EVENT IDENTIFICATION
    # --------------------------------------------------------
    
    metric_row(
      "Event identification",
      "Watershed",
      "Van Duzen River",
      "",
      "Basin upstream of USGS gage 11478500"
    ),
    
    metric_row(
      "Event identification",
      "Selection method",
      "Instructor-selected rainfall pulse",
      "",
      paste(
        "Distinct rainfall pulse and discharge response",
        "within the larger January 2016 storm"
      )
    ),
    
    metric_row(
      "Event identification",
      "Event start",
      format_utc(event_start),
      "UTC",
      "Beginning of selected analysis window"
    ),
    
    metric_row(
      "Event identification",
      "Event end",
      format_utc(event_end),
      "UTC",
      "End of selected analysis window before next rain pulse"
    ),
    
    metric_row(
      "Event identification",
      "Elapsed event duration",
      event_duration_hr,
      "hours",
      "Time between first and last selected observations"
    ),
    
    metric_row(
      "Event identification",
      "Event observations",
      nrow(event_data),
      "hourly records",
      "Includes both starting and ending hourly observations"
    ),
    
    metric_row(
      "Event identification",
      "First positive rainfall",
      first_rain_time,
      "UTC",
      "First nonzero precipitation within selected window"
    ),
    
    metric_row(
      "Event identification",
      "Last positive rainfall",
      last_rain_time,
      "UTC",
      "Last nonzero precipitation within selected window"
    ),
    
    
    # --------------------------------------------------------
    # CONTEXT WINDOW
    # --------------------------------------------------------
    
    metric_row(
      "Context window",
      "Full data start",
      format_utc(data_start),
      "UTC",
      "Includes 12 hours preceding selected event"
    ),
    
    metric_row(
      "Context window",
      "Full data end",
      format_utc(data_end),
      "UTC",
      "Includes 12 hours following selected event"
    ),
    
    metric_row(
      "Context window",
      "Context on each side",
      context_hours,
      "hours",
      "Context excluded from event-specific metrics"
    ),
    
    metric_row(
      "Context window",
      "Total hourly records",
      nrow(hourly_data),
      "records",
      "Selected event plus preceding and following context"
    ),
    
    
    # --------------------------------------------------------
    # PRECIPITATION METRICS
    # --------------------------------------------------------
    
    metric_row(
      "Precipitation",
      "Total event precipitation",
      round(total_precip_mm, 3),
      "mm",
      "Sum of observed hourly precipitation"
    ),
    
    metric_row(
      "Precipitation",
      "Total event precipitation - original units",
      round(total_precip_in, 3),
      "inches",
      "Original Bridgeville measurement units"
    ),
    
    metric_row(
      "Precipitation",
      "Maximum hourly precipitation",
      round(maximum_precip_mm, 3),
      "mm/hr",
      "Largest observed hourly rainfall accumulation"
    ),
    
    metric_row(
      "Precipitation",
      "Maximum hourly precipitation - original units",
      round(maximum_precip_in, 3),
      "in/hr",
      "Original Bridgeville measurement units"
    ),
    
    metric_row(
      "Precipitation",
      "Time of maximum precipitation",
      peak_precip_time,
      "UTC",
      "Timestamp of maximum hourly precipitation"
    ),
    
    
    # --------------------------------------------------------
    # DISCHARGE METRICS
    # --------------------------------------------------------
    
    metric_row(
      "Discharge",
      "Peak observed discharge",
      round(maximum_discharge_m3s, 3),
      "m3/s",
      "Maximum observed hourly river discharge"
    ),
    
    metric_row(
      "Discharge",
      "Peak observed discharge - original units",
      maximum_discharge_cfs,
      "cfs",
      "Original USGS measurement units"
    ),
    
    metric_row(
      "Discharge",
      "Time of peak discharge",
      peak_discharge_time,
      "UTC",
      "Timestamp of maximum observed discharge"
    ),
    
    metric_row(
      "Discharge",
      "Initial observed discharge",
      round(initial_discharge_m3s, 3),
      "m3/s",
      "Observed discharge at selected event start"
    ),
    
    metric_row(
      "Discharge",
      "Final observed discharge",
      round(final_discharge_m3s, 3),
      "m3/s",
      "Observed discharge at selected event end"
    ),
    
    metric_row(
      "Discharge",
      "Rainfall-to-discharge lag",
      lag_hours,
      "hours",
      "Elapsed time between rainfall and discharge peaks"
    ),
    
    
    # --------------------------------------------------------
    # DATA COMPLETENESS
    # --------------------------------------------------------
    
    metric_row(
      "Data completeness",
      "Missing event precipitation",
      event_missing_precip,
      "hours",
      "Missing or invalid selected-event rainfall"
    ),
    
    metric_row(
      "Data completeness",
      "Missing event discharge",
      event_missing_discharge,
      "hours",
      "Missing or invalid selected-event discharge"
    ),
    
    metric_row(
      "Data completeness",
      "Selected event completeness",
      round(event_complete_pct, 2),
      "%",
      "Hourly records containing both valid measurements"
    ),
    
    metric_row(
      "Data completeness",
      "Missing full-window precipitation",
      full_missing_precip,
      "hours",
      "Missing rainfall including contextual hours"
    ),
    
    metric_row(
      "Data completeness",
      "Missing full-window discharge",
      full_missing_discharge,
      "hours",
      "Missing discharge including contextual hours"
    ),
    
    metric_row(
      "Data completeness",
      "Full-window completeness",
      round(full_complete_pct, 2),
      "%",
      "Complete paired observations across all 62 hours"
    ),
    
    
    # --------------------------------------------------------
    # SOURCES AND PROCESSING DOCUMENTATION
    # --------------------------------------------------------
    
    metric_row(
      "Documentation",
      "Precipitation source",
      "CDEC Bridgeville (BGV), Sensor 16",
      "",
      basename(precip_file)
    ),
    
    metric_row(
      "Documentation",
      "Discharge source",
      "USGS station 11478500",
      "",
      basename(discharge_file)
    ),
    
    metric_row(
      "Documentation",
      "Time zone",
      "UTC",
      "",
      "ISO 8601 timestamps with Z suffix"
    ),
    
    metric_row(
      "Documentation",
      "Temporal resolution",
      1,
      "hour",
      "Original hourly observations aligned by timestamp"
    ),
    
    metric_row(
      "Documentation",
      "Precipitation conversion",
      inches_to_mm,
      "mm/in",
      "Multiply original inches by 25.4"
    ),
    
    metric_row(
      "Documentation",
      "Discharge conversion",
      cfs_to_m3s,
      "(m3/s)/cfs",
      "Multiply original cfs by conversion factor"
    ),
    
    metric_row(
      "Documentation",
      "Precipitation quality control",
      "Valid observations only",
      "",
      "Original Bridgeville quality-control flag retained"
    ),
    
    metric_row(
      "Documentation",
      "Missing-value treatment",
      "NA",
      "",
      "Missing values not interpolated or replaced with zero"
    ),
    
    metric_row(
      "Documentation",
      "Baseflow treatment",
      "None at preparation stage",
      "",
      "Discharge represents total observed river flow"
    ),
    
    metric_row(
      "Documentation",
      "Effective precipitation",
      "Not yet calculated",
      "",
      "Apply documented runoff coefficient in subsequent step"
    ),
    
    metric_row(
      "Documentation",
      "Window limitation",
      "Selected pulse within larger storm",
      "",
      paste(
        "River remains in recession at event end;",
        "not a fully independent storm"
      )
    )
  )
)


# ------------------------------------------------------------
# 12. FINAL VALIDATION
# ------------------------------------------------------------

stopifnot(
  
  nrow(hourly_data) == 62L,
  
  nrow(event_data) == 38L,
  
  !anyDuplicated(hourly_data$time),
  
  all(diff(hourly_data$elapsed_hr) == 1),
  
  sum(hourly_data$event_phase == "Pre-event") == 12L,
  
  sum(hourly_data$event_phase == "Post-event") == 12L,
  
  all(event_data$precip_mm >= 0),
  
  all(event_data$discharge_m3s >= 0)
  
)


# ------------------------------------------------------------
# 13. EXPORT CSV FILES
# ------------------------------------------------------------

# No row-number column.
# Missing measurements explicitly recorded as NA.
#
# Both files can be opened in Microsoft Excel
# and imported directly into RStudio.

write.csv(
  hourly_data,
  file = hourly_output,
  row.names = FALSE,
  na = "NA",
  fileEncoding = "UTF-8"
)

write.csv(
  metrics,
  file = summary_output,
  row.names = FALSE,
  na = "NA",
  fileEncoding = "UTF-8"
)


# ------------------------------------------------------------
# 14. CONSOLE SUMMARY
# ------------------------------------------------------------

cat("\n")
cat("============================================\n")
cat("VAN DUZEN RIVER FINAL PROJECT\n")
cat("EVENT DATA PREPARATION COMPLETE\n")
cat("============================================\n")

cat(
  "\nSelected event:",
  format_utc(event_start),
  "through",
  format_utc(event_end),
  "\n"
)

cat(
  "Elapsed event duration:",
  event_duration_hr,
  "hours\n"
)

cat(
  "Selected-event observations:",
  nrow(event_data),
  "\n"
)

cat(
  "Full-window observations:",
  nrow(hourly_data),
  "\n"
)

cat(
  "\nTotal event precipitation:",
  round(total_precip_mm, 3),
  "mm\n"
)

cat(
  "Maximum hourly precipitation:",
  round(maximum_precip_mm, 3),
  "mm/hr\n"
)

cat(
  "Peak discharge:",
  round(maximum_discharge_m3s, 3),
  "m3/s\n"
)

cat(
  "Rainfall-to-discharge lag:",
  lag_hours,
  "hours\n"
)

cat(
  "\nSelected-event completeness:",
  event_complete_pct,
  "%\n"
)

cat(
  "Full-window completeness:",
  full_complete_pct,
  "%\n"
)

cat("\nBaseflow subtraction: None\n")
cat("Interpolation: None\n")

cat("\nHOURLY DATA CSV:\n")
cat(hourly_output, "\n")

cat("\nMETRICS AND METADATA CSV:\n")
cat(summary_output, "\n")

cat("\nFinished.\n")
