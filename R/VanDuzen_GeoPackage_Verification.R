
# ============================================================
# VAN DUZEN FINAL PROJECT
# GeoPackage verification
# ============================================================

if (!requireNamespace("sf", quietly = TRUE)) {
  install.packages("sf")
}

library(sf)

folder <- getwd()

gpkg <- file.path(
  "data",
  "Van_Duzen_Final_Project.gpkg"
)

# Confirm file exists
stopifnot(file.exists(gpkg))

# Inspect available layers
st_layers(gpkg)

# Import spatial data
reaches <- st_read(gpkg, layer = "reaches")
gage <- st_read(gpkg, layer = "gage")

# Feature counts
cat("\nReach count:", nrow(reaches))
cat("\nGage count:", nrow(gage))

# Coordinate reference systems
cat("\nReach EPSG:", st_crs(reaches)$epsg)
cat("\nGage EPSG:", st_crs(gage)$epsg)

# Required attribute fields
required_fields <- c(
  "reach_id",
  "from_node",
  "to_node",
  "strahler_order",
  "length_m",
  "elev_up_m",
  "elev_dn_m",
  "slope_dec",
  "slope_pct"
)

cat("\n\nMissing required fields:\n")
print(setdiff(required_fields, names(reaches)))

# Attribute completeness
cat("\nMissing attribute values:\n")
print(colSums(is.na(
  st_drop_geometry(reaches)[required_fields]
)))

# Reach ID uniqueness
cat("\nDuplicate reach IDs:",
    sum(duplicated(reaches$reach_id)))

# Geometry validity
cat("\nInvalid reach geometries:",
    sum(!st_is_valid(reaches), na.rm = TRUE))

cat("\nEmpty reach geometries:",
    sum(st_is_empty(reaches)))

cat("\nInvalid reach lengths:",
    sum(is.na(reaches$length_m) |
          reaches$length_m <= 0))

# Strahler order distribution
cat("\n\nStrahler order distribution:\n")
print(table(reaches$strahler_order))

# Reach length summary
cat("\nReach lengths (meters):\n")
print(summary(reaches$length_m))

# Slope summary
cat("\nReach slopes (percent):\n")
print(summary(reaches$slope_pct))

# Visual verification
gage_plot <- st_transform(gage, st_crs(reaches))

plot(
  st_geometry(reaches),
  col = "steelblue",
  lwd = 0.4,
  main = "Van Duzen River Synthetic Stream Network"
)

plot(
  st_geometry(gage_plot),
  add = TRUE,
  col = "red",
  pch = 19,
  cex = 1.5
)
