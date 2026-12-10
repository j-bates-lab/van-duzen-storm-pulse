
# ============================================================
# VAN DUZEN FINAL PROJECT
# Final watershed containment verification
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

# Import all three spatial layers
reaches <- st_read(gpkg, layer = "reaches", quiet = TRUE)
gage <- st_read(gpkg, layer = "gage", quiet = TRUE)
boundary <- st_read(gpkg, layer = "watershed_boundary",
                    quiet = TRUE)

# Verify matching coordinate systems
stopifnot(
  st_crs(reaches) == st_crs(boundary),
  st_crs(reaches) == st_crs(gage)
)

# Unite boundary polygons into one basin geometry
basin <- st_union(st_geometry(boundary))

# Calculate basin area
area_km2 <- as.numeric(st_area(basin)) / 1e6
area_mi2 <- area_km2 / 2.58998811

cat("\nWATERSHED AREA\n")
cat("Area (km2):", area_km2, "\n")
cat("Area (mi2):", area_mi2, "\n")

# Check stream network containment
contained <- lengths(
  st_covered_by(reaches, basin)
) > 0

outside <- reaches[!contained, ]

cat("\nSPATIAL CONTAINMENT\n")
cat("Total reaches:", nrow(reaches), "\n")
cat("Fully contained reaches:", sum(contained), "\n")
cat("Reaches not fully contained:", nrow(outside), "\n")
cat("Percentage fully contained:",
    100 * mean(contained), "%\n")

# Check gage location
cat("\nGage within or on watershed boundary:",
    lengths(st_covered_by(gage, basin)) > 0, "\n")

# Visual verification
plot(
  basin,
  col = "grey95",
  border = "grey40",
  main = "Van Duzen River - Spatial Containment"
)

plot(
  st_geometry(reaches),
  add = TRUE,
  col = "steelblue",
  lwd = 0.4
)

if (nrow(outside) > 0) {
  plot(
    st_geometry(outside),
    add = TRUE,
    col = "orange",
    lwd = 2
  )
}

plot(
  st_geometry(gage),
  add = TRUE,
  col = "red",
  pch = 19,
  cex = 1.5
)

cat("\nVERIFICATION FINISHED\n")
