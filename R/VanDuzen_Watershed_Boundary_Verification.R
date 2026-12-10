
library(sf)

gpkg <- file.path(
  "data",
  "Van_Duzen_Final_Project.gpkg"
)

st_layers(gpkg)

boundary <- st_read(
  gpkg,
  layer = "watershed_boundary"
)

print(st_crs(boundary))
print(st_is_valid(boundary))

# Calculate watershed area in square kilometers
sum(as.numeric(st_area(boundary))) / 1e6
