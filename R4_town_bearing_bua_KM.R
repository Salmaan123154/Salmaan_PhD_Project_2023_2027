# ==============================================================================
# R4_town_bearing_bua_KM.R
# ------------------------------------------------------------------------------
# Purpose : Build the town-bearing Built-Up Area (BUA) layer for Kent & Medway:
#           clip the 2022 BUA boundaries to the study area, then keep only those
#           BUAs that contain a town centroid. This is the BUA layer used by the
#           coastalness analysis (script 05).
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Dependencies
# ------------------------------------------------------------------------------
library(sf)  # spatial vector I/O and operations

# ------------------------------------------------------------------------------
# 0.1 Helper: write a layer, overwriting any existing file
# ------------------------------------------------------------------------------
write_overwrite <- function(x, path) {
  if (file.exists(path)) {
    file.remove(path)
  }
  st_write(x, path)
}

# ==============================================================================
# 1. Load inputs
# ==============================================================================

# Study-area boundary (from script R1")
kent_and_medway_boundary <- st_read("kent_medway_boundary.gpkg")

# Town centroids (from script R2) -- needed for the st_contains filter below
kent_medway_towns <- st_read("kent_medway_towns.gpkg")

# ==============================================================================
# 2. Clip BUA boundaries to the study area
# ==============================================================================
bua_2022    <- st_read("bua_2021.geojson")
bua_2022    <- st_transform(bua_2022, crs = st_crs(kent_and_medway_boundary))
bua_2022_KM <- st_intersection(bua_2022, kent_and_medway_boundary)

# ==============================================================================
# 3. Keep only BUAs that contain a town centroid
# ==============================================================================
bua_2022_KM    <- st_transform(bua_2022_KM, crs = st_crs(kent_medway_towns))
bua_with_towns <- st_filter(bua_2022_KM, kent_medway_towns, .predicate = st_contains)

# ==============================================================================
# 4. Save for downstream use
# ==============================================================================
write_overwrite(bua_with_towns, "bua_with_towns.geojson")
write_overwrite(bua_2022_KM , "bua_2022_kent_medway.geojson")
