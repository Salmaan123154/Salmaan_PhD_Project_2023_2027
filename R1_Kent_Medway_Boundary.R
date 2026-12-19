# ==============================================================================
# Boundary Kent and Medway
# ------------------------------------------------------------------------------
# Purpose : Build the combined administrative boundary of Kent county and
#           Medway unitary authority from the ONS counties / unitary boundaries,
#           for use as the study-area extent in the analysis.
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Dependencies
# ------------------------------------------------------------------------------
library(sf)  # read / write / handle spatial vector data

# ------------------------------------------------------------------------------
# 0.1 Working directory
# ------------------------------------------------------------------------------
setwd("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD thesis/Analysis")

# ==============================================================================
# 1. Load admin boundaries and extract Kent and Medway
# ==============================================================================

# Load counties / unitary boundaries once (skip if already in the environment)
if (!exists("counties")) {
  counties <- st_read("counties_and_unitary_20m.geojson")
}

# Kent county boundary
kent_admin_boundary <- counties[counties$CTYUA23NM == "Kent", ]

# Medway unitary authority boundary
Medway_admin_boundary <- counties[counties$CTYUA23NM == "Medway", ]

# ==============================================================================
# 2. Combine Kent and Medway into a single study-area boundary
# ==============================================================================
kent_and_medway_boundary <- st_union(kent_admin_boundary, Medway_admin_boundary)
write_gpkg <- function(x, path) {
  if (file.exists(path)) {
    file.remove(path)
  }
  st_write(x, path)
}
write_gpkg(kent_and_medway_boundary, "kent_medway_boundary.gpkg")
