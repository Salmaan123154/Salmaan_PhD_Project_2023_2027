# ==============================================================================
# 01_towns_kent_medway.R
# ------------------------------------------------------------------------------
# Purpose : Extract the list of towns in Kent and Medway from the Ordnance Survey
#           OS Open Names dataset, and build a single point layer of all town
#           centroids used downstream in the analysis.
#
#
# Notes   : Canterbury holds city status by Royal Charter but is treated as a
#           town for this analysis (rationale documented in the report chapter)
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Dependencies
# ------------------------------------------------------------------------------
library(sf)          # read / write / handle spatial vector data
library(dplyr)       # filter() and the %>% pipe
library(data.table)  # fast subsetting of the OS Open Names table
# Working directory

# ------------------------------------------------------------------------------
# 0.1 Working directory
# ------------------------------------------------------------------------------
setwd("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD 2nd/Analysis")

# ==============================================================================
# 1. Towns in Kent and Medway
# ==============================================================================

# ------------------------------------------------------------------------------
# 1.0 load in OS Open Names 
# ------------------------------------------------------------------------------
place    <- st_read("opname_gb.gpkg", quiet = TRUE)   # OS Open Names (GB)
place    <- data.table(place)
place_se <- place[region == "South East"]             # extract South East

# ------------------------------------------------------------------------------
# 1.1 Split the South East extract by place type
# ------------------------------------------------------------------------------
place_towns_se <- place_se %>%
  filter(local_type == "Town")     # towns

place_cities_se <- place_se %>%
  filter(local_type == "City")     # cities

# ------------------------------------------------------------------------------
# 1.2 Towns in Kent county
# ------------------------------------------------------------------------------
kent_towns <- place_towns_se %>%
  filter(county_unitary == "Kent")

# ------------------------------------------------------------------------------
# 1.3 Towns in Medway unitary authority
# ------------------------------------------------------------------------------
medway_towns <- place_towns_se %>%
  filter(county_unitary == "Medway")

# ------------------------------------------------------------------------------
# 1.4 Merge Kent and Medway towns
# ------------------------------------------------------------------------------
# Total towns in Kent and Medway: 38.
kent_medway_towns <- rbind(kent_towns, medway_towns)

# ==============================================================================
# 2. Treat Canterbury as a town
# ==============================================================================
# Canterbury is a city but is included with the towns here; the reasoning is
# set out in the report chapter. Extract its centroid and append it.

canterbury_city <- place_cities_se %>%
  filter(name1 == "Canterbury")

# Append Canterbury to the town list
kent_medway_towns <- rbind(kent_medway_towns, canterbury_city)

# ==============================================================================
# 3. Save the final merged layer
# ==============================================================================
# Replaces the repeated "if file exists -> remove -> st_write" block.
write_gpkg <- function(x, path) {
  if (file.exists(path)) {
    file.remove(path)
  }
  st_write(x, path)
}
write_gpkg(kent_medway_towns, "kent_medway_towns.gpkg")
kent_medway_towns <- st_read("kent_medway_towns.gpkg")