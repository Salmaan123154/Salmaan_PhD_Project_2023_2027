# ==============================================================================
# 03_LSOA_PWC_nPOP_KM.R
# ------------------------------------------------------------------------------
# Purpose : Build the Kent & Medway LSOA layer used by the coastalness analysis:
#           2011 LSOA population-weighted centroids (PWCs) clipped to the study
#           area, with Census 2011 total population attached.
#
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Dependencies
# ------------------------------------------------------------------------------
library(sf)      # spatial vector I/O and operations
library(dplyr)   # left_join(), select(), the %>% pipe
library(readxl)  # read_xlsx() for the population table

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
# 1. Study area and LSOA population-weighted centroids (Kent & Medway)
# ==============================================================================

# Combined Kent + Medway boundary (from script "R1_Kent_Medway_Boundary.R")
kent_and_medway_boundary <- st_read("kent_medway_boundary.gpkg")

# 2011 LSOA population-weighted centroids, clipped to the study area
lsoa_PWC_2011 <- st_read("lsoa_2011_population_weighted_centroid.geojson", quiet = TRUE)
lsoa_PWC_2011 <- st_transform(lsoa_PWC_2011, crs = st_crs(kent_and_medway_boundary))
lsoa_PWC_KM   <- st_intersection(lsoa_PWC_2011, kent_and_medway_boundary)

# Standardise the LSOA code column name
colnames(lsoa_PWC_KM)[colnames(lsoa_PWC_KM) == "lsoa11cd"] <- "LSOA11CD"

# ==============================================================================
# 2. Attach Census 2011 LSOA population
# ==============================================================================
lsoa_population <- read_xlsx("pop_2011_age.xlsx")
colnames(lsoa_population)[colnames(lsoa_population) == "LSOA Code"] <- "LSOA11CD"

lsoa_population <- lsoa_population %>%
  select(LSOA11CD, total_pop = all_age_2011)

lsoa_PWC_pop_KM <- lsoa_PWC_KM %>%
  left_join(lsoa_population, by = "LSOA11CD")

# ==============================================================================
# 3. Save for downstream use
# ==============================================================================
write_overwrite(lsoa_PWC_pop_KM, "lsoa_PWC_pop_KM.geojson")
