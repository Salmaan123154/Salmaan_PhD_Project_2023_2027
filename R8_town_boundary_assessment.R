# ==============================================================================
# Compare administrative/statistical boundaries against coastal towns
# Kent and Medway - LAD, Ward, Parish, BUA (all GeoJSON)
# ==============================================================================

library(sf)
library(dplyr)
library(tidyr)

## Working directory
setwd("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD thesis/Analysis")

# ------------------------------------------------------------------------------
# 1. Load your data (GeoJSON)
# ------------------------------------------------------------------------------
towns       <- st_read("kent_medway_towns.gpkg")
la_district <- st_read("lad_Kent_Medway.geojson")
ward        <- st_read("ward_bound_Kent_Medway.geojson")
parish      <- st_read("Parish_bound_Kent_Medway.geojson")
bua         <- st_read("bua_2022_kent_medway.geojson")

# ------------------------------------------------------------------------------
# 2. INSPECT FIRST — check geometry type and column names before joining
#    (run this section on its own and look at the output before continuing)
# ------------------------------------------------------------------------------
st_geometry_type(towns)[1]        # should be POINT (or MULTIPOINT) for centroids
st_geometry_type(la_district)[1]  # should be POLYGON / MULTIPOLYGON
st_geometry_type(ward)[1]
st_geometry_type(parish)[1]
st_geometry_type(bua)[1]

names(towns)        # find your town name column, e.g. "town_name", "Name"
names(la_district)  # find your LAD id/name column, e.g. "LAD23CD", "LAD23NM"
names(ward)          # e.g. "WD23CD", "WD23NM"
names(parish)        # e.g. "PAR23CD", "PAR23NM"
names(bua)           # e.g. "BUA22CD", "BUA22NM"

# >>> Edit these four lines to match your actual column names before continuing <<<
la_id_col     <- "LAD21NM"   # <- change to your actual LA district ID/name column
ward_id_col   <- "WD24NM"    # <- change to your actual ward ID/name column
parish_id_col <- "PAR22NM"   # <- change to your actual parish ID/name column
bua_id_col    <- "BUA22NM"   # <- change to your actual BUA ID/name column
town_name_col <- "name1"

# ------------------------------------------------------------------------------
# 3. Align coordinate reference systems (British National Grid = EPSG:27700)
# ------------------------------------------------------------------------------
st_crs(towns)        # check current CRS of each — GeoJSON is often EPSG:4326 (WGS84)
st_crs(la_district)

towns       <- st_transform(towns, 27700)
la_district <- st_transform(la_district, 27700)
ward        <- st_transform(ward, 27700)
parish      <- st_transform(parish, 27700)
bua         <- st_transform(bua, 27700)

# ------------------------------------------------------------------------------
# 4. Point-in-polygon join: which boundary unit does each town centroid fall in?
# ------------------------------------------------------------------------------
join_town_to_boundary <- function(towns, boundary, id_col, label) {
  st_join(towns, boundary[, id_col], join = st_within) %>%
    st_drop_geometry() %>%
    rename(boundary_id = all_of(id_col)) %>%
    mutate(boundary_type = label)
}

town_la     <- join_town_to_boundary(towns, la_district, la_id_col,     "LA District")
town_ward   <- join_town_to_boundary(towns, ward,        ward_id_col,   "Ward")
town_parish <- join_town_to_boundary(towns, parish,      parish_id_col, "Parish")
town_bua    <- join_town_to_boundary(towns, bua,         bua_id_col,    "BUA")

all_joins <- bind_rows(town_la, town_ward, town_parish, town_bua)

# Check for towns that didn't match any boundary (NA boundary_id) — usually means
# a CRS mismatch or a centroid sitting just outside a polygon edge
all_joins %>% filter(is.na(boundary_id)) %>% count(boundary_type)

# ------------------------------------------------------------------------------
# 5. Total boundary units in Kent and Medway (from the boundary layers themselves,
#    NOT from the join — counts every unit whether or not a town falls inside it)
# ------------------------------------------------------------------------------
total_units <- tibble::tibble(
  boundary_type    = c("LA District", "Ward", "Parish", "BUA"),
  total_units_area = c(
    n_distinct(st_drop_geometry(la_district)[["LAD21CD"]]),
    n_distinct(st_drop_geometry(ward)[["WD24CD"]]),
    n_distinct(st_drop_geometry(parish)[["PAR22CD"]]),
    n_distinct(st_drop_geometry(bua)[["BUA22CD"]])
  )
)

# ------------------------------------------------------------------------------
# 6. Summarise: of the units that contain a town, how many towns fall in each?
# ------------------------------------------------------------------------------
town_summary <- all_joins %>%
  group_by(boundary_type, boundary_id) %>%
  summarise(n_towns = n(), .groups = "drop") %>%
  group_by(boundary_type) %>%
  summarise(
    units_containing_a_town   = n_distinct(boundary_id),
    units_with_single_town    = sum(n_towns == 1),
    units_with_multiple_towns = sum(n_towns > 1)
  )

# Combine: total units (first column) + how those units relate to towns
summary_table <- total_units %>%
  left_join(town_summary, by = "boundary_type") %>%
  mutate(
    pct_single_town_units = round(100 * units_with_single_town / total_units_area, 1)
  ) %>%
  select(boundary_type, total_units_area, units_containing_a_town,
         units_with_single_town, units_with_multiple_towns, pct_single_town_units)

print(summary_table)

write.csv(summary_table, "table_5x_boundary_comparison_kent_medway.csv", row.names = FALSE)