# =============================================================================
# Extract Local Authority Districts (LAD, 2011) within Kent and Medway
# + Plot Canterbury LAD with town names
# =============================================================================

library(sf)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(maptiles)
library(tidyterra)
library(cowplot)

# ---- Inputs -----------------------------------------------------------------
# Edit these paths to match your local file locations
lad_input_fn      <- "LAD_2022.geojson"
kent_medway_fn     <- "kent_medway_boundary.gpkg"  # adjust to your source file
output_fn          <- "lad_Kent_Medway.geojson"
towns_fn           <- "kent_medway_towns.gpkg"     # town point layer, needs a name column (e.g. name1)

# ---- Load data ----------------------------------------------------------------
lad_bound <- st_read(lad_input_fn)
kent_and_medway_boundary <- st_read(kent_medway_fn)
towns <- st_read(towns_fn)

# ---- Reproject and validate ---------------------------------------------------
lad_bound <- st_transform(lad_bound, 27700) %>% st_make_valid()
kent_and_medway_boundary <- st_transform(kent_and_medway_boundary, 27700) %>% st_make_valid()
towns <- st_transform(towns, 27700) %>% st_make_valid()

# ---- Area-overlap extraction ---------------------------------------------------
# Keeps districts where more than 50% of their area falls inside Kent & Medway.
# This is more robust than st_within(), which can fail due to slight
# boundary misalignment between the 2021 LAD dataset and the county boundary.
lad_bound$area_total <- st_area(lad_bound)
overlap <- st_intersection(lad_bound, kent_and_medway_boundary)
overlap$area_overlap <- st_area(overlap)

kent_lads <- overlap %>%
  mutate(pct_overlap = as.numeric(area_overlap / area_total)) %>%
  filter(pct_overlap > 0.5) %>%
  select(LAD21CD, LAD21NM, pct_overlap) %>%
  arrange(desc(pct_overlap))

print(kent_lads$LAD21NM)

# ---- Write output ---------------------------------------------------------
if (file.exists(output_fn)) {
  file.remove(output_fn)
}
st_write(kent_lads, output_fn)

# =============================================================================
# Plotting helpers (shared with the other Kent & Medway figures)
# =============================================================================

# Filter a town layer to a given extent/polygon and return plain X/Y coords
# alongside the sf object, for use with geom_sf() + geom_label_repel().
filter_towns_to_extent <- function(towns_sf, extent_sfc) {
  towns_sf <- st_transform(towns_sf, st_crs(extent_sfc))
  in_extent <- towns_sf[st_intersects(towns_sf, extent_sfc, sparse = FALSE), ]
  coords <- in_extent %>%
    st_coordinates() %>%
    as.data.frame() %>%
    bind_cols(st_drop_geometry(in_extent))
  list(sf = in_extent, coords = coords)
}

# Shared label styling for geom_label_repel
town_label_layer <- function(coords_df, label_col = "name1") {
  geom_label_repel(
    data = coords_df,
    aes(X, Y, label = .data[[label_col]]),
    size = 3.5, fontface = "bold",
    fill = "white",
    color = "black",
    alpha = 0.85,
    label.size = 0.2,
    label.padding = unit(0.15, "lines"),
    label.r = unit(0.1, "lines"),
    max.overlaps = Inf,
    box.padding = 0.3,
    segment.color = "grey40"
  )
}

# =============================================================================
# Canterbury LAD figure
# =============================================================================

Canterbury_LAD <- kent_lads %>%
  filter(LAD21NM == "Canterbury")

# Reproject to WGS84 for basemap tiles / ggplot mapping
Canterbury_LAD_wgs84 <- st_transform(Canterbury_LAD, 4326)
kent_lads_wgs84       <- st_transform(kent_lads, 4326)

# --- Basemap for the Canterbury extent ---
basemap_canterbury <- get_tiles(Canterbury_LAD_wgs84, provider = "CartoDB.PositronNoLabels",
                                zoom = 11, crop = FALSE)

# --- Towns strictly within the Canterbury LAD polygon (not just its bbox) ---
canterbury_towns <- filter_towns_to_extent(towns, st_geometry(Canterbury_LAD_wgs84))

# --- Main map ---
canterbury_main <- ggplot() +
  geom_spatraster_rgb(data = basemap_canterbury) +
  geom_sf(data = Canterbury_LAD_wgs84, fill = NA, color = "black", linewidth = 1.5) +
  geom_sf(data = canterbury_towns$sf, shape = 21, fill = "salmon",
          color = "black", size = 4, stroke = 0.8) +
  town_label_layer(canterbury_towns$coords, "name1") +
  coord_sf(expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    panel.grid = element_line(color = "grey60", linewidth = 0.2),
    panel.background = element_rect(fill = "white")
  )

# --- Kent-level inset, with Canterbury highlighted among all Kent LADs ---
canterbury_inset <- ggplot() +
  geom_sf(data = kent_lads_wgs84, fill = "steelblue", color = "black", linewidth = 0.3) +
  geom_sf(data = Canterbury_LAD_wgs84, fill = "salmon", color = "black", linewidth = 0.5) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black"))

# ---- UK outline inset with Kent highlighted ---
uk_inset <- ggplot() +
  geom_sf(data = uk, fill = "grey95", color = "black", linewidth = 0.3) +
  geom_sf(data = kent_outline, fill = "steelblue", color = "black", linewidth = 0.5) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black"))

# --- Combine ---
canterbury_final <- ggdraw() +
  draw_plot(canterbury_main) +
  draw_plot(uk_inset,         x = 0.61, y = 0.40, width = 0.25, height = 0.35) +
  draw_plot(canterbury_inset, x = 0.55, y = 0.06, width = 0.25, height = 0.25) +
  draw_line(
    x = c(0.735, 0.685), y = c(0.40, 0.31),
    color = "black", linewidth = 0.6,
    arrow = grid::arrow(length = unit(0.1, "inches"), type = "closed")
  )

canterbury_final

# ggsave("outputs/figure_canterbury_lad_towns.png", canterbury_final,
#        width = 9, height = 7, dpi = 300)