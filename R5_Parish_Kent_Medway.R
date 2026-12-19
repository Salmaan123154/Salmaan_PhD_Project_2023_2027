# =============================================================================
# Extract Civil Parishes within Kent and Medway
# + Plot parishes around Herne Bay and Whitstable, labelled by parish name
# =============================================================================

library(sf)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(maptiles)
library(tidyterra)
library(cowplot)
library(rnaturalearth)

# ---- Inputs -----------------------------------------------------------------
# Edit these paths to match your local file locations
parish_input_fn     <- "Parish_bound.geojson"
kent_medway_fn        <- "kent_medway_boundary.gpkg"
output_fn             <- "Parish_bound_Kent_Medway.geojson"
towns_fn              <- "kent_medway_towns.gpkg"     # town point layer, needs a name column (e.g. name1)

# ---- Load data ----------------------------------------------------------------
parish_bound <- st_read(parish_input_fn)
kent_and_medway_boundary <- st_read(kent_medway_fn)
towns <- st_read(towns_fn)

# ---- Reproject and validate ---------------------------------------------------
parish_bound <- st_transform(parish_bound, 27700) %>% st_make_valid()
kent_and_medway_boundary <- st_transform(kent_and_medway_boundary, 27700) %>% st_make_valid()
towns <- st_transform(towns, 27700)

# ---- Area-overlap extraction ---------------------------------------------------
# Keeps parishes where more than 80% of their area falls inside Kent & Medway.
# A higher threshold is used here since parishes are small and slivers of
# overlap at the boundary are more likely to be noise rather than genuine membership.
parish_bound$area_total <- st_area(parish_bound)
overlap <- st_intersection(parish_bound, kent_and_medway_boundary)
overlap$area_overlap <- st_area(overlap)

Kent_parish <- overlap %>%
  mutate(pct_overlap = as.numeric(area_overlap / area_total)) %>%
  filter(pct_overlap > 0.5) %>%
  select(PAR22CD, PAR22NM, pct_overlap) %>%
  arrange(desc(pct_overlap))

print(Kent_parish$PAR22NM)

# ---- Write output ---------------------------------------------------------
if (file.exists(output_fn)) {
  file.remove(output_fn)
}
st_write(Kent_parish, output_fn)

# =============================================================================
# Focus on parishes spanning Herne Bay and Whitstable
# =============================================================================

# --- Locate the town points ---
# Adjust "name1" / town names if your towns layer uses different values
herne_bay_town  <- towns %>% filter(name1 == "Herne Bay")
whitstable_town <- towns %>% filter(name1 == "Whitstable")

if (nrow(herne_bay_town) == 0) {
  stop("Herne Bay not found in towns layer — check the name column/value.")
}
if (nrow(whitstable_town) == 0) {
  stop("Whitstable not found in towns layer — check the name column/value.")
}

# --- Define a crop extent spanning both towns, with a margin ---
# Union the two town points, buffer, then take the bbox — this guarantees
# both towns fall inside the crop, plus some surrounding context.
towns_of_interest_bng <- bind_rows(herne_bay_town, whitstable_town)
# --- Define "nearby" parishes for highlighting (same idea as the wards script) ---
nearby_buffer <- st_union(
  st_buffer(herne_bay_town, dist = 5000),
  st_buffer(whitstable_town, dist = 2000)
)

nearby_parish_codes <- Kent_parish$PAR22CD[st_intersects(
  Kent_parish, nearby_buffer, sparse = FALSE)]

crop_bbox_bng    <- st_buffer(st_union(towns_of_interest_bng), dist = 4000) %>% st_bbox()

# Extend left (west) and right (east) — values in metres, BNG units
crop_bbox_bng["xmin"] <- crop_bbox_bng["xmin"] - 3000
crop_bbox_bng["xmax"] <- crop_bbox_bng["xmax"] + 3000
crop_bbox_bng["ymin"] <- crop_bbox_bng["ymin"] - 4000 
crop_extent_bng  <- st_as_sfc(crop_bbox_bng)

# =============================================================================
# Plot: ALL parishes plotted, view cropped around Herne Bay & Whitstable
# =============================================================================

# --- Compute centroids for ALL parishes in 27700 (projected, valid) BEFORE reprojecting ---
# Doing this in BNG avoids s2 "Loop is not valid" errors that can appear
# when st_centroid() is run on WGS84 geometries reprojected from BNG.
parish_centroids_bng <- st_centroid(Kent_parish)

# --- Reproject everything to WGS84 for basemap tiles / ggplot mapping ---
Kent_parish_wgs84      <- st_transform(Kent_parish, 4326)
parish_centroids_wgs84 <- st_transform(parish_centroids_bng, 4326)
herne_bay_town_wgs84    <- st_transform(herne_bay_town, 4326)
whitstable_town_wgs84   <- st_transform(whitstable_town, 4326)
crop_extent_wgs84       <- st_transform(crop_extent_bng, 4326)
crop_bbox_wgs84         <- st_bbox(crop_extent_wgs84)

# --- Flag nearby parishes for highlighting (used in both main map and inset) ---
Kent_parish_wgs84 <- Kent_parish_wgs84 %>%
  mutate(is_nearby = PAR22CD %in% nearby_parish_codes)

# --- Only label parishes whose centroid falls within the crop extent ---
# (labelling all ~300 parishes in Kent would be slow and mostly invisible anyway,
# since coord_sf() crops the *view*, not the data passed to geom_label_repel())
parish_centroids_in_view <- parish_centroids_wgs84[st_intersects(
  parish_centroids_wgs84, crop_extent_wgs84, sparse = FALSE), ]

parish_labels <- parish_centroids_in_view %>%
  st_coordinates() %>%
  as.data.frame() %>%
  bind_cols(st_drop_geometry(
    Kent_parish_wgs84[match(parish_centroids_in_view$PAR22CD, Kent_parish_wgs84$PAR22CD), ]
  ))

# --- Town labels (Herne Bay + Whitstable) ---
towns_of_interest_wgs84 <- bind_rows(herne_bay_town_wgs84, whitstable_town_wgs84)

town_labels <- towns_of_interest_wgs84 %>%
  st_coordinates() %>%
  as.data.frame() %>%
  bind_cols(st_drop_geometry(towns_of_interest_wgs84))

# --- Basemap for the cropped extent ---
basemap_towns <- get_tiles(crop_extent_wgs84, provider = "CartoDB.PositronNoLabels",
                           zoom = 11, crop = FALSE)

# --- Main map: ALL parishes drawn, but view cropped via coord_sf() ---
herne_bay_parishes_main <- ggplot() +
  geom_spatraster_rgb(data = basemap_towns) +
  geom_sf(data = Kent_parish_wgs84, fill = "forestgreen", alpha = 0.15,
          color = "black", linewidth = 0.6) +
  geom_sf(data = towns_of_interest_wgs84, shape = 21, fill = "salmon",
          color = "black", size = 3, stroke = 0.8) +
  
  # --- Parish labels: italic, muted grey, smaller — background context ---
  geom_label_repel(
    data = parish_labels,
    aes(X, Y, label = PAR22NM),
    size = 4, fontface = "bold",
    fill = "white",
    color = "grey30",
    alpha = 0.85,
    label.size = 0.15,
    label.padding = unit(0.12, "lines"),
    label.r = unit(0.1, "lines"),
    max.overlaps = Inf,
    box.padding = 0.25,
    segment.color = "grey60",
    seed = 42
  ) +
  
  # --- Town labels: bold, salmon accent — the focal points ---
  geom_label_repel(
    data = town_labels,
    aes(X, Y, label = name1),
    size = 4, fontface = "bold",
    fill = "salmon",
    color = "black",
    alpha = 0.95,
    label.size = 0.3,
    label.padding = unit(0.2, "lines"),
    label.r = unit(0.1, "lines"),
    max.overlaps = Inf,
    box.padding = 0.4,
    segment.color = "black",
    seed = 42
  ) +
  
  coord_sf(
    xlim = c(crop_bbox_wgs84["xmin"], crop_bbox_wgs84["xmax"]),
    ylim = c(crop_bbox_wgs84["ymin"], crop_bbox_wgs84["ymax"]),
    expand = FALSE
  ) +
  labs(x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    panel.grid = element_line(color = "grey60", linewidth = 0.2),
    panel.background = element_rect(fill = "white")
  )

herne_bay_parishes_main

# =============================================================================
# Insets: Kent county + UK
# =============================================================================

# --- Kent & Medway outline (reuse the boundary already loaded above) ---
kent_and_medway_wgs84 <- st_transform(kent_and_medway_boundary, 4326)

# --- UK outline ---
uk <- ne_countries(scale = "medium", country = "United Kingdom", returnclass = "sf")

# --- Inset 1: UK outline, with Kent & Medway highlighted ---
uk_inset <- ggplot() +
  geom_sf(data = uk, fill = "grey95", color = "black", linewidth = 0.3) +
  geom_sf(data = kent_and_medway_wgs84, fill = "steelblue", color = "black", linewidth = 0.5) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black"))

# --- Inset 2: Kent & Medway outline, with the selected wards highlighted ---
kent_inset <- ggplot() +
  geom_sf(data = Kent_parish_wgs84, aes(fill = is_nearby),
          color = "black", linewidth = 0.2) +
  scale_fill_manual(values = c(`TRUE` = "salmon", `FALSE` = "steelblue"), guide = "none") +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black"))

# --- Place both insets on the main map, side by side ---
herne_bay_parishes_final <- ggdraw() +
  draw_plot(herne_bay_parishes_main) +
  draw_plot(uk_inset,         x = 0.72, y = 0.40, width = 0.25, height = 0.35) +
  draw_plot(kent_inset, x = 0.62, y = 0.06, width = 0.25, height = 0.25)+
  draw_line(
    x = c(0.835, 0.755), y = c(0.40, 0.31),
    color = "black", linewidth = 0.6,
    arrow = grid::arrow(length = unit(0.1, "inches"), type = "closed")
  )

herne_bay_parishes_final




# --- Define "nearby" parishes for highlighting (same idea as the wards script) ---
nearby_buffer <- st_union(
  st_buffer(herne_bay_town, dist = 5000),
  st_buffer(whitstable_town, dist = 2000)
)

nearby_parish_codes <- Kent_parish$PAR22CD[st_intersects(
  Kent_parish, nearby_buffer, sparse = FALSE)]

Kent_parish_wgs84 <- Kent_parish_wgs84 %>%
  mutate(is_nearby = PAR22CD %in% nearby_parish_codes)

# --- Inset 2: all Kent parishes, with the ones near Herne Bay/Whitstable highlighted ---
kent_inset <- ggplot() +
  geom_sf(data = Kent_parish_wgs84, aes(fill = is_nearby),
          color = "black", linewidth = 0.2) +
  scale_fill_manual(values = c(`TRUE` = "salmon", `FALSE` = "steelblue"), guide = "none") +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black"))

# --- Place both insets on the main map, side by side ---
herne_bay_parishes_final <- ggdraw() +
  draw_plot(herne_bay_parishes_main) +
  draw_plot(uk_inset,         x = 0.72, y = 0.40, width = 0.25, height = 0.35) +
  draw_plot(kent_inset, x = 0.62, y = 0.06, width = 0.25, height = 0.25)+
  draw_line(
    x = c(0.835, 0.755), y = c(0.40, 0.31),
    color = "black", linewidth = 0.6,
    arrow = grid::arrow(length = unit(0.1, "inches"), type = "closed")
  )
herne_bay_parishes_final
# ggsave("outputs/figure_herne_bay_whitstable_parishes_cropped.png", herne_bay_parishes_final,
#        width = 9, height = 7, dpi = 300)
