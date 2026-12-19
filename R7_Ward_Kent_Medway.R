# =============================================================================
# Extract Electoral Wards (December 2024) within Kent and Medway
# + Plot wards around Herne Bay and Whitstable, labelled by ward name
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
ward_input_fn       <- "Wards_December_2024.geojson"
kent_medway_fn       <- "kent_medway_boundary.gpkg"  # adjust to your source file
output_fn            <- "Ward_bound_Kent_Medway.geojson"
towns_fn             <- "kent_medway_towns.gpkg"     # town point layer, needs a name column (e.g. name1)

# ---- Load data ----------------------------------------------------------------
ward_bound <- st_read(ward_input_fn)
kent_and_medway_boundary <- st_read(kent_medway_fn)
towns <- st_read(towns_fn)

# ---- Reproject and validate ---------------------------------------------------
ward_bound <- st_transform(ward_bound, 27700) %>% st_make_valid()
kent_and_medway_boundary <- st_transform(kent_and_medway_boundary, 27700) %>% st_make_valid()
towns <- st_transform(towns, 27700)

# ---- Area-overlap extraction ---------------------------------------------------
# Keeps wards where more than 50% of their area falls inside Kent & Medway.
ward_bound$area_total <- st_area(ward_bound)
overlap <- st_intersection(ward_bound, kent_and_medway_boundary)
overlap$area_overlap <- st_area(overlap)

kent_wards <- overlap %>%
  mutate(pct_overlap = as.numeric(area_overlap / area_total)) %>%
  filter(pct_overlap > 0.5) %>%
  select(WD24CD, WD24NM, pct_overlap) %>%
  arrange(desc(pct_overlap))

print(kent_wards$WD24NM)

# ---- Write output ---------------------------------------------------------
if (file.exists(output_fn)) {
  file.remove(output_fn)
}
st_write(kent_wards, output_fn)

# =============================================================================
# Crop the view around Herne Bay & Whitstable (ALL wards plotted, nearby ones shaded)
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

towns_of_interest_bng <- bind_rows(herne_bay_town, whitstable_town)

# --- "Nearby" wards used for shading emphasis (NOT for filtering what's plotted) ---
nearby_buffer <- st_union(
  st_buffer(herne_bay_town, dist = 5000)
)

nearby_ward_codes <- kent_wards$WD24CD[st_intersects(
  kent_wards, nearby_buffer, sparse = FALSE)]

# --- Crop extent spanning both towns, with margin ---
crop_bbox_bng   <- st_buffer(st_union(towns_of_interest_bng), dist = 6500) %>% st_bbox()

# Extend left (west) and right (east) — values in metres, BNG units
crop_bbox_bng["xmin"] <- crop_bbox_bng["xmin"] - 1000
crop_bbox_bng["xmax"] <- crop_bbox_bng["xmax"] + 6500
crop_bbox_bng["ymin"] <- crop_bbox_bng["ymin"] - 3000 
crop_extent_bng  <- st_as_sfc(crop_bbox_bng)


# =============================================================================
# Plot: ALL wards drawn, view cropped, nearby wards shaded
# =============================================================================

# --- Compute centroids for ALL wards in 27700 (projected, valid) BEFORE reprojecting ---
# Doing this in BNG avoids s2 "Loop is not valid" errors that can appear
# when st_centroid() is run on WGS84 geometries reprojected from BNG.
ward_centroids_bng <- st_centroid(kent_wards)

# --- Reproject everything to WGS84 for basemap tiles / ggplot mapping ---
kent_wards_wgs84       <- st_transform(kent_wards, 4326)
ward_centroids_wgs84   <- st_transform(ward_centroids_bng, 4326)
herne_bay_town_wgs84    <- st_transform(herne_bay_town, 4326)
whitstable_town_wgs84   <- st_transform(whitstable_town, 4326)
crop_extent_wgs84       <- st_transform(crop_extent_bng, 4326)
crop_bbox_wgs84         <- st_bbox(crop_extent_wgs84)

# --- Flag nearby wards for shading ---
kent_wards_wgs84 <- kent_wards_wgs84 %>%
  mutate(is_nearby = WD24CD %in% nearby_ward_codes)

# --- Only label wards whose centroid falls within the crop extent ---
# (labelling all Kent wards would be slow and mostly off-screen anyway,
# since coord_sf() crops the *view*, not the data passed to geom_label_repel())
ward_centroids_in_view <- ward_centroids_wgs84[st_intersects(
  ward_centroids_wgs84, crop_extent_wgs84, sparse = FALSE), ]

ward_labels <- ward_centroids_in_view %>%
  st_coordinates() %>%
  as.data.frame() %>%
  bind_cols(st_drop_geometry(
    kent_wards_wgs84[match(ward_centroids_in_view$WD24CD, kent_wards_wgs84$WD24CD), ]
  ))

# --- Town labels (Herne Bay + Whitstable combined) ---
towns_of_interest_wgs84 <- bind_rows(herne_bay_town_wgs84, whitstable_town_wgs84)

town_labels <- towns_of_interest_wgs84 %>%
  st_coordinates() %>%
  as.data.frame() %>%
  bind_cols(st_drop_geometry(towns_of_interest_wgs84))

# --- Basemap for the cropped extent ---
basemap_towns <- get_tiles(crop_extent_wgs84, provider = "CartoDB.PositronNoLabels",
                           zoom = 11, crop = TRUE)

# --- Main map ---
herne_bay_wards_main <- ggplot() +
  geom_spatraster_rgb(data = basemap_towns) +
  # All wards drawn, shaded by whether they're "nearby" the two towns
  geom_sf(data = kent_wards_wgs84, aes(fill = is_nearby),
          color = "black", linewidth = 0.4,  alpha = 0.15) +
  scale_fill_manual(
    values = c(`TRUE` = "forestgreen", `FALSE` = "grey95"),
    guide = "none"
  ) +
  geom_sf(data = towns_of_interest_wgs84, shape = 21, fill = "salmon",
          color = "black", size = 3, stroke = 0.8) +
  
  # --- Ward labels: italic, muted grey, smaller — background context ---
  geom_label_repel(
    data = ward_labels,
    aes(X, Y, label = WD24NM),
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

herne_bay_wards_main

# =============================================================================
# Insets: Kent county + UK
# =============================================================================

library(rnaturalearth)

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

# --- Inset 2: all Kent wards, with the cropped/"nearby" extent highlighted ---
kent_inset <- ggplot() +
  geom_sf(data = kent_wards_wgs84, aes(fill = is_nearby),
          color = "black", linewidth = 0.2) +
  scale_fill_manual(values = c(`TRUE` = "salmon", `FALSE` = "steelblue"), guide = "none") +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", color = "black"))

# --- Place both insets on the main map, side by side, with a connector line ---
herne_bay_wards_final <- ggdraw() +
  draw_plot(herne_bay_wards_main) +
  draw_plot(uk_inset,   x = 0.72, y = 0.40, width = 0.25, height = 0.35) +
  draw_plot(kent_inset, x = 0.65, y = 0.06, width = 0.25, height = 0.25) +
  draw_line(
    x = c(0.835, 0.755), y = c(0.40, 0.31),
    color = "black", linewidth = 0.6,
    arrow = grid::arrow(length = unit(0.1, "inches"), type = "closed")
  )

herne_bay_wards_final

# ggsave("outputs/figure_herne_bay_whitstable_wards_all.png", herne_bay_wards_final,
#        width = 9, height = 7, dpi = 300)