# ============================================================
# Kent & Medway Coastal Boundary Definitions — Figures
# ------------------------------------------------------------
# Produces three figures used to illustrate the ambiguity of
# Mean High/Low Water Mark (MHWM/MLWM) based definitions of
# "coastal" for towns in Kent & Medway, particularly along
# tidal rivers (Thames, Medway).
#
#   Figure 1: Kent & Medway towns overview map
#   Figure 2: MHWM vs MLWM boundary comparison (Medway/Sheppey)
#   Figure 3: Wheeler/OS coastline clipped to major estuaries,
#             annotated where the Thames narrows to ~1 km width
#
# Author:  Salmaan Ansari
# Project: PhD Thesis — Analysis
# ============================================================

# ------------------------------------------------------------
# 0. Setup
# ------------------------------------------------------------

library(sf)
library(ggplot2)
library(ggrepel)
library(maptiles)
library(tidyterra)
library(cowplot)
library(rnaturalearth)
library(tmap)
library(dplyr)

# Uncomment and adjust for local runs; omit / use relative paths for GitHub
# setwd("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD thesis/Analysis")

# Allow large GeoJSON reads (needed for the UK-wide MHWM/MLWM files)
Sys.setenv(OGR_GEOJSON_MAX_OBJ_SIZE = "0")

# ------------------------------------------------------------
# 1. Load data
# ------------------------------------------------------------
# Expected files (see README for a suggested data/ folder layout):
#   data/kent_medway_towns.gpkg
#   data/kent_medway_boundary.gpkg
#   data/UK_bounds_BFE.geojson        (Mean Low Water Mark)
#   data/UK_bounds_BGC.geojson        (Mean High Water Mark)
#   data/GB coast clipped.geojson     (Wheeler/OS coastline, clipped to estuaries)

towns    <- st_read("//Users/salmaanansari//Library//CloudStorage//OneDrive-UniversityofKent//PhD 2nd/Analysis/kent_medway_towns.gpkg")
boundary <- st_read("/Volumes/Data/GitHub/Salmaan_PhD_Project/Chapter 5/Input data/kent_medway_boundary.gpkg")

UK_bounds_BFE <- st_read("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD thesis/Analysis/UK_bounds_BFE.geojson")   # Mean Low Water Mark
UK_bounds_BGC <- st_read("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD thesis/Analysis/UK_bounds_BGC.geojson")   # Mean High Water Mark

wheeler_coastline <- st_read("/Users/salmaanansari/Library/CloudStorage/OneDrive-UniversityofKent/PhD thesis/Analysis/GB coast clipped.geojson") # 12,042 miles (19,379 km)

# Standardise all layers to WGS84 (lon/lat)
towns             <- st_transform(towns, 4326)
boundary          <- st_transform(boundary, 4326)
UK_bounds_BFE     <- st_transform(UK_bounds_BFE, 4326)
UK_bounds_BGC     <- st_transform(UK_bounds_BGC, 4326)
wheeler_coastline <- st_transform(wheeler_coastline, 4326)

# ------------------------------------------------------------
# 2. Shared helpers
# ------------------------------------------------------------

# Filter a town layer to a given extent and return plain X/Y coords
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

# UK boundary used for all inset maps
uk <- ne_countries(scale = "medium", country = "United Kingdom", returnclass = "sf")

# Standard inset map (small UK outline with a highlighted bbox)
make_inset <- function(bbox_sfc) {
  ggplot() +
    geom_sf(data = uk, fill = "grey95", color = "black", linewidth = 0.3) +
    geom_sf(data = bbox_sfc, fill = NA, color = "blue", linewidth = 0.8) +
    theme_void() +
    theme(panel.background = element_rect(fill = "white", color = "black"))
}

# Shared label styling for geom_label_repel across all three figures
town_label_layer <- function(coords_df, label_col = "name1") {
  geom_label_repel(
    data = coords_df,
    aes(X, Y, label = .data[[label_col]]),
    size = 4.5, fontface = "bold",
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

# ------------------------------------------------------------
# 3. Figure 1 — Kent & Medway towns overview
# ------------------------------------------------------------

basemap_kent <- get_tiles(boundary, provider = "CartoDB.PositronNoLabels"    , zoom = 10, crop = TRUE)

kent_towns <- filter_towns_to_extent(towns, st_as_sfc(st_bbox(boundary)))

fig1_main <- ggplot() +
  geom_spatraster_rgb(data = basemap_kent) +
  geom_sf(data = boundary, fill = NA, color = "darkgreen", linewidth = 0.8) +
  geom_sf(data = kent_towns$sf, shape = 21, fill = "salmon",
          color = "black", size = 3, stroke = 0.8) +
  town_label_layer(kent_towns$coords, "name1") +
  coord_sf(expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    panel.grid = element_line(color = "grey60", linewidth = 0.2),
    panel.background = element_rect(fill = "white")
  )

fig1_inset <- make_inset(st_as_sfc(st_bbox(boundary)))

figure1 <- ggdraw() +
  draw_plot(fig1_main) +
  draw_plot(fig1_inset, x = 0.72, y = 0.06, width = 0.25, height = 0.25)

figure1

# ------------------------------------------------------------
# 4. Figure 2 — MHWM vs MLWM boundary comparison (Medway/Sheppey)
# ------------------------------------------------------------

coast_bbox   <- st_bbox(c(xmin = 0.15, xmax = 1.15, ymin = 51.25, ymax = 51.58),
                        crs = st_crs(4326))
coast_extent <- st_as_sfc(coast_bbox)

basemap_coast <- get_tiles(coast_extent, provider = "CartoDB.PositronNoLabels", zoom = 11, crop = TRUE)

medway_towns <- filter_towns_to_extent(towns, coast_extent)

fig2_main <- ggplot() +
  geom_spatraster_rgb(data = basemap_coast) +
  geom_sf(data = UK_bounds_BGC, aes(color = "Mean High Water Mark"), fill = NA,
          linewidth = 0.9, key_glyph = "path") +
  geom_sf(data = UK_bounds_BFE, aes(color = "Mean Low Water Mark"), fill = NA,
          linewidth = 0.9, key_glyph = "path") +
  geom_sf(data = medway_towns$sf, shape = 21, fill = "salmon",
          color = "black", size = 3, stroke = 0.8) +
  town_label_layer(medway_towns$coords, "name1") +
  scale_color_manual(
    name = NULL,
    values = c(
      "Mean High Water Mark" = "black",
      "Mean Low Water Mark"  = "darkred"
    )
  ) +
  coord_sf(
    xlim = c(coast_bbox["xmin"], coast_bbox["xmax"]),
    ylim = c(coast_bbox["ymin"], coast_bbox["ymax"]),
    expand = FALSE
  ) +
  labs(title = NULL, x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
    panel.grid = element_line(color = "grey60", linewidth = 0.2),
    panel.background = element_rect(fill = "white"),
    legend.position = c(0.85, 0.12),
    legend.background = element_rect(fill = "white", color = "black"),
    legend.key = element_blank()
  )

fig2_inset <- make_inset(coast_extent)

figure2 <- ggdraw() +
  draw_plot(fig2_main) +
  draw_plot(fig2_inset, x = 0.78, y = 0.52, width = 0.25, height = 0.25)

figure2

# ------------------------------------------------------------
# 5. Figure 3 — Wheeler/OS coastline, clipped to major estuaries
# ------------------------------------------------------------

# Quick interactive check of the raw coastline (optional, for QA only)
tmap_mode("view")
tmap_leaflet(
  tm_basemap("OpenStreetMap") +
    tm_shape(wheeler_coastline) +
    tm_lines(lwd = 2, col = "black")
)

# Reuses coast_extent/basemap_coast/medway_towns from Figure 2

# Approximate point where the Thames narrows to ~1 km width
# (Broadness/Erith stretch). See README for how to compute the
# exact upstream vertex from the coastline geometry instead.


fig3_main <- ggplot() +
  geom_spatraster_rgb(data = basemap_coast) +
  geom_sf(data = wheeler_coastline,
          aes(color = "Wheeler coastline (clipped to major estuaries/rivers)"),
          fill = NA, linewidth = 0.9, key_glyph = "path") +
  geom_sf(data = medway_towns$sf, shape = 21, fill = "salmon",
          color = "black", size = 3, stroke = 0.8) +
  town_label_layer(medway_towns$coords, "name1") +
  annotate("text", x = 0.45, y = 51.487,
           label = "River narrows to ~1 km width\n— coastline definition stops here",
           size = 3.2, color = "black", fontface = "bold", hjust = 0.8) +
  scale_color_manual(
    name = NULL,
    values = c("Wheeler coastline (clipped to major estuaries/rivers)" = "black")
  ) +
  coord_sf(
    xlim = c(coast_bbox["xmin"], coast_bbox["xmax"]),
    ylim = c(coast_bbox["ymin"], coast_bbox["ymax"]),
    expand = FALSE
  ) +
  labs(title = NULL, x = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
    panel.grid = element_line(color = "grey60", linewidth = 0.2),
    panel.background = element_rect(fill = "white"),
    legend.position = c(0.85, 0.12),
    legend.background = element_rect(fill = "white", color = "black"),
    legend.key = element_blank()
  )

fig3_inset <- make_inset(coast_extent)

figure3 <- ggdraw() +
  draw_plot(fig3_main) +
  draw_plot(fig3_inset, x = 0.78, y = 0.52, width = 0.25, height = 0.25)

figure3

# ------------------------------------------------------------
# 6. Save figures (optional)
# ------------------------------------------------------------
# dir.create("outputs", showWarnings = FALSE)
# ggsave("outputs/figure1_kent_medway_towns.png",   figure1, width = 9, height = 7, dpi = 300)
# ggsave("outputs/figure2_mhwm_mlwm_comparison.png", figure2, width = 9, height = 7, dpi = 300)
# ggsave("outputs/figure3_wheeler_coastline.png",    figure3, width = 9, height = 7, dpi = 300)