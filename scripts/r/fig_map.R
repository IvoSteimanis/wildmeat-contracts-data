# fig_map.R -- #fig-map (study site map, publication-ready)
# Main panel: Yopougon commune with maquis locations, OSM roads, water
# Inset: West Africa with Côte d'Ivoire highlighted and Abidjan marked
# Legend outside, north arrow, scale bar

if (!exists("theme_maquis")) source("theme_maquis.R")
suppressPackageStartupMessages({
  library(haven)
  library(sf)
  library(ggspatial)
})

shp_dir <- file.path(maquis_analysis_root(), "..", "..", "..",
                     "01_data_raw", "civ", "shapefile")
shp_dir <- normalizePath(shp_dir, winslash = "/")

# --- Load data ---------------------------------------------------------------
# Repointed 2026-07-29 off 01_data_raw/civ/shapefile/maquis_prepared.dta, a
# hand-built 433-row artifact that was never an output of the pipeline. It was
# derived from an intermediate cleaning step (it matches 2025_base_step6/step8
# exactly) and so predates the final filter to the 427 consented maquis. Its
# counts were 376 / 24 / 33, and the published caption therefore claimed 24
# control maquis where only 23 ever signed.
#
# The pipeline output is now usable because the 2023->2025 GPS backfill in
# 01_2_clean_baseline2025.do recovered coordinates for every contract signer
# (412 of the 427 consented have coordinates; 56/56 signers do). Groups follow
# 03_study_site_map.do: participation 0 = surveyed only, 1 = control offer,
# 2 = treatment offer, with started_project marking who started (since
# 2026-12-07: handed in accounting records). The 14 who signed but did not
# start are counted as surveyed-only, since they contribute no experimental
# data (map: 358 / 22 / 32).
surveys <- file.path(maquis_analysis_root(), "processed",
                     "2025_field_study_surveys.dta")
maq <- as.data.frame(read_dta(surveys))
maq <- maq[maq$consent != 0 & maq$wave2 != 2, ]          # the 427 consented
stopifnot(nrow(maq) == 427)

maq$lat <- maq$latitude
maq$lon <- maq$longitude

signed <- !is.na(maq$started_project) & maq$started_project == 1
maq$maquis_status <- ifelse(signed & maq$participation == 2, 3L,
                     ifelse(signed & maq$participation == 1, 2L, 1L))

maq <- maq[!is.na(maq$lat) & !is.na(maq$lon), ]
status_raw <- c(`1` = "Surveyed, not in experiment", `2` = "Poster",
                `3` = "Poster + compensation")[as.character(maq$maquis_status)]
n_by_status <- table(status_raw)
status_order <- c("Surveyed, not in experiment", "Poster", "Poster + compensation")
maq$status <- factor(
  sprintf("%s (n=%d)", status_raw, n_by_status[status_raw]),
  levels = sprintf("%s (n=%d)", status_order, n_by_status[status_order])
)

civ0 <- st_read(file.path(shp_dir, "gadm41_CIV_0.shp"), quiet = TRUE)
civ2 <- st_read(file.path(shp_dir, "gadm41_CIV_2.shp"), quiet = TRUE)
abj  <- st_read(file.path(shp_dir, "abidjan_land_only.shp"), quiet = TRUE)
ne   <- st_read(file.path(shp_dir, "ne_10m_admin_0_countries.shp"), quiet = TRUE)

yop <- civ2[grepl("Yopougon", civ2$NAME_2, ignore.case = TRUE), ]

water <- tryCatch(
  st_read(file.path(shp_dir, "water.shp"), quiet = TRUE),
  error = function(e) NULL
)

# Local boundaries for detail (GADM level 3+4, offline — no OSM needed)
civ3 <- tryCatch(st_read(file.path(shp_dir, "gadm41_CIV_3.shp"), quiet = TRUE), error = function(e) NULL)
civ4 <- tryCatch(st_read(file.path(shp_dir, "gadm41_CIV_4.shp"), quiet = TRUE), error = function(e) NULL)

# OSM roads — read ONLY from the local cached extract (roads_all.gpkg). No live
# Overpass query: those rate-limit (HTTP 429) and are not reproducible. Roads
# were fetched once and cached; a rebuild touches no network. If the cache is
# absent the map renders without roads (GADM boundaries still provide structure).
cache_dir   <- file.path(maquis_analysis_root(), "processed", "osm_cache")
roads_cache <- file.path(cache_dir, "roads_all.gpkg")
osm_roads <- osm_minor <- NULL
if (file.exists(roads_cache)) {
  r <- st_read(roads_cache, quiet = TRUE)
  osm_minor <- r[r$highway %in% c("residential", "unclassified"), ]
  osm_roads <- r[r$highway %in% c("primary", "secondary", "tertiary", "trunk"), ]
  message("Loaded ", nrow(r), " cached road features (offline)")
} else {
  message("No cached roads at ", roads_cache, " -- rendering without roads")
}

# --- Snap maquis in water onto nearest land -----------------------------------
maq_sf <- st_as_sf(maq, coords = c("lon", "lat"), crs = 4326)
if (!is.null(water)) {
  in_water <- lengths(st_intersects(maq_sf, water)) > 0
  if (any(in_water)) {
    land <- st_difference(st_as_sfc(st_bbox(maq_sf)), st_union(water))
    nearest <- st_nearest_points(maq_sf[in_water, ], land)
    snapped <- st_cast(nearest, "POINT")
    # Take the second point of each nearest-point line (the land point)
    land_pts <- snapped[seq(2, length(snapped), by = 2)]
    coords_new <- st_coordinates(land_pts)
    maq$lon[in_water] <- coords_new[, 1]
    maq$lat[in_water] <- coords_new[, 2]
    message("Snapped ", sum(in_water), " maquis from water to nearest land")
  }
}

# --- GPS jitter for anonymity (2026-09-23, IS decision) -----------------------
# Displace each restaurant by a random distance [0, 500m] in a random direction.
# Fixed seed so the displacement is drawn once and is reproducible; coordinates
# landing in water are re-drawn. The displaced coordinates are saved as the ONLY
# version used downstream; raw GPS never enters figures or the replication package.
target_crs  <- 32630
maq_sf      <- st_transform(st_as_sf(maq, coords = c("lon", "lat"), crs = 4326), target_crs)

disp_file <- file.path(maquis_analysis_root(), "processed", "maquis_coords_displaced.csv")

# LOCKED 2026-10-21 (IS): the draw below ran once; later runs read the locked file instead
# of re-drawing, because two published versions of the jitter could be averaged to undo it.
# Kept outside processed/ (generated and deletable). Delete the file only to re-draw on purpose.
lock_file <- file.path(maquis_analysis_root(), "locked", "maquis_coords_displaced.csv")

set.seed(42)
coords_utm <- st_coordinates(maq_sf)
n <- nrow(coords_utm)
max_dist <- 500  # meters

water_utm <- if (!is.null(water)) st_transform(water, target_crs) else NULL

if (file.exists(lock_file)) {
  lk <- read.csv(lock_file)
  stopifnot(setequal(lk$maquis_id, maq_sf$maquis_id))
  lk <- lk[match(maq_sf$maquis_id, lk$maquis_id), ]
  lk_utm <- st_coordinates(st_transform(st_as_sf(lk, coords = c("lon_displaced", "lat_displaced"),
                                                 crs = 4326), target_crs))
  maq_sf <- st_set_geometry(maq_sf, st_sfc(lapply(seq_len(n), function(i)
    st_point(lk_utm[i, ])), crs = target_crs))
  write.csv(lk, disp_file, row.names = FALSE)
  message("Using locked displaced coordinates (", n, " maquis): ", lock_file)
} else {

# One draw for all points, then re-draw ONLY the points that land in water until none
# do. (Fixed 2026-10-21: the old loop re-drew every point on each of 20 attempts and kept
# an unchecked partial re-draw after the last one, so some restaurants sat in the lagoon.)
dist  <- runif(n, 0, max_dist)
angle <- runif(n, 0, 2 * pi)
new_x <- coords_utm[, 1] + dist * cos(angle)
new_y <- coords_utm[, 2] + dist * sin(angle)
pts_in_water <- function(x, y) {
  if (is.null(water_utm)) return(rep(FALSE, length(x)))
  p <- st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"), crs = target_crs)
  lengths(st_intersects(p, water_utm)) > 0
}
idx <- which(pts_in_water(new_x, new_y))
for (attempt in 1:500) {
  if (length(idx) == 0) break
  d <- runif(length(idx), 0, max_dist); a <- runif(length(idx), 0, 2 * pi)
  new_x[idx] <- coords_utm[idx, 1] + d * cos(a)
  new_y[idx] <- coords_utm[idx, 2] + d * sin(a)
  idx <- idx[pts_in_water(new_x[idx], new_y[idx])]
}
stopifnot(!any(pts_in_water(new_x, new_y)))
message("Jitter: no displaced point in water")

# Replace geometry with displaced coordinates
maq_sf <- st_set_geometry(maq_sf, st_sfc(lapply(seq_len(n), function(i)
  st_point(c(new_x[i], new_y[i]))), crs = target_crs))

# Save displaced coordinates (UTM and back-projected WGS84)
disp_wgs <- st_transform(maq_sf, 4326)
disp_coords <- data.frame(
  maquis_id = maq_sf$maquis_id,
  lon_displaced = st_coordinates(disp_wgs)[, 1],
  lat_displaced = st_coordinates(disp_wgs)[, 2]
)
write.csv(disp_coords, disp_file, row.names = FALSE)
dir.create(dirname(lock_file), showWarnings = FALSE)
write.csv(disp_coords, lock_file, row.names = FALSE)
message("Drew and LOCKED displaced coordinates: ", lock_file, " (", n, " maquis, seed=42, max ", max_dist, "m)")
}

# --- Project remaining layers to UTM -----------------------------------------
abj_p       <- st_transform(abj, target_crs)
water_p     <- water_utm
civ3_p      <- if (!is.null(civ3))      st_transform(civ3, target_crs)      else NULL
civ4_p      <- if (!is.null(civ4))      st_transform(civ4, target_crs)      else NULL
yop_p       <- if (nrow(yop) > 0)       st_transform(yop, target_crs)       else yop
osm_roads_p <- if (!is.null(osm_roads)) st_transform(osm_roads, target_crs) else NULL
osm_minor_p <- if (!is.null(osm_minor)) st_transform(osm_minor, target_crs) else NULL

# --- Bounding box: projected points + 500 m buffer ---------------------------
# Padding kept at 500 m. Halving it to 250 was tried on 2026-07-30 and reverted:
# it clipped the "Ebrie Lagoon" label off the right edge and did not reduce the
# canvas height, because the bbox is taller than it is wide so trimming every side
# shrinks the width proportionally more. The portrait aspect is set by where the
# maquis actually are; it is geographic, not a layout choice. See the note on
# save_fig below before trying to make this figure shorter.
pad  <- 500
pb   <- st_bbox(maq_sf)
xlim <- c(pb[["xmin"]] - pad, pb[["xmax"]] + pad)
ylim <- c(pb[["ymin"]] - pad, pb[["ymax"]] + pad)
map_ratio <- diff(xlim) / diff(ylim)   # width / height (portrait ~0.88)

# --- Status aesthetics: filled shapes with white strokes ---------------------
# All three groups use fill-based shapes (21/22/24) so a single legend shows
# them consistently; survey-only stays small and faint, T/C larger and opaque.
lv         <- levels(maq_sf$status)                     # survey, control, treatment
fill_vals  <- setNames(c(col_nonparticipant, col_control, col_treatment), lv)
# Shapes realigned to Scale A 2026-08-03. This map had treatment as a TRIANGLE
# and survey-only as a CIRCLE, while Figures 2-4 use a circle for treatment and
# reserve the triangle for non-participants, so the same arm carried two glyphs
# across the paper. Fill-able equivalents of the arm shapes: 22 square (control),
# 21 circle (treatment), 24 triangle (non-participant). See arm_shapes_fillable
# in theme_maquis.R.
shape_vals <- setNames(c(24, 22, 21), lv)               # triangle / square / circle
# Symbol sizes raised 2026-07-30 (IS). Survey-only points stay smaller than the
# two experimental arms so the arms remain the figure's subject.
size_vals  <- setNames(c(2.0, 3.4, 3.4), lv)
alpha_vals <- setNames(c(0.5, 0.95, 0.95), lv)

# --- Ébrié Lagoon label: point-on-surface of the largest in-frame water body -
lagoon_lab <- NULL
if (!is.null(water_p)) {
  frame_poly <- st_as_sfc(st_bbox(c(xmin = xlim[1], xmax = xlim[2],
                                    ymin = ylim[1], ymax = ylim[2]),
                                  crs = target_crs))
  w_in <- suppressWarnings(st_intersection(st_make_valid(water_p), frame_poly))
  w_in <- w_in[st_geometry_type(w_in) %in% c("POLYGON", "MULTIPOLYGON"), ]
  if (nrow(w_in) > 0) {
    big <- w_in[which.max(st_area(w_in)), ]
    lc  <- st_coordinates(st_point_on_surface(st_geometry(big)))
    lagoon_lab <- data.frame(x = lc[1, 1], y = lc[1, 2])
  }
}

# --- Yopougon context label ---------------------------------------------------
# GADM (levels 2-4) carries no "Yopougon" polygon and there is no dedicated
# commune shapefile, so no commune outline can be drawn. The entire mapped frame
# lies within Yopougon, so a single context label names the neighbourhood; the
# faint grey lines are the GADM sub-commune blocks, and the inset locates Abidjan.
yop_lab <- data.frame(x = xlim[1] + 0.31 * diff(xlim),
                      y = ylim[2] - 0.03 * diff(ylim))

# --- Main panel ---------------------------------------------------------------
p_main <- ggplot() +
  geom_sf(data = abj_p, fill = "grey96", colour = NA) +
  { if (!is.null(water_p)) geom_sf(data = water_p, fill = "#B3D9F2",
                                    colour = "#80BDE0", linewidth = 0.2) } +
  { if (!is.null(civ4_p)) geom_sf(data = civ4_p, fill = NA, colour = "grey88",
                                   linewidth = 0.15) } +
  { if (!is.null(civ3_p)) geom_sf(data = civ3_p, fill = NA, colour = "grey78",
                                   linewidth = 0.25) } +
  { if (!is.null(osm_minor_p)) geom_sf(data = osm_minor_p, colour = "grey82",
                                        linewidth = 0.12) } +
  { if (!is.null(osm_roads_p)) geom_sf(data = osm_roads_p, colour = "grey55",
                                        linewidth = 0.4) } +
  { if (nrow(yop_p) > 0) geom_sf(data = yop_p, fill = NA, colour = "grey25",
                                  linewidth = 0.7, linetype = "dashed") } +
  { if (!is.null(lagoon_lab)) annotate("text", x = lagoon_lab$x, y = lagoon_lab$y,
                                       label = "Ébrié Lagoon", size = 3.2,
                                       fontface = "italic", colour = "#5591B5",
                                       angle = -20) } +
  { if (!is.null(yop_lab)) annotate("text", x = yop_lab$x, y = yop_lab$y,
                                    label = "Yopougon commune", size = 3.9,
                                    fontface = "italic", colour = "grey30") } +
  geom_sf(data = maq_sf, aes(fill = status, shape = status,
                             size = status, alpha = status),
          colour = "white", stroke = 0.4) +
  scale_fill_manual(values = fill_vals, name = NULL) +
  scale_shape_manual(values = shape_vals, name = NULL) +
  scale_size_manual(values = size_vals, name = NULL, guide = "none") +
  scale_alpha_manual(values = alpha_vals, name = NULL, guide = "none") +
  guides(fill = guide_legend(override.aes = list(size = 4, alpha = 1),
                             nrow = 1),
         shape = guide_legend(nrow = 1)) +
  annotation_scale(
    location = "bl", width_hint = 0.18,
    pad_x = unit(0.3, "cm"), pad_y = unit(0.3, "cm"),
    text_cex = 0.7, line_width = 0.5, bar_cols = c("grey20", "white")
  ) +
  annotation_north_arrow(
    location = "tl", which_north = "true",
    height = unit(1.0, "cm"), width = unit(1.0, "cm"),
    pad_x = unit(0.2, "cm"), pad_y = unit(0.2, "cm"),
    style = north_arrow_fancy_orienteering(
      line_col = "grey30", fill = c("white", "grey30"), text_col = "grey30")
  ) +
  coord_sf(xlim = xlim, ylim = ylim, expand = FALSE, datum = target_crs) +
  # BASEMAP ATTRIBUTION, added 2026-08-03. The map draws GADM administrative
  # boundaries, Natural Earth country outlines and cached OpenStreetMap roads and
  # credited none of them. OSM is ODbL, which REQUIRES attribution, and most
  # journals require basemap credit independently. Placed bottom-right, small and
  # grey, so it does not compete with the data.
  # Attribution removed from figure 2026-09-23 (IS feedback); goes into the
  # Quarto figure note instead:
  # "Roads © OpenStreetMap contributors (ODbL) · boundaries GADM 4.1 ·
  #  country outlines Natural Earth · EPSG:32630"
  labs(x = NULL, y = NULL) +
  theme_maquis() +
  theme(legend.position = "bottom",
        legend.margin = margin(t = -2),
        legend.key.size = unit(0.45, "cm"),
        legend.text = element_text(size = 10.5),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.border = element_rect(fill = NA, colour = "grey30", linewidth = 0.5))

# --- Inset: West Africa with CdI highlighted ---------------------------------
wa_countries <- ne[ne$SUBREGION == "Western Africa" |
                   ne$NAME %in% c("Cameroon", "Central African Republic",
                                  "Equatorial Guinea", "Gabon", "Congo"), ]

# Locator inset: Côte d'Ivoire filled as the focal country, neighbours light
# grey, Abidjan marked with a dot. Simple fill + labels (no study-area box) so
# the country and city read clearly at inset size.
abidjan_pt <- data.frame(x = -4.02, y = 5.35)

p_inset <- ggplot() +
  geom_sf(data = wa_countries, fill = "grey90", colour = "white", linewidth = 0.25) +
  geom_sf(data = civ0, fill = col_treatment, colour = "grey20", linewidth = 0.4) +
  geom_point(data = abidjan_pt, aes(x, y), shape = 21, size = 3.0,
             fill = "white", colour = "grey10", stroke = 0.6) +
  annotate("text", x = -4.02, y = 4.3, label = "Abidjan", vjust = 1,
           size = 3.6, fontface = "bold", colour = "grey10") +
  annotate("text", x = -5.5, y = 7.8, label = "Côte d'Ivoire",
           size = 3.6, fontface = "bold", colour = "white") +
  coord_sf(xlim = c(-13, 2), ylim = c(2.5, 15), expand = FALSE) +
  theme_void() +
  theme(panel.border = element_rect(fill = NA, colour = "grey25", linewidth = 0.5),
        plot.background = element_rect(fill = "white", colour = NA))

# --- Combine (inset flush in the top-right corner) ---------------------------
p <- p_main +
  patchwork::inset_element(p_inset, left = 0.56, bottom = 0.60,
                           right = 1.00, top = 1.00, align_to = "panel")

# NOTE (2026-07-30, IS asked for wider/shorter): the only levers that actually
# change this aspect are cropping out the outlying maquis, which misrepresents the
# sampled area, or distorting the projection, which is worse. Neither was applied.
# If the figure is too tall for the page, the live team decision on moving it to the
# SI (Blanco C1038 / Struwe C1039) is the cheaper answer.
# Canvas sized to the projected bbox aspect so the map fills the width with no
# dead side-whitespace (which is also what seats the inset in the true corner).
# height = double-column width / (W/H) + room for the bottom legend.
save_fig(p, "map", width = "double",
         height = as.numeric(6.5 / map_ratio) + 0.6)
