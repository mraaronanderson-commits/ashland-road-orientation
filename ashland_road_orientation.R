# Road Network Orientation Chart — Ashland, Oregon
# Generates a polar rose diagram of road bearings, weighted by segment length.
#
# Required packages: osmdata, sf, ggplot2, dplyr
# Install with: install.packages(c("osmdata", "sf", "ggplot2", "dplyr"))

library(osmdata)
library(sf)
library(ggplot2)
library(dplyr)

# ── 1. Fetch road data from OpenStreetMap ─────────────────────────────────────
message("Fetching road data for Ashland, OR from OpenStreetMap…")

road_types <- c(
  "motorway", "trunk", "primary", "secondary", "tertiary",
  "residential", "unclassified", "living_street", "service",
  "motorway_link", "trunk_link", "primary_link",
  "secondary_link", "tertiary_link"
)

osm_result <- opq(bbox = "Ashland, Oregon, USA") |>
  add_osm_feature(key = "highway", value = road_types) |>
  osmdata_sf()

roads_raw <- osm_result$osm_lines
message(sprintf("  → Downloaded %d road features", nrow(roads_raw)))

# ── 2. Project to UTM Zone 10N for metric distances and accurate bearings ─────
# EPSG:32610 — x = easting (east = +), y = northing (north = +)
roads_proj <- roads_raw |>
  st_transform(crs = 32610) |>
  st_cast("LINESTRING")  # flatten any MULTILINESTRING

# ── 3. Extract individual 2-point segments with bearing and length ─────────────
message("Decomposing linestrings into segments…")

segments_from_line <- function(geom) {
  coords <- st_coordinates(geom)
  n <- nrow(coords)
  if (n < 2) return(NULL)

  x1 <- coords[seq_len(n - 1), "X"];  x2 <- coords[2:n, "X"]
  y1 <- coords[seq_len(n - 1), "Y"];  y2 <- coords[2:n, "Y"]

  dx <- x2 - x1
  dy <- y2 - y1

  length_m <- sqrt(dx^2 + dy^2)

  # Compass bearing: 0° = North, increasing clockwise
  bearing <- (atan2(dx, dy) * 180 / pi + 360) %% 360

  data.frame(length_m = length_m, bearing = bearing)[length_m > 0.01, ]
}

all_segs <- do.call(rbind, lapply(roads_proj$geometry, segments_from_line))
message(sprintf("  → %d individual segments (total %.1f km)",
                nrow(all_segs), sum(all_segs$length_m) / 1000))

# ── 4. Angular binning ────────────────────────────────────────────────────────
BIN_DEG <- 10  # degrees per bin (try 5 or 15 for coarser/finer resolution)

# Roads are undirected: a segment bearing 200° is the same street as 20°.
# Fold bearings into the half-circle [0°, 180°) then mirror for visualisation.
all_segs <- all_segs |>
  mutate(
    orientation = bearing %% 180,
    bin_center  = floor(orientation / BIN_DEG) * BIN_DEG + BIN_DEG / 2
  )

# Sum road lengths per bin
bin_tbl <- all_segs |>
  group_by(bin_center) |>
  summarise(length_km = sum(length_m) / 1000, .groups = "drop")

# Ensure every bin from 5° to 175° is represented
full_bins <- tibble(bin_center = seq(BIN_DEG / 2, 180 - BIN_DEG / 2, BIN_DEG))
bin_tbl <- left_join(full_bins, bin_tbl, by = "bin_center") |>
  mutate(length_km = coalesce(length_km, 0))

# Mirror across the circle (add 180° counterpart with same length)
bin_plot <- bind_rows(
  bin_tbl,
  mutate(bin_tbl, bin_center = bin_center + 180)
)

# ── 5. Compass-direction labels ───────────────────────────────────────────────
compass <- tibble(
  angle = c(0, 45, 90, 135, 180, 225, 270, 315),
  label = c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
)

# ── 6. Draw the polar rose diagram ───────────────────────────────────────────
message("Rendering chart…")

max_km   <- max(bin_plot$length_km)
r_breaks <- pretty(c(0, max_km), n = 4)

p <- ggplot(bin_plot, aes(x = bin_center, y = length_km)) +

  # Radial grid lines (manual, so they render behind bars)
  geom_hline(
    yintercept = r_breaks[r_breaks > 0],
    color = "grey80", linewidth = 0.35, linetype = "dashed"
  ) +

  # Bars
  geom_col(
    width = BIN_DEG * 0.88,
    fill  = "#2166ac",
    color = "white",
    linewidth = 0.25,
    alpha = 0.85
  ) +

  # Radial axis labels (placed at a fixed angle so they don't crowd the bars)
  annotate(
    "text",
    x     = 22,   # place labels near the NNE spoke
    y     = r_breaks[r_breaks > 0],
    label = paste0(r_breaks[r_breaks > 0], " km"),
    size  = 2.8,
    color = "grey45",
    hjust = 0
  ) +

  # Compass labels
  geom_text(
    data     = compass,
    aes(x = angle, y = max_km * 1.22, label = label),
    inherit.aes = FALSE,
    size    = 4,
    fontface = "bold",
    color   = "grey25"
  ) +

  # Polar transform: North at top, clockwise
  coord_polar(theta = "x", start = 0, direction = -1) +

  scale_x_continuous(
    limits = c(0, 360),
    breaks = compass$angle,
    labels = compass$label
  ) +
  scale_y_continuous(limits = c(0, max_km * 1.3), expand = c(0, 0)) +

  labs(
    title    = "Road Network Orientation",
    subtitle = sprintf(
      "Ashland, Oregon  ·  %d-degree bins  ·  %.0f km of roads",
      BIN_DEG, sum(bin_tbl$length_km)
    ),
    caption  = "Data: © OpenStreetMap contributors  ·  Bearings are undirected (0–180° mirrored)"
  ) +

  theme_void(base_size = 13) +
  theme(
    plot.title      = element_text(hjust = 0.5, face = "bold", size = 17,
                                   margin = margin(b = 4)),
    plot.subtitle   = element_text(hjust = 0.5, color = "grey40", size = 10,
                                   margin = margin(b = 10)),
    plot.caption    = element_text(hjust = 0.5, color = "grey55", size = 8,
                                   margin = margin(t = 8)),
    plot.margin     = margin(20, 20, 20, 20),
    plot.background = element_rect(fill = "white", color = NA)
  )

# ── 7. Save and display ───────────────────────────────────────────────────────
out_file <- "ashland_road_orientation.png"
ggsave(out_file, p, width = 8, height = 8.5, dpi = 200, bg = "white")
message(sprintf("Chart saved → %s", out_file))

print(p)

# ── 8. Quick summary table ────────────────────────────────────────────────────
cat("\n--- Top 5 dominant orientations ---\n")
bin_tbl |>
  arrange(desc(length_km)) |>
  slice_head(n = 5) |>
  mutate(
    direction = case_when(
      bin_center <  22.5 | bin_center >= 157.5 ~ "N–S",
      bin_center <  67.5 ~ "NE–SW",
      bin_center < 112.5 ~ "E–W",
      TRUE               ~ "NW–SE"
    ),
    length_km = round(length_km, 2)
  ) |>
  print()
