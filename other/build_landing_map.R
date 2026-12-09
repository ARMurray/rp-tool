# Build the jurisdiction map used on the app's landing page.
#
# Writes config/landing_map.csv: one row per state, DC and territory with an
# SVG path (in a 960 x 600 viewBox), plus one row per EPA region outline.
# The app reads this file at startup and colors each shape according to
# config/jurisdictions.yml, so this script only needs re-running if the
# layout changes. It uses the polygons bundled with the `maps` package, so
# nothing is downloaded.
#
#   Rscript other/build_landing_map.R

suppressPackageStartupMessages({
  library(maps)
  library(sf)
  library(dplyr)
})
sf_use_s2(FALSE)

VIEW_W <- 960
VIEW_H <- 600

# ── Names, postal codes, EPA regions ──────────────────────────────────────────
jur <- tibble::tribble(
  ~id, ~name, ~region,
  "AL", "Alabama", 4, "AK", "Alaska", 10, "AZ", "Arizona", 9,
  "AR", "Arkansas", 6, "CA", "California", 9, "CO", "Colorado", 8,
  "CT", "Connecticut", 1, "DE", "Delaware", 3, "DC", "District of Columbia", 3,
  "FL", "Florida", 4, "GA", "Georgia", 4, "HI", "Hawaii", 9,
  "ID", "Idaho", 10, "IL", "Illinois", 5, "IN", "Indiana", 5,
  "IA", "Iowa", 7, "KS", "Kansas", 7, "KY", "Kentucky", 4,
  "LA", "Louisiana", 6, "ME", "Maine", 1, "MD", "Maryland", 3,
  "MA", "Massachusetts", 1, "MI", "Michigan", 5, "MN", "Minnesota", 5,
  "MS", "Mississippi", 4, "MO", "Missouri", 7, "MT", "Montana", 8,
  "NE", "Nebraska", 7, "NV", "Nevada", 9, "NH", "New Hampshire", 1,
  "NJ", "New Jersey", 2, "NM", "New Mexico", 6, "NY", "New York", 2,
  "NC", "North Carolina", 4, "ND", "North Dakota", 8, "OH", "Ohio", 5,
  "OK", "Oklahoma", 6, "OR", "Oregon", 10, "PA", "Pennsylvania", 3,
  "RI", "Rhode Island", 1, "SC", "South Carolina", 4, "SD", "South Dakota", 8,
  "TN", "Tennessee", 4, "TX", "Texas", 6, "UT", "Utah", 8,
  "VT", "Vermont", 1, "VA", "Virginia", 3, "WA", "Washington", 10,
  "WV", "West Virginia", 3, "WI", "Wisconsin", 5, "WY", "Wyoming", 8,
  "PR", "Puerto Rico", 2, "VI", "U.S. Virgin Islands", 2,
  "GU", "Guam", 9, "MP", "Northern Mariana Islands", 9,
  "AS", "American Samoa", 9
)

# ── Source polygons ───────────────────────────────────────────────────────────
conus <- st_as_sf(map("state", plot = FALSE, fill = TRUE)) %>%
  mutate(name = tools::toTitleCase(sub(":.*$", "", ID))) %>%
  group_by(name) %>%
  summarise(geom = st_union(geom), .groups = "drop") %>%
  left_join(jur, by = "name")
stopifnot(!anyNA(conus$id))

world_part <- function(pattern, id) {
  w <- st_as_sf(map("world", regions = pattern, plot = FALSE, fill = TRUE))
  w %>%
    summarise(geom = st_union(geom)) %>%
    mutate(id = id)
}
ak <- world_part("USA:Alaska", "AK")
hi <- world_part("USA:Hawaii", "HI")
pr <- world_part("Puerto Rico", "PR")
vi <- world_part("Virgin Islands, US", "VI")
gu <- world_part("Guam", "GU")
mp <- world_part("Northern Mariana Islands", "MP")
as_ <- world_part("American Samoa", "AS")

# Alaska's Aleutians cross the antimeridian; drop the far-west islands so the
# inset is not stretched across the whole map.
ak <- st_crop(ak, xmin = -170, xmax = -129, ymin = 50, ymax = 72)
# The Northern Marianas stretch ~700 km north to south; keep the populated
# southern islands (Saipan, Tinian, Rota) so they are visible in the inset.
mp <- st_crop(mp, xmin = 144, xmax = 147, ymin = 13.9, ymax = 15.4)

# ── Projection + placement ────────────────────────────────────────────────────
proj <- function(g, crs) st_transform(g, crs) # maps polygons are already EPSG:4326

# Fit a set of projected geometries into a box (x, y, w, h in SVG units),
# preserving aspect ratio, centered, y flipped. Returns transformed sf.
fit_box <- function(g, box, tol = 0) {
  bb <- st_bbox(g)
  s <- min(box[3] / (bb$xmax - bb$xmin), box[4] / (bb$ymax - bb$ymin))
  ox <- box[1] + (box[3] - (bb$xmax - bb$xmin) * s) / 2
  oy <- box[2] + (box[4] - (bb$ymax - bb$ymin) * s) / 2
  if (tol > 0) g <- st_simplify(g, dTolerance = tol / s, preserveTopology = TRUE)
  geo <- st_geometry(g)
  geo <- (geo - c(bb$xmin, bb$ymax)) * matrix(c(s, 0, 0, -s), 2, 2) +
    c(ox, oy)
  st_geometry(g) <- st_set_crs(geo, NA)
  g
}

# Lower 48 + DC, Albers equal area. Leave room at the bottom for insets.
conus_p <- proj(conus, 5070) %>% select(id, geom)
conus_svg <- fit_box(conus_p, c(150, 10, 800, 455), tol = 0.6)

ak_svg <- fit_box(proj(ak, 3338), c(5, 375, 190, 150), tol = 0.5)
hi_svg <- fit_box(
  proj(hi, "+proj=aea +lat_1=19 +lat_2=22 +lon_0=-157 +datum=WGS84"),
  c(205, 465, 135, 80), tol = 0.4
)
# Puerto Rico and the Virgin Islands share one inset so their relative
# positions are kept.
box_prvi <- c(735, 500, 170, 60)
box_gu <- c(395, 505, 40, 55)
box_mp <- c(455, 505, 40, 55)
box_as <- c(515, 505, 50, 55)
pad <- function(b, p) c(b[1] + p, b[2] + p, b[3] - 2 * p, b[4] - 2 * p)
prvi <- rbind(pr, vi)
prvi_svg <- fit_box(
  proj(prvi, "+proj=aea +lat_1=17 +lat_2=19 +lon_0=-65.5 +datum=WGS84"),
  pad(box_prvi, 6), tol = 0.3
)
gu_svg <- fit_box(proj(gu, "+proj=aeqd +lat_0=13.45 +lon_0=144.78"), pad(box_gu, 6), tol = 0.2)
mp_svg <- fit_box(proj(mp, "+proj=aeqd +lat_0=15.2 +lon_0=145.7"), pad(box_mp, 6), tol = 0.2)
as_svg <- fit_box(proj(as_, "+proj=aeqd +lat_0=-14.3 +lon_0=-170.7"), pad(box_as, 6), tol = 0.2)

shapes <- bind_rows(
  conus_svg, ak_svg, hi_svg, prvi_svg, gu_svg, mp_svg, as_svg
) %>%
  select(id, geom)

# ── EPA region outlines (lower 48 only) ───────────────────────────────────────
regions_svg <- conus_svg %>%
  left_join(jur %>% select(id, region), by = "id") %>%
  group_by(region) %>%
  summarise(geom = st_union(st_buffer(geom, 0.15)), .groups = "drop")

# ── Geometry → SVG path ───────────────────────────────────────────────────────
ring_d <- function(m) {
  xy <- sprintf("%.1f,%.1f", m[, 1], m[, 2])
  xy <- xy[c(TRUE, xy[-1] != xy[-length(xy)])] # drop repeats after rounding
  if (length(xy) < 4) return("")
  paste0("M", xy[1], "L", paste(xy[-c(1, length(xy))], collapse = " "), "Z")
}
geom_d <- function(g) {
  g <- st_cast(st_sfc(g), "MULTIPOLYGON")[[1]]
  paste(unlist(lapply(g, function(poly) lapply(poly, ring_d))), collapse = "")
}

out_states <- shapes %>%
  mutate(d = vapply(st_geometry(.), geom_d, character(1))) %>%
  st_drop_geometry() %>%
  left_join(jur, by = "id") %>%
  mutate(kind = "jurisdiction") %>%
  select(kind, id, name, region, d)

out_regions <- regions_svg %>%
  mutate(d = vapply(st_geometry(.), geom_d, character(1))) %>%
  st_drop_geometry() %>%
  transmute(kind = "region", id = paste0("R", region), name = paste("Region", region), region, d)

# Label positions: inside each region (point on surface), plus inset captions
lab <- st_point_on_surface(regions_svg)
lab_xy <- st_coordinates(lab)
out_labels <- tibble::tibble(
  kind = "region_label",
  id = paste0("R", regions_svg$region),
  name = as.character(regions_svg$region),
  region = regions_svg$region,
  d = sprintf("%.1f,%.1f", lab_xy[, 1], lab_xy[, 2])
)

# Frames around the heavily enlarged island insets (x,y,w,h), with captions
inset_boxes <- list(
  PRVI = list(box = box_prvi, label = "Puerto Rico & U.S. Virgin Islands"),
  GU = list(box = box_gu, label = "Guam"),
  MP = list(box = box_mp, label = "N. Mariana Is."),
  AS = list(box = box_as, label = "Am. Samoa")
)
out_insets <- tibble::tibble(
  kind = "inset",
  id = names(inset_boxes),
  name = vapply(inset_boxes, `[[`, "", "label"),
  region = c(2, 9, 9, 9),
  d = vapply(inset_boxes, function(b) paste(b$box, collapse = ","), "")
)

out <- bind_rows(out_states, out_regions, out_labels, out_insets)
stopifnot(all(nzchar(out$d)))
readr::write_csv(out, "config/landing_map.csv")
message(sprintf(
  "Wrote config/landing_map.csv: %d shapes, %.0f KB",
  nrow(out), file.size("config/landing_map.csv") / 1024
))
