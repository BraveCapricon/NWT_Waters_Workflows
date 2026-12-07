# =============================================================================
# TEST - Natural Earth rivers on the CARTO basemap, clipped to the Mackenzie Basin
# =============================================================================
# Run the whole file in RStudio (Ctrl+Shift+Enter). The map opens in the Viewer.
#
# Rivers come from Natural Earth (rnaturalearth), two layers at 1:10m:
#   "rivers_lake_centerlines" - world rivers: the big ones (Mackenzie, Slave,
#                               Peace, Athabasca, Liard, Great Bear, ...)
#   "rivers_north_america"    - extra North American rivers: ~155 named in the
#                               basin (Hay, Peel, Snare, Yellowknife, Taltson, ...)
# They are downloaded once into Workflows/data/naturalearth/ and read from
# there afterwards (delete that folder to download them again).
#
# WHERE THE RIVER NAMES ARE: there is no separate list in the package - the
# names are the `name` column of the downloaded layers (`riv` below, also
# name_en, name_fr, ...). Section 4 prints every river name inside the basin.
# =============================================================================

if (!requireNamespace("rnaturalearth", quietly = TRUE)) install.packages("rnaturalearth")
library(sf)
library(leaflet)
sf_use_s2(FALSE) # planar geometry: avoids s2 errors when clipping

# 1. SETTINGS ------------------------------------------------------------------

rivers_wanted <- c("Mackenzie", "Slave", "Peace", "Athabasca", "Liard",
                   "Hay", "Peel", "Great Bear", "Arctic Red", "South Nahanni"
                   )

user     <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
mrb_file <- paste0(user, "Shapefiles/MackenzieRiverBasin_FDA.shp")
ne_dir   <- paste0(user, "NWT_Waters_Scripts/Workflows/data/naturalearth") # download cache

basemap <- "carto" # see hydroclim::basemap_options()
label_at      <- c(Mackenzie = 0.35) # where each name sits along its river (0-1, default 0.5)

# 2. DATA ----------------------------------------------------------------------

# Natural Earth layer: read from the cache, download the first time
ne_layer <- function(type) {
  dir.create(ne_dir, recursive = TRUE, showWarnings = FALSE)
  out <- tryCatch(
    rnaturalearth::ne_load(scale = 10, type = type, category = "physical",
                           destdir = ne_dir, returnclass = "sf"),
    error = function(e) rnaturalearth::ne_download(scale = 10, type = type, category = "physical",
                                                   destdir = ne_dir, load = TRUE, returnclass = "sf"))
  out$layer <- type
  out[, c("name", "featurecla", "scalerank", "layer")]
}

# A river in the world layer is taken from there only (one main line); the North
# America layer only adds rivers the world layer does not have (Hay, Peel, ...).
# This also drops the ~35 Mackenzie Delta channels, which are only in the
# North America layer.
world <- ne_layer("rivers_lake_centerlines")
namer <- ne_layer("rivers_north_america")
riv   <- rbind(world, namer[!namer$name %in% world$name, ])

# Mackenzie River Basin outline (one polygon)
mrb <- st_read(mrb_file, quiet = TRUE) |>
  st_zm() |>
  st_transform(4326) |>
  st_make_valid() |>
  st_union()

# 3. SELECT AND CLIP -------------------------------------------------------------

rivers <- riv[riv$name %in% rivers_wanted, ] |>
  st_intersection(mrb) |>
  suppressWarnings()                                  # "attribute variables are assumed spatially constant"
rivers <- rivers[!st_is_empty(rivers), ]
rivers <- rivers[st_geometry_type(rivers) %in% c("LINESTRING", "MULTILINESTRING"), ]

missing <- setdiff(rivers_wanted, rivers$name)
if (length(missing)) message("Not found inside the basin: ", paste(missing, collapse = ", "),
                             " (check the spelling against section 4)")
print(table(rivers$name))

# 4. RIVER NAMES AVAILABLE INSIDE THE BASIN --------------------------------------

in_basin <- riv[lengths(st_intersects(riv, mrb)) > 0, ]
names_in_basin <- sort(unique(na.omit(in_basin$name)))
cat(length(names_in_basin), "named rivers in the Mackenzie Basin:\n")
print(names_in_basin)
# All names in the layers (whole world / North America): sort(unique(riv$name))

# 5. MAP -----------------------------------------------------------------------

river_col <- "#2b7bba" # one blue for all rivers and their names

## 5a. River name labels, placed on each river -----
# For each river: its longest piece, the point halfway along it, and the
# direction of the river there, so the name is rotated to follow it.
# Angle is worked out in Web Mercator (EPSG:3857), the projection leaflet draws in.
label_point <- function(geom, at = 0.5) {
  g <- st_union(geom)
  if (st_geometry_type(g) == "MULTILINESTRING") g <- st_line_merge(g)  # join touching pieces
  l <- st_transform(st_cast(g, "LINESTRING"), 3857)          # pieces of this river
  l <- l[which.max(st_length(l))]                            # longest piece
  p <- st_coordinates(st_line_sample(l, sample = at + c(-0.05, 0, 0.05)))
  ang <- -atan2(p[3, 2] - p[1, 2], p[3, 1] - p[1, 1]) * 180 / pi
  if (ang > 90)  ang <- ang - 180                            # keep the text upright
  if (ang < -90) ang <- ang + 180
  mid <- st_transform(st_sfc(st_point(p[2, 1:2]), crs = 3857), 4326)
  data.frame(lng = st_coordinates(mid)[1], lat = st_coordinates(mid)[2], angle = ang)
}

labs <- do.call(rbind, lapply(split(rivers, rivers$name), function(r)
  cbind(name = r$name[1], label_point(st_geometry(r),
                                      at = if (r$name[1] %in% names(label_at)) label_at[[r$name[1]]] else 0.5))))
labs$html <- sprintf(
  "<span style='display:inline-block; transform:rotate(%.0fdeg); color:%s'>%s</span>",
  labs$angle, river_col, labs$name)

label_style <- list(
  "font-size"   = "12px",
  "font-style"  = "italic",
  "font-weight" = "bold",
  "text-shadow" = "-1px -1px 0 #fff, 1px -1px 0 #fff, -1px 1px 0 #fff, 1px 1px 0 #fff"  # white halo
)

?add_basemap

map <- leaflet() |>
  hydroclim::add_basemap(basemap) |>              # CARTO + province/territory borders
  addPolygons(data = st_sf(geometry = mrb), color = "grey40", weight = 1.5,
              fillOpacity = 0.05, label = "Mackenzie River Basin") |>
  addPolylines(data = rivers, color = river_col, weight = 2, opacity = 0.9,
               label = ~name) |>
  addLabelOnlyMarkers(data = labs, lng = ~lng, lat = ~lat,
                      label = lapply(labs$html, htmltools::HTML),
                      labelOptions = labelOptions(noHide = TRUE, direction = "center",
                                                  textOnly = TRUE, style = label_style))
bb  <- st_bbox(mrb)                                 # open the map zoomed to the basin
map <- fitBounds(map, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
map

# Save it (optional):
# htmlwidgets::saveWidget(map, "test_rivers_map.html", selfcontained = TRUE)
