# ERA5-Land SWE - % of normal map for the Mackenzie River Basin (JS version, MULTIYEAR windows)
#
# MULTIYEAR VERSION: for date windows that cross Jan 1 (e.g. Oct 1 - Apr 1).
#   For same-year windows (e.g. Oct 1 - Nov 15) use ERA5_snow_mapping_JS.R instead.
#   Each .nc file / CSV column is named by the year the window ENDS:
#     Snow_2026 = Oct 1, 2025 - Apr 1, 2026  (the "2025-26" winter)
#   So current_year = 2026 maps winter 2025-26, and normal 1995-2025 = winters
#   1994-95 to 2024-25. The legend shows the winter as "2025-26".
#
# WHAT THIS SCRIPT DOES
#   Reads the max-SWE CSV made by ERA5_spring_snow_analysis.R (sections 0-4),
#   calculates % of normal for each grid point:
#       % of normal = SWE current year / mean SWE (normal period) x 100
#   clips to the Mackenzie River Basin, colours the points in 7 bins and saves
#   the map as .html (interactive) and a high-resolution .png for CorelDRAW.
#   ERA5-Land only - no manual snow survey / CanSWE site markers.
#
# OUTLINE  (in RStudio: Ctrl+Shift+O shows these sections)
#   0. Setup
#   1. User settings ...... window name, years, map + image options  <- EDIT
#   2. Read the CSV
#   3. Calculate % of normal + bins
#   4. Clip to the Mackenzie River Basin
#   5. Build the map
#   6. Save outputs (.html, .png, optional .csv / .tif)
#
# TO RUN A NEW WINDOW: change `file` and `map_label` in section 1, then run all.
#
# ONE-TIME REQUIREMENT for the .png: PhantomJS  ->  webshot::install_phantomjs()

# 0. SETUP ---------------------------------------------------------------------

`%>%` <- magrittr::`%>%`
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")))

# 1. USER SETTINGS -------------------------------------------------------------

## 1a. Which window (must match `file` used in ERA5_spring_snow_analysis.R) ----
file         <- "Oct1_Nov15_"  # reads <file>combined_max_snow.csv
map_label    <- "Oct 1-Nov15"   # shown in the legend title
current_year <- 2026         # END year of the winter being compared (2026 = Oct 2025 - Apr 2026)
normal_start <- 1995         # normal period, by END year (1995 = winter 1994-95)
normal_end   <- 2025         #                            (2025 = winter 2024-25)

# Winter labels for the legend, e.g. 2026 -> "2025-26"
winter_label <- function(y) paste0(y - 1, "-", substr(y, 3, 4))

## 1b. Early-season mask ----
# Cells whose normal SWE is below this are dropped: tiny normals give
# meaningless percentages (e.g. 2 mm vs 0.5 mm normal = 400%).
# Units are metres of water (0.005 = 5 mm). Set to 0 to keep every cell.
#min_normal_m <- 0.005
min_normal_m <- 0.000

## 1c. Map options ----
clip_to_basin <- TRUE   # keep only points inside the basin
show_basemap  <- TRUE   # dots on white, no basemap (this is also what removes the "API KEY REQUIRED" watermark)
basin_outline <- TRUE   # draw the basin boundary keep it for lining up; hide it in CorelDRAW afterwards if you like
add_legend    <- TRUE  # the template has its own legend - FALSE if you build the legend in CorelDRAW
add_scalebar  <- TRUE

## 1d. PNG size / resolution ----
# Final PNG is (img_width x img_zoom) by (img_height x img_zoom) pixels.
# 1000 x 800 at zoom 3 = 3000 x 2400 px. Keep these the SAME for every map so
# the basin sits in the same spot and CorelDRAW labels line up between maps.
img_width     <- 1000
img_height    <- 830
img_zoom      <- 3
webshot_delay <- 15     # seconds to wait for basemap tiles to load before the snapshot

## 1e. Optional extra outputs ----
save_csv <- TRUE    # table of lon, lat, SWE, normal, % of normal, bin
save_tif <- FALSE   # GeoTIFF of % of normal (for ArcGIS/QGIS)

## 1f. Folders ----
getwd()
#csv_dir     <- paste0(user, "/Desktop/Other Projects and Tasks/MTS presentation - Nov 2026/MTS Plots Oct 1_April1/")
csv_dir     <- paste0(user, "/Desktop/Other Projects and Tasks/MTS presentation - Nov 2026/MTS Plots_Oct310Nov15")
out_dir     <- paste0(csv_dir, "maps/")
basin_shp   <- paste0(user, "/Documents/R_Scripts/Packages/snow/data/Shapefiles/MackenzieRiverBasin_FDA.shp")
phantom_dir <- paste0(user, "/Documents/Modelling/phantomjs/phantomjs/bin")  # only used if it exists

# 2. READ THE CSV --------------------------------------------------------------
csv_path <- paste0(csv_dir, file, "combined_max_snow.csv")
csv_path
if (!file.exists(csv_path)) stop("CSV not found: ", csv_path,
                                 "\nRun ERA5_spring_snow_analysis.R (sections 0-4) with the same `file` first.")

era5 <- read.csv(csv_path) %>%
  dplyr::select(-dplyr::any_of("X"))   # drop the row-number column write.csv adds

## 2a. Check the year columns are there ----
cur_col   <- paste0("Snow_", current_year)
norm_cols <- paste0("Snow_", normal_start:normal_end)

if (!cur_col %in% names(era5)) stop("Column ", cur_col, " not in the CSV.")
missing_norm <- setdiff(norm_cols, names(era5))
if (length(missing_norm)) warning("Normal-period years missing from CSV: ",
                                  paste(missing_norm, collapse = ", "))
norm_cols <- intersect(norm_cols, names(era5))

# 3. CALCULATE % OF NORMAL + BINS ----------------------------------------------

## 3a. % of normal per grid point ----
pct <- era5 %>%
  dplyr::mutate(
    swe_current = .data[[cur_col]],
    swe_normal  = rowMeans(dplyr::across(dplyr::all_of(norm_cols)), na.rm = TRUE),
    per_norm    = swe_current / swe_normal * 100
  ) %>%
  dplyr::select(lon, lat, swe_current, swe_normal, per_norm)

## 3b. Drop no-data and near-zero-normal cells ----
n_masked <- sum(is.finite(pct$per_norm) & pct$swe_normal < min_normal_m, na.rm = TRUE)
pct <- pct %>%
  dplyr::filter(is.finite(per_norm), swe_normal >= min_normal_m)
cat(sprintf("Cells dropped for normal < %.0f mm: %d\n", min_normal_m * 1000, n_masked))

## 3c. Colour bins (same as the deck maps) ----
bin_breaks <- c(0, 50, 70, 90, 110, 130, 150, Inf)
bin_labels <- c("< 50%", "51 - 70%", "71 - 90%", "91 - 110%",
                "111 - 130%", "131 - 150%", "> 151%")
bin_cols   <- c("#D73027", "#FC8D59", "#FEE090", "#FFFFBF",
                "#E0F3F8", "#91BFDB", "#4575B4")   # RdYlBu, red = below normal

pct$Bin <- cut(pct$per_norm, breaks = bin_breaks, labels = bin_labels, include.lowest = TRUE)

# 4. CLIP TO THE MACKENZIE RIVER BASIN -----------------------------------------

basin <- sf::st_read(basin_shp, quiet = TRUE) %>%
  sf::st_zm() %>%
  sf::st_transform(4326) %>%
  sf::st_make_valid()

pts <- sf::st_as_sf(pct, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
if (clip_to_basin) pts <- sf::st_filter(pts, basin)

cat("Points on the map:", nrow(pts), "\n")
print(table(pts$Bin))

# 5. BUILD THE MAP -------------------------------------------------------------

pal <- leaflet::colorFactor(palette = bin_cols, levels = bin_labels, na.color = NA)
bb  <- sf::st_bbox(basin)

#map <- leaflet::leaflet(options = leaflet::leafletOptions(zoomControl = FALSE))
map <- leaflet::leaflet(options = leaflet::leafletOptions(zoomControl = FALSE,
                                                          zoomSnap = 0.1, zoomDelta = 0.1)) # Without zoomSnap = 0.1, the map can only zoom in whole steps, so it lands on the next step out and shows too much.

## 5a. Basemap ----
if (show_basemap) {
  #map <- map %>% leaflet::addProviderTiles(leaflet::providers$CartoDB.PositronNoLabels) # carto is now paid version basemap
  #map <- map %>% leaflet::addProviderTiles(leaflet::providers$Esri.WorldGrayCanvas)
  map <- map %>% leaflet::addProviderTiles(leaflet::providers$Esri.WorldTopoMap) # other option
}


## 5b. SWE % of normal points ----
map <- map %>%
  leaflet::addCircleMarkers(data = pts,
                            fillColor = ~pal(Bin), color = ~pal(Bin),
                            fillOpacity = 1, opacity = 1,
                            weight = 0, radius = 1)

## 5c. Basin outline, scale bar, legend ----
if (basin_outline) {
  map <- map %>%
    leaflet::addPolygons(data = basin, color = "grey", weight = 2,
                         opacity = 0.5, fillOpacity = 0)
}

if (add_scalebar) map <- map %>% 
  leaflet::addScaleBar(position = "bottomright")

if (add_legend) {
  map <- map %>%
    leaflet::addLegend(
      position = "bottomleft",
      colors   = bin_cols,
      labels   = bin_labels,
      title    = paste0("Snow Water Equivalent<br>", map_label, " ", winter_label(current_year),
                        "<br>% of ", winter_label(normal_start), " to ",
                        winter_label(normal_end), " average"),
      opacity  = 1
    )
}

## 5d. Fixed framing on the basin (same view every map) ----
#map <- map %>% leaflet::fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])

map <- map %>% leaflet::fitBounds(lng1 = -150, lat1 = 49,   # SW corner: mid-Alaska, 49th parallel
                                  lng2 = -98,  lat2 = 70)   # NE corner: mid-Manitoba, NWT coast


## Lift the legend above the attribution text ----
legend_lift_px <- 35   # increase if it still overlaps
map <- map %>%
  htmlwidgets::prependContent(htmltools::tags$style(
    sprintf(".leaflet-bottom.leaflet-left .legend { margin-bottom: %dpx; }", legend_lift_px)
  ))

map   # preview in the RStudio Viewer

# 6. SAVE OUTPUTS --------------------------------------------------------------

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
tag       <- paste0("map_MRB_", file, current_year - 1, "_", current_year)   # e.g. map_MRB_Oct1_April1_2025_2026
html_path <- paste0(out_dir, tag, ".html")
png_path  <- paste0(out_dir, tag, ".png")

## 6a. Interactive .html ----
htmlwidgets::saveWidget(map, file = html_path, selfcontained = TRUE)

## 6b. High-res .png for CorelDRAW ----
if (dir.exists(phantom_dir)) Sys.setenv(PATH = paste(phantom_dir, Sys.getenv("PATH"), sep = ";"))
if (!webshot::is_phantomjs_installed()) stop("PhantomJS not found: run webshot::install_phantomjs() once, then rerun section 6.")

webshot2::webshot(html_path, png_path, 
                  # webshot 2 opens your saved HTML file in an invisible (headless) Chrome window 
                  # and takes a screenshot of it to the png path
                 delay = webshot_delay,
                 vwidth = img_width, vheight = img_height,
                 zoom = img_zoom)

## 6c. Optional: table and GeoTIFF of % of normal ----
if (save_csv) {
  write.csv(sf::st_drop_geometry(pts), paste0(out_dir, tag, "_pernorm.csv"), row.names = FALSE)
}
if (save_tif) {
  xyz <- sf::st_drop_geometry(pts)[, c("lon", "lat", "per_norm")]
  r   <- terra::rast(xyz, type = "xyz", crs = "EPSG:4326", digits = 4)
  terra::writeRaster(r, paste0(out_dir, tag, "_pernorm.tif"), overwrite = TRUE)
}

cat("\nSaved to:", out_dir, "\n")
png_path

