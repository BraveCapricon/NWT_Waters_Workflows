# =============================================================================
# ERA5-Land SWE maps (Mackenzie River Basin and its sub-basins)
#
#   map_swe_wateryear()     % of normal, windows crossing Jan 1 ("2025-26")
#   map_swe_calendaryear()  % of normal, windows inside one calendar year ("2026")
#   map_swe_remaining()     snow left on a date: % of a baseline, mm SWE, or change
#   map_basin_inset()       small locator map of one sub-basin inside the NWT
#   add_swe_sites()         snow survey sites (% of average) on any of these maps
#
#   swe_percent_normal()    the % of normal table behind the % of normal maps
#   swe_remaining()         the table behind map_swe_remaining()
#   basin_average()         basin mean of any of those tables
#   mrb_basin(), nwt_basin()  basin outlines shipped with the package
# =============================================================================

# ---- Colour bins -------------------------------------------------------------

.bins <- list(
  # % of normal, ERA5 maps
  standard = list(
    breaks = c(0, 50, 70, 90, 110, 130, 150, Inf),
    labels = c("< 50%", "51 - 70%", "71 - 90%", "91 - 110%",
               "111 - 130%", "131 - 150%", "> 151%"),
    cols = c("#D73027", "#FC8D59", "#FEE090", "#FFFFBF",
             "#E0F3F8", "#91BFDB", "#4575B4")),        # RdYlBu, red = below normal
  # % of normal with more classes above 150% (April 1 spring outlook map)
  extended = list(
    breaks = c(0, 50, 70, 90, 110, 130, 150, 250, 350, Inf),
    labels = c("< 50%", "51 - 70%", "71 - 90%", "91 - 110%", "111 - 130%",
               "131 - 150%", "151 - 250%", "251 - 350%", "> 350%"),
    cols = c("#D73027", "#FDAE61", "#FEE090", "#FFFFBF", "#E0F3F8",
             "#ABD9E9", "#74ADD1", "#4575B4", "#043678")),
  # map_swe_remaining(mode = "percent")
  percent = list(
    breaks = c(0, 10, 25, 50, 75, 90, 100, Inf),
    labels = c("< 10%", "10 - 25%", "26 - 50%", "51 - 75%",
               "76 - 90%", "91 - 100%", "> 100%"),
    cols = c("#D73027", "#FC8D59", "#FEE090", "#FFFFBF",
             "#E0F3F8", "#91BFDB", "#4575B4")),        # red = little snow left
  # map_swe_remaining(mode = "swe")
  swe = list(
    breaks = c(0, 10, 25, 50, 100, 200, 400, Inf),
    labels = c("< 10", "10 - 25", "25 - 50", "50 - 100",
               "100 - 200", "200 - 400", "> 400"),
    cols = c("#FFFFCC", "#C7E9B4", "#7FCDBB", "#41B6C4",
             "#1D91C0", "#225EA8", "#0C2C84")),        # YlGnBu, dark = more snow
  # map_swe_remaining(mode = "diff")
  diff = list(
    breaks = c(-Inf, -200, -100, -50, -10, 10, 50, 100, 200, Inf),
    labels = c("< -200", "-200 to -100", "-100 to -50", "-50 to -10",
               "-10 to 10", "10 to 50", "50 to 100", "100 to 200", "> 200"),
    cols = c("#B2182B", "#D6604D", "#F4A582", "#FDDBC7", "#F7F7F7",
             "#D1E5F0", "#92C5DE", "#4393C3", "#2166AC")) # RdBu, red = less snow
)

.get_bins <- function(bins) {
  if (!bins %in% names(.bins)) {
    stop("bins must be one of: ", paste0("\"", names(.bins), "\"", collapse = ", "))
  }
  .bins[[bins]]
}

.bin <- function(x, bins) {
  b <- .get_bins(bins)
  cut(x, breaks = b$breaks, labels = b$labels, include.lowest = TRUE)
}

# ---- Basins ------------------------------------------------------------------

#' Mackenzie River Basin outline
#'
#' Reads the basin shapefile bundled with the package.
#'
#' @return sf polygon in EPSG:4326.
#' @export
mrb_basin <- function() {
  shp <- system.file("extdata", "shapefiles", "MackenzieRiverBasin_FDA.shp",
                     package = "snow.nwt", mustWork = TRUE)
  sf::st_read(shp, quiet = TRUE) %>%
    sf::st_zm() %>%
    sf::st_transform(4326) %>%
    sf::st_make_valid()
}

#' Sub-basin and NWT border outlines
#'
#' The basins used for the April 1 spring outlook maps, bundled with the
#' package (Water Survey of Canada drainage basins, simplified to about 250 m):
#'
#' "Mackenzie Basin" (mainstem: the MRB minus the Peel, Great Bear and Liard
#' basins), "Hay Basin", "Liard Basin", "Nahanni Basin", "Great Bear Basin",
#' "Great Slave Lake Basin" (local area: minus the Slave, Hay and Taltson
#' basins), "Peel Basin", "Taltson Basin", "Slave River Basin", "Snare Basin",
#' "Yellowknife Basin" and "NWT Border".
#'
#' @param name One or more basin names. `NULL` (default) returns them all.
#' @return sf data frame (columns `name`, `wsc_id`) in EPSG:4326.
#' @examples
#' nwt_basin()$name
#' liard <- nwt_basin("Liard Basin")
#' @export
nwt_basin <- function(name = NULL) {
  gpkg <- system.file("extdata", "shapefiles", "nwt_basins.gpkg",
                      package = "snow.nwt", mustWork = TRUE)
  b <- sf::st_read(gpkg, quiet = TRUE)
  if (is.null(name)) return(b)
  bad <- setdiff(name, b$name)
  if (length(bad)) {
    stop("Unknown basin: ", paste0("\"", bad, "\"", collapse = ", "),
         ". Choose from: ", paste0("\"", b$name, "\"", collapse = ", "), call. = FALSE)
  }
  b[match(name, b$name), ]
}

# Resolve basin / basin_name into list(sf, tag, is_mrb)
.resolve_basin <- function(basin, basin_name) {
  if (!is.null(basin_name)) {
    if (!is.null(basin)) stop("Give `basin` or `basin_name`, not both.")
    return(list(sf = nwt_basin(basin_name), tag = gsub("[^A-Za-z0-9]+", "_", basin_name),
                is_mrb = FALSE))
  }
  if (is.null(basin)) return(list(sf = mrb_basin(), tag = "MRB", is_mrb = TRUE))
  list(sf = sf::st_transform(basin, 4326), tag = "MRB", is_mrb = FALSE)
}

#' Basin average of a gridded or site table
#'
#' Mean of a value column over the points that fall inside each basin, as a
#' simple mean and weighted by cos(latitude), since 0.1-degree grid cells get
#' smaller towards the pole.
#'
#' @param data Table with `lon`/`lat` columns (or an sf of points), e.g. from
#'   [swe_percent_normal()] or [swe_remaining()].
#' @param basin Basin name(s) for [nwt_basin()], or an sf polygon.
#' @param value Column to average (`"per_norm"` for % of normal tables,
#'   `"value"` for [swe_remaining()] tables).
#' @return Data frame: basin, n, mean, mean_areawt.
#' @examples
#' \dontrun{
#' basin_average(pct, c("Liard Basin", "Nahanni Basin"))
#' }
#' @export
basin_average <- function(data, basin, value = "per_norm") {
  pts <- .as_points(data)
  if (!value %in% names(pts)) stop("Column \"", value, "\" not in `data`.")
  basins <- if (is.character(basin)) nwt_basin(basin) else sf::st_transform(basin, 4326)
  nm <- if ("name" %in% names(basins)) basins$name else paste("basin", seq_len(nrow(basins)))
  do.call(rbind, lapply(seq_len(nrow(basins)), function(i) {
    inside <- suppressMessages(sf::st_filter(pts, basins[i, ]))
    lat <- sf::st_coordinates(inside)[, "Y"]
    v <- inside[[value]]
    data.frame(basin = nm[i], n = nrow(inside),
               mean = mean(v, na.rm = TRUE),
               mean_areawt = stats::weighted.mean(v, cos(lat * pi / 180), na.rm = TRUE))
  }))
}

# Table with lon/lat (or Long/Lat, longitude/latitude) -> sf points
.as_points <- function(data) {
  if (inherits(data, "sf")) return(sf::st_transform(data, 4326))
  xy <- list(c("lon", "lat"), c("Long", "Lat"), c("longitude", "latitude"),
             c("Longitude", "Latitude"))
  hit <- Filter(function(p) all(p %in% names(data)), xy)
  if (!length(hit)) stop("Need lon/lat (or Long/Lat) columns.")
  sf::st_as_sf(as.data.frame(data), coords = hit[[1]], crs = 4326, remove = FALSE)
}

# ---- Basemap -----------------------------------------------------------------

# Same choices as hydroclim::basemap_options() (snow.nwt does not depend on
# hydroclim, so this is a copy - keep the two lists the same).
#   "carto"        CARTO light, no labels (default)
#   "carto_labels" CARTO light, with place names
#   "carto_dark"   CARTO dark, no labels
#   "esri_topo"    Esri topographic
#   "esri_imagery" Esri satellite imagery
#   "esri_gray"    Esri light grey canvas
#   "osm"          OpenStreetMap
#   "none"         no background (NULL works too)
# CARTO uses CARTO_API_KEY from .Renviron when it is set, otherwise the free
# CARTO tiles. Any other leaflet provider name also works. "carto_key" (old
# name) = "carto".
.basemap_choices <- c("carto", "carto_labels", "carto_dark", "esri_topo",
                      "esri_imagery", "esri_gray", "osm", "none")

.add_basemap <- function(map, basemap, group = NULL) {
  basemap <- basemap[1]
  if (is.null(basemap) || is.na(basemap) || basemap == "none") return(map)
  if (basemap == "carto_key") basemap <- "carto"

  carto_styles <- c(carto        = "light_nolabels",
                    carto_labels = "light_all",
                    carto_dark   = "dark_nolabels")
  carto_free   <- c(carto        = "CartoDB.PositronNoLabels",
                    carto_labels = "CartoDB.Positron",
                    carto_dark   = "CartoDB.DarkMatterNoLabels")
  providers    <- c(esri_topo    = "Esri.WorldTopoMap",
                    esri_imagery = "Esri.WorldImagery",
                    esri_gray    = "Esri.WorldGrayCanvas",
                    osm          = "OpenStreetMap.Mapnik")

  if (basemap %in% names(carto_styles)) {
    key <- Sys.getenv("CARTO_API_KEY")
    if (!nzchar(key)) {
      return(leaflet::addProviderTiles(map, carto_free[[basemap]], group = group))
    }
    return(leaflet::addTiles(
      map,
      urlTemplate = sprintf("https://{s}.basemaps.cartocdn.com/rastertiles/%s/{z}/{x}/{y}.png?key=%s",
                            carto_styles[[basemap]], key),
      attribution = paste0(
        '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>, ',
        '&copy; <a href="https://carto.com/attributions">CARTO</a>'),
      options = leaflet::tileOptions(subdomains = "abcd", maxZoom = 20),
      group = group))
  }

  if (basemap %in% names(providers)) basemap <- providers[[basemap]]
  if (!basemap %in% names(leaflet::providers)) {
    stop("basemap = \"", basemap, "\" is not known. Use one of: ",
         paste(.basemap_choices, collapse = ", "),
         ", or a name from names(leaflet::providers).", call. = FALSE)
  }
  leaflet::addProviderTiles(map, basemap, group = group)
}

# Province/territory borders (NWT-AB, AB-BC, YT-NWT, ...): the CARTO tiles only
# show country borders. Shared borders only (no coastline), from Statistics
# Canada via canadianmaps, simplified. Same file as in hydroclim.
.add_borders <- function(map, color = "#666666", weight = 1.2, opacity = 0.9) {
  f <- system.file("extdata", "shapefiles", "province_borders.gpkg",
                   package = "snow.nwt", mustWork = TRUE)
  leaflet::addPolylines(map, data = sf::st_read(f, quiet = TRUE), color = color,
                        weight = weight, opacity = opacity)
}

# ---- Survey sites ------------------------------------------------------------

#' Add snow survey sites to a SWE map
#'
#' Draws each site as a circle coloured by its percent of average, with the
#' site name as a label and a popup with the values. Used by the April 1
#' spring outlook map; also available through the `sites` argument of
#' [map_swe_wateryear()] / [map_swe_calendaryear()].
#'
#' @param map A leaflet map, e.g. from [map_swe_calendaryear()].
#' @param sites Data frame (or sf) with one row per site and columns
#'   `Site`, `Percent_Normal`, and `Long`/`Lat` (or `lon`/`lat`). Optional
#'   columns shown in the popup: `Current_SWE` (mm), `Current_Depth` (cm),
#'   `Length_Total` (years of record), `Jurisdiction`.
#' @param bins Colour classes: `"extended"` (default, up to > 350%) or
#'   `"standard"` (up to > 151%). Use the same as the ERA5 layer.
#' @param radius Circle radius in pixels.
#' @return The map with the sites added.
#' @export
add_swe_sites <- function(map, sites, bins = "extended", radius = 7) {
  pts <- .as_points(sites)
  if (!"Percent_Normal" %in% names(pts)) stop("`sites` needs a Percent_Normal column.")
  pts <- pts[is.finite(pts$Percent_Normal), ]
  b <- .get_bins(bins)
  pts$Bin <- .bin(pts$Percent_Normal, bins)
  pal <- leaflet::colorFactor(b$cols, levels = b$labels, na.color = NA)

  fmt <- function(col, lab, digits = 1) {
    if (!col %in% names(pts)) return("")
    paste0(lab, ": ", round(as.numeric(pts[[col]]), digits), "<br>")
  }
  popup <- paste0(
    if ("Jurisdiction" %in% names(pts)) paste0("<b>", pts$Jurisdiction, "</b><br>") else "",
    "Percent of average (%): ", round(pts$Percent_Normal, 1), "<br>",
    fmt("Current_SWE", "SWE (mm)"), fmt("Current_Depth", "Snow depth (cm)"),
    fmt("Length_Total", "Years of record", 0))

  leaflet::addCircleMarkers(map, data = pts, color = "black", weight = 1,
                            fillColor = ~pal(Bin), radius = radius,
                            opacity = 0.8, fillOpacity = 0.8,
                            label = if ("Site" %in% names(pts)) ~Site else NULL,
                            popup = popup)
}

# Keep sites inside the basin, plus any named in `keep`
.clip_sites <- function(sites, basin, keep = NULL) {
  pts <- .as_points(sites)
  inside <- lengths(sf::st_intersects(pts, sf::st_union(basin))) > 0
  if (!is.null(keep) && "Site" %in% names(pts)) inside <- inside | pts$Site %in% keep
  pts[inside, ]
}

# ---- % of normal table -------------------------------------------------------

#' Percent of normal SWE per grid point
#'
#' `% of normal = SWE current year / mean SWE over the normal period x 100`.
#'
#' @param data Wide table from [era5_max_table()] (lon, lat, Snow_<year>) or a
#'   path to a CSV of it.
#' @param current_year Year to compare (end year for water-year windows).
#' @param normal_start,normal_end Normal period (end years for water years).
#' @param min_normal_m Drop cells whose normal SWE is below this (metres of
#'   water; 0.005 = 5 mm). Tiny normals give meaningless percentages.
#' @param bins Colour classes for the `Bin` column: `"standard"` (top class
#'   `> 151%`) or `"extended"` (top class `> 350%`, as on the April 1 map).
#' @return Data frame: lon, lat, swe_current, swe_normal, per_norm, Bin.
#' @export
swe_percent_normal <- function(data, current_year, normal_start = 1995,
                               normal_end = current_year - 1, min_normal_m = 0,
                               bins = "standard") {
  if (is.character(data)) data <- utils::read.csv(data)
  data <- dplyr::select(data, -dplyr::any_of("X"))

  cur_col <- paste0("Snow_", current_year)
  norm_cols <- paste0("Snow_", normal_start:normal_end)
  if (!cur_col %in% names(data)) stop("Column ", cur_col, " not in the data.")
  missing_norm <- setdiff(norm_cols, names(data))
  if (length(missing_norm)) {
    warning("Normal-period years missing: ", paste(missing_norm, collapse = ", "))
  }
  norm_cols <- intersect(norm_cols, names(data))
  if (!length(norm_cols)) stop("No normal-period columns found.")

  pct <- data.frame(
    lon = data$lon,
    lat = data$lat,
    swe_current = data[[cur_col]],
    swe_normal = rowMeans(data[, norm_cols, drop = FALSE], na.rm = TRUE)
  )
  pct$per_norm <- pct$swe_current / pct$swe_normal * 100

  keep <- is.finite(pct$per_norm) & pct$swe_normal >= min_normal_m
  n_masked <- sum(is.finite(pct$per_norm) & pct$swe_normal < min_normal_m, na.rm = TRUE)
  if (min_normal_m > 0) {
    message(sprintf("Cells dropped for normal < %.0f mm: %d", min_normal_m * 1000, n_masked))
  }
  pct <- pct[keep, , drop = FALSE]
  pct$Bin <- .bin(pct$per_norm, bins)
  pct
}

# ---- Snow remaining table ----------------------------------------------------

#' Snow remaining on a date
#'
#' Compares ERA5-Land SWE on one day with a baseline (for example the April 1
#' maximum). Works directly on the daily-maximum water-year files from
#' [get_era5_swe_dates()], so no extra download is needed: the target day and
#' the baseline days are cut out of the file(s).
#'
#' * `"percent"`: SWE on `target_date` as % of the baseline
#' * `"swe"`: SWE on `target_date` in mm (baseline not used)
#' * `"diff"`: SWE on `target_date` minus the baseline, in mm
#'
#' @param target .nc file holding `target_date` (daily SWE, e.g.
#'   `swe_wy_2025-26.nc`).
#' @param target_date Day to map. `NULL` (default) = last day in `target`.
#' @param baseline .nc file holding the baseline days. Defaults to `target`.
#' @param baseline_dates One day, or `c(first, last)`; the baseline is the
#'   maximum SWE over those days. For "% of April 1 max" use e.g.
#'   `c("2026-04-01", "2026-04-02")`. Not needed for `mode = "swe"`.
#' @param mode `"percent"`, `"swe"` or `"diff"`.
#' @inheritParams era5_point_max
#' @return Data frame: lon, lat, swe_target, swe_baseline (m), value, Bin.
#' @export
swe_remaining <- function(target, target_date = NULL, baseline = target,
                          baseline_dates = NULL, mode = c("percent", "swe", "diff"),
                          lat_min = 51, lat_max = 80, long_min = -140, long_max = -105,
                          interval = 0.1) {
  mode <- match.arg(mode)
  if (is.null(target_date)) target_date <- max(as.Date(terra::time(terra::rast(target))), na.rm = TRUE)
  target_date <- as.Date(target_date)

  grid <- list(lat_min = lat_min, lat_max = lat_max, long_min = long_min,
               long_max = long_max, interval = interval)
  tgt <- do.call(era5_point_max, c(list(target, "target", date_start = target_date,
                                        date_end = target_date), grid))
  out <- data.frame(lon = tgt$lon, lat = tgt$lat, swe_target = tgt$Snow_target,
                    swe_baseline = NA_real_)

  if (mode != "swe") {
    if (is.null(baseline_dates)) stop("Give `baseline_dates` for mode = \"", mode, "\".")
    bd <- as.Date(baseline_dates)
    base <- do.call(era5_point_max, c(list(baseline, "base", date_start = min(bd),
                                           date_end = max(bd)), grid))
    out$swe_baseline <- base$Snow_base[match(paste(out$lon, out$lat),
                                             paste(base$lon, base$lat))]
  }

  out$value <- switch(mode,
    percent = ifelse(out$swe_baseline > 0, out$swe_target / out$swe_baseline * 100, NA),
    swe     = out$swe_target * 1000,
    diff    = (out$swe_target - out$swe_baseline) * 1000)
  out <- out[is.finite(out$value), , drop = FALSE]
  out$Bin <- .bin(out$value, mode)
  attr(out, "target_date") <- target_date
  attr(out, "baseline_dates") <- if (mode == "swe") NULL else as.Date(baseline_dates)
  out
}

# ---- Shared map engine -------------------------------------------------------

# pts: data frame with lon, lat, Bin. Returns the leaflet map.
.grid_map <- function(pts, bins, legend_title, b, basin_outline, basemap,
                      add_legend, add_scalebar, bounds, sites, sites_bins,
                      borders = TRUE) {
  bn <- .get_bins(bins)
  pal <- leaflet::colorFactor(palette = bn$cols, levels = bn$labels, na.color = NA)

  map <- leaflet::leaflet(options = leaflet::leafletOptions(
    zoomControl = FALSE, zoomSnap = 0.1, zoomDelta = 0.1))
  map <- .add_basemap(map, basemap)
  map <- leaflet::addCircleMarkers(map, data = pts, lng = ~lon, lat = ~lat,
                                   fillColor = ~pal(Bin), color = ~pal(Bin),
                                   fillOpacity = 1, opacity = 1, weight = 0, radius = 1)
  if (borders) map <- .add_borders(map) # on top of the SWE colours
  if (basin_outline) {
    map <- if (b$is_mrb) {
      leaflet::addPolygons(map, data = b$sf, color = "grey", weight = 2,
                           opacity = 0.5, fillOpacity = 0)
    } else {
      leaflet::addPolygons(map, data = b$sf, color = "black", weight = 2,
                           opacity = 1, fillOpacity = 0)
    }
  }
  if (!is.null(sites) && nrow(sites)) map <- add_swe_sites(map, sites, bins = sites_bins)
  if (add_scalebar) map <- leaflet::addScaleBar(map, position = "bottomright")
  if (add_legend) {
    map <- leaflet::addLegend(map, position = "bottomleft", colors = bn$cols,
                              labels = bn$labels, opacity = 1, title = legend_title)
    # lift the legend above the attribution text
    map <- htmlwidgets::prependContent(map, htmltools::tags$style(
      ".leaflet-bottom.leaflet-left .legend { margin-bottom: 35px; }"))
  }
  if (is.null(bounds)) {
    bounds <- if (b$is_mrb) c(-150, 49, -98, 70) else {
      bb <- sf::st_bbox(b$sf)
      pad <- 0.05 * max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]])
      c(bb[["xmin"]] - pad, bb[["ymin"]] - pad, bb[["xmax"]] + pad, bb[["ymax"]] + pad)
    }
  }
  leaflet::fitBounds(map, bounds[1], bounds[2], bounds[3], bounds[4])
}

# Save .html (+ .png); returns the paths invisibly
.save_map <- function(map, out_dir, tag, save_png, img_width, img_height, img_zoom,
                      webshot_delay) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  html_path <- file.path(out_dir, paste0(tag, ".html"))
  # self-contained HTML needs pandoc (bundled with RStudio); otherwise save
  # the HTML with a <tag>_files folder next to it
  tryCatch(
    htmlwidgets::saveWidget(map, file = html_path, selfcontained = TRUE),
    error = function(e) {
      message("pandoc not found: saving HTML with a ", tag, "_files folder instead.")
      htmlwidgets::saveWidget(map, file = html_path, selfcontained = FALSE)
    })
  message("Saved ", html_path)

  if (save_png) {
    if (!requireNamespace("webshot2", quietly = TRUE)) {
      warning("Install 'webshot2' to save the PNG: install.packages('webshot2')")
    } else {
      png_path <- file.path(out_dir, paste0(tag, ".png"))
      webshot2::webshot(html_path, png_path, delay = webshot_delay,
                        vwidth = img_width, vheight = img_height, zoom = img_zoom)
      message("Saved ", png_path)
    }
  }
  invisible(html_path)
}

.save_table <- function(pts, out_dir, tag, value_col, save_csv, save_tif) {
  if (save_csv) {
    utils::write.csv(pts, file.path(out_dir, paste0(tag, "_", value_col, ".csv")),
                     row.names = FALSE)
  }
  if (save_tif) {
    r <- terra::rast(pts[, c("lon", "lat", value_col)], type = "xyz",
                     crs = "EPSG:4326", digits = 4)
    terra::writeRaster(r, file.path(out_dir, paste0(tag, "_", value_col, ".tif")),
                       overwrite = TRUE)
  }
}

# Clip grid points to the basin; drops the geometry again
.clip_grid <- function(pts, b, clip_to_basin) {
  if (!clip_to_basin) return(pts)
  sp <- sf::st_as_sf(pts, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  inside <- lengths(sf::st_intersects(sp, sf::st_union(b$sf))) > 0
  pts[inside, , drop = FALSE]
}

# ---- % of normal maps --------------------------------------------------------

.map_swe <- function(data, current_year, normal_start, normal_end, map_label,
                     water_year, min_normal_m, window, basin, basin_name, clip_to_basin,
                     basemap, show_basemap, basin_outline, add_legend, add_scalebar,
                     bounds, bins, sites, sites_keep, out_dir, save_png, save_csv,
                     save_tif, img_width, img_height, img_zoom, webshot_delay,
                     title_date = NULL, legend_title = NULL, borders = TRUE) {
  lab <- if (water_year) water_year_label else as.character
  if (!show_basemap) basemap <- NULL
  b <- .resolve_basin(basin, basin_name)

  pct <- swe_percent_normal(data, current_year, normal_start, normal_end, min_normal_m,
                            bins = bins)
  pct <- .clip_grid(pct, b, clip_to_basin)
  message("Points on the map: ", nrow(pct))

  if (!is.null(sites)) {
    sites <- if (clip_to_basin) .clip_sites(sites, b$sf, sites_keep) else .as_points(sites)
    message("Sites on the map: ", nrow(sites))
  }
  if (!is.null(basin_name)) {
    avg <- basin_average(pct, b$sf, "per_norm")
    message(sprintf("%s average, ERA5-Land: %.0f%% of normal", basin_name, avg$mean))
    if (!is.null(sites) && nrow(sites)) {
      message(sprintf("%s average, survey sites: %.0f%% of normal (%d sites)", basin_name,
                      mean(sites$Percent_Normal, na.rm = TRUE), nrow(sites)))
    }
  }

  normal_txt <- if (water_year) {
    paste0(lab(normal_start), " to ", lab(normal_end))
  } else {
    paste0(normal_start, "-", normal_end)
  }
  # One day: "Nov 24, 2026" ; range: "Oct 1-Nov 24 2026-27"
  when <- if (!is.null(title_date)) {
    d <- as.Date(title_date)
    paste0(format(d, "%b"), " ", as.integer(format(d, "%d")), ", ", format(d, "%Y"))
  } else {
    paste0(map_label, " ", lab(current_year))
  }
  title <- paste0("Snow Water Equivalent<br>", when,
                  "<br>% of ", normal_txt, " average")
  if (!is.null(legend_title)) title <- legend_title # caller's own legend title

  map <- .grid_map(pct, bins, title, b, basin_outline, basemap, add_legend,
                   add_scalebar, bounds, sites, sites_bins = bins, borders = borders)

  if (!is.null(out_dir)) {
    if (is.null(window)) window <- gsub("[^A-Za-z0-9]+", "_", map_label)
    tag <- paste0("map_", b$tag, "_", window, "_", lab(current_year))
    .save_map(map, out_dir, tag, save_png, img_width, img_height, img_zoom, webshot_delay)
    .save_table(pct, out_dir, tag, "pernorm", save_csv, save_tif)
    if (save_csv && !is.null(sites) && nrow(sites)) {
      utils::write.csv(sf::st_drop_geometry(sites),
                       file.path(out_dir, paste0(tag, "_sites.csv")), row.names = FALSE)
    }
  }
  map
}

#' Map SWE % of normal for a water-year window (crossing Jan 1)
#'
#' For windows like Oct 1 - Apr 1, where each `Snow_<year>` column is labelled
#' by the year the window ends. `current_year = 2026` maps winter 2025-26, and
#' the legend and file names use water-year labels (`2025-26`,
#' `% of 1994-95 to 2024-25 average`, `map_MRB_Oct1_Apr1_2025-26.png`).
#'
#' @param data Wide table from [era5_max_table()] or a path to its CSV.
#' @param current_year End year of the winter to map (2026 = 2025-26).
#' @param normal_start,normal_end Normal period, by end year
#'   (1995 = winter 1994-95).
#' @param map_label Window text for the legend, e.g. "Oct 1-Apr 1".
#' @param min_normal_m Drop cells with normal SWE below this (metres).
#' @param window Window name for output files. Defaults to `map_label`
#'   with spaces/punctuation replaced by `_`.
#' @param basin sf polygon to clip to and outline. Defaults to [mrb_basin()].
#' @param basin_name Map one sub-basin instead, by name (see [nwt_basin()]),
#'   e.g. `"Liard Basin"`. The map zooms to the basin, the outline is drawn in
#'   black, file names start `map_Liard_Basin_...`, and the basin averages are
#'   printed.
#' @param clip_to_basin Keep only points (and sites) inside the basin.
#' @param basemap Background map, one of:
#'   `"carto"` (default: CARTO light, no labels), `"carto_labels"` (CARTO
#'   light with place names), `"carto_dark"`, `"esri_topo"`, `"esri_imagery"`,
#'   `"esri_gray"`, `"osm"` (OpenStreetMap) or `"none"`. CARTO uses your
#'   `CARTO_API_KEY` from `.Renviron` when it is set, otherwise the free CARTO
#'   tiles. Any leaflet provider name also works (`names(leaflet::providers)`).
#' @param show_basemap `FALSE` is the same as `basemap = "none"`.
#' @param basin_outline Draw the basin boundary.
#' @param add_legend,add_scalebar Add legend / scale bar.
#' @param bounds Fixed view `c(lng1, lat1, lng2, lat2)`. `NULL` (default) uses
#'   a fixed MRB view, or fits the basin when `basin`/`basin_name` is given.
#'   Keep it the same for every map so CorelDRAW labels line up.
#' @param bins Colour classes: `"standard"` (up to > 151%) or `"extended"`
#'   (up to > 350%, as on the April 1 map). Applies to the sites too.
#' @param sites Optional snow survey sites to draw on top (see
#'   [add_swe_sites()] for the columns).
#' @param sites_keep Site names to keep even if they are outside the basin
#'   (e.g. `c("Fort Simpson", "Checkpoint")` for the Liard).
#' @param out_dir Folder to save outputs in. `NULL` (default) only returns the map.
#' @param save_png Save a high-res PNG (needs the webshot2 package and Chrome).
#' @param save_csv Save the % of normal table (and the sites) as CSV.
#' @param save_tif Save % of normal as GeoTIFF.
#' @param img_width,img_height,img_zoom PNG size; final pixels are
#'   width x zoom by height x zoom.
#' @param webshot_delay Seconds to wait for basemap tiles before the snapshot.
#' @param title_date For a one-day (snapshot) map, the date (Date or
#'   "YYYY-MM-DD"). The legend title then shows that date, e.g. "Nov 24, 2026",
#'   instead of `map_label` and the year. `NULL` (default) keeps `map_label`.
#' @param legend_title Legend title to use instead of the default
#'   ("Snow Water Equivalent / date / % of ... average"). HTML, so use
#'   `<br>` for a new line, e.g. `"SWE - 27NOV2026<br>% of normal"`.
#'   `NULL` (default) keeps the default title.
#' @param borders Draw the province/territory borders (NWT-AB, AB-BC, ...) on
#'   top of the map? The CARTO basemaps only show country borders.
#' @return A leaflet map (prints in the RStudio Viewer).
#' @seealso [map_swe_calendaryear()], [map_swe_remaining()], [get_era5_swe_wateryear()],
#'   [swe_percent_normal()]
#' @examples
#' \dontrun{
#' swe <- read.csv("Oct1_Apr1_max_swe.csv")
#' map_swe_wateryear(swe, current_year = 2026, map_label = "Oct 1-Apr 1",
#'                   out_dir = "maps")
#'
#' # Liard only, on a grey background
#' map_swe_wateryear(swe, current_year = 2026, map_label = "Oct 1-Apr 1",
#'                   basin_name = "Liard Basin", basemap = "esri_gray")
#' }
#' @export
map_swe_wateryear <- function(data, current_year, normal_start = 1995,
                              normal_end = current_year - 1, map_label,
                              min_normal_m = 0, window = NULL, basin = NULL,
                              basin_name = NULL, clip_to_basin = TRUE,
                              basemap = c("carto", "carto_labels", "carto_dark", "esri_topo", "esri_imagery", "esri_gray", "osm", "none"), show_basemap = TRUE,
                              basin_outline = TRUE, add_legend = TRUE,
                              add_scalebar = TRUE, bounds = NULL, bins = "standard",
                              sites = NULL, sites_keep = NULL,
                              out_dir = NULL, save_png = TRUE, save_csv = TRUE,
                              save_tif = FALSE, img_width = 1000, img_height = 830,
                              img_zoom = 3, webshot_delay = 15, title_date = NULL,
                              legend_title = NULL, borders = TRUE) {
  .map_swe(data, current_year, normal_start, normal_end, map_label,
           water_year = TRUE, min_normal_m, window, basin, basin_name, clip_to_basin,
           basemap, show_basemap, basin_outline, add_legend, add_scalebar, bounds,
           bins, sites, sites_keep, out_dir, save_png, save_csv, save_tif,
           img_width, img_height, img_zoom, webshot_delay, title_date, legend_title,
           borders)
}

#' Map SWE % of normal for a same calendar year window
#'
#' For windows inside one calendar year, like Oct 1 - Nov 15 or the April 1
#' maximum. Labels and file names use the plain year (`2026`,
#' `% of 1995-2025 average`, `map_MRB_Oct_1_Nov_15_2026.png`).
#'
#' @inheritParams map_swe_wateryear
#' @param current_year Year to map.
#' @param normal_start,normal_end Normal period.
#' @param map_label Window text for the legend, e.g. "Oct 1-Nov 15".
#' @param min_normal_m Drop cells with normal SWE below this (metres). Default
#'   5 mm, because early-season normals are often near zero.
#' @return A leaflet map.
#' @seealso [map_swe_wateryear()], [get_era5_swe_calendaryear()]
#' @export
map_swe_calendaryear <- function(data, current_year, normal_start = 1995,
                                 normal_end = current_year - 1, map_label,
                                 min_normal_m = 0.005, window = NULL, basin = NULL,
                                 basin_name = NULL, clip_to_basin = TRUE,
                                 basemap = c("carto", "carto_labels", "carto_dark", "esri_topo", "esri_imagery", "esri_gray", "osm", "none"), show_basemap = TRUE,
                                 basin_outline = TRUE, add_legend = TRUE,
                                 add_scalebar = TRUE, bounds = NULL, bins = "standard",
                                 sites = NULL, sites_keep = NULL,
                                 out_dir = NULL, save_png = TRUE, save_csv = TRUE,
                                 save_tif = FALSE, img_width = 1000, img_height = 830,
                                 img_zoom = 3, webshot_delay = 15, title_date = NULL,
                              legend_title = NULL, borders = TRUE) {
  .map_swe(data, current_year, normal_start, normal_end, map_label,
           water_year = FALSE, min_normal_m, window, basin, basin_name, clip_to_basin,
           basemap, show_basemap, basin_outline, add_legend, add_scalebar, bounds,
           bins, sites, sites_keep, out_dir, save_png, save_csv, save_tif,
           img_width, img_height, img_zoom, webshot_delay, title_date, legend_title,
           borders)
}

# ---- Snow remaining map ------------------------------------------------------

#' Map snow remaining on a date
#'
#' Maps the table from [swe_remaining()]: SWE on `target_date` as % of a
#' baseline (`"percent"`), in mm (`"swe"`), or the change from the baseline
#' (`"diff"`). Takes the same map options as [map_swe_wateryear()].
#' Saves `map_<MRB or basin>_snow_<mode>_<YYYYMMDD>.html/.png/_value.csv`.
#'
#' @inheritParams swe_remaining
#' @inheritParams map_swe_wateryear
#' @return A leaflet map.
#' @examples
#' \dontrun{
#' nc <- "snow nc files/current year/swe_wy_2025-26_to_2026-06-09.nc"
#'
#' # % of the April 1 max still on the ground on June 9
#' map_swe_remaining(nc, target_date = "2026-06-09",
#'                   baseline_dates = c("2026-04-01", "2026-04-02"))
#'
#' # SWE in mm, Liard only, with Liard and Nahanni averages
#' map_swe_remaining(nc, "2026-06-09", mode = "swe", basin_name = "Liard Basin")
#' basin_average(swe_remaining(nc, "2026-06-09", mode = "swe"),
#'               c("Liard Basin", "Nahanni Basin"), value = "value")
#' }
#' @export
map_swe_remaining <- function(target, target_date = NULL, baseline = target,
                              baseline_dates = NULL, mode = c("percent", "swe", "diff"),
                              basin = NULL, basin_name = NULL, clip_to_basin = TRUE,
                              basemap = c("carto", "carto_labels", "carto_dark", "esri_topo", "esri_imagery", "esri_gray", "osm", "none"), basin_outline = TRUE,
                              add_legend = TRUE, add_scalebar = TRUE, bounds = NULL,
                              out_dir = NULL, save_png = TRUE, save_csv = TRUE,
                              save_tif = FALSE, img_width = 1000, img_height = 830,
                              img_zoom = 3, webshot_delay = 15,
                              lat_min = 51, lat_max = 80, long_min = -140,
                              long_max = -105, interval = 0.1) {
  mode <- match.arg(mode)
  b <- .resolve_basin(basin, basin_name)
  rem <- swe_remaining(target, target_date, baseline, baseline_dates, mode,
                       lat_min, lat_max, long_min, long_max, interval)
  td <- attr(rem, "target_date")
  bd <- attr(rem, "baseline_dates")
  rem <- .clip_grid(rem, b, clip_to_basin)
  message("Points on the map: ", nrow(rem))
  print(summary(rem$value))

  bd_txt <- if (is.null(bd)) "" else if (length(unique(bd)) == 1) format(bd[1]) else
    paste(format(min(bd)), "to", format(max(bd)))
  title <- switch(mode,
    percent = paste0("Snow Remaining<br>", td, "<br>% of max SWE ", bd_txt),
    swe     = paste0("SWE (mm)<br>", td),
    diff    = paste0("SWE change (mm)<br>", td, " &minus; ", bd_txt))

  if (!is.null(basin_name)) {
    avg <- basin_average(rem, b$sf, "value")
    message(sprintf("%s average (%s): %.1f (area-weighted %.1f)", basin_name, mode,
                    avg$mean, avg$mean_areawt))
  }

  map <- .grid_map(rem, mode, title, b, basin_outline, basemap, add_legend,
                   add_scalebar, bounds, sites = NULL, sites_bins = NULL)

  if (!is.null(out_dir)) {
    tag <- paste0("map_", b$tag, "_snow_", mode, "_", format(td, "%Y%m%d"))
    .save_map(map, out_dir, tag, save_png, img_width, img_height, img_zoom, webshot_delay)
    .save_table(rem, out_dir, tag, "value", save_csv, save_tif)
  }
  map
}

# ---- Inset -------------------------------------------------------------------

#' Locator map of one sub-basin
#'
#' The NWT border with the chosen basin outlined, for the inset on a
#' single-basin map. Saves `map_inset_<basin>.html/.png` when `out_dir` is set.
#'
#' @param basin_name Basin name (see [nwt_basin()]).
#' @param file_tag Extra text for the file name, e.g. the year.
#' @inheritParams map_swe_wateryear
#' @return A leaflet map.
#' @export
map_basin_inset <- function(basin_name, basemap = c("carto", "carto_labels", "carto_dark", "esri_topo", "esri_imagery", "esri_gray", "osm", "none"), out_dir = NULL,
                            file_tag = NULL, save_png = TRUE, img_width = 900,
                            img_height = 700, img_zoom = 3, webshot_delay = 15) {
  nwt <- nwt_basin("NWT Border")
  basin <- nwt_basin(basin_name)
  bb <- sf::st_bbox(c(sf::st_geometry(nwt), sf::st_geometry(basin)))
  map <- leaflet::leaflet(options = leaflet::leafletOptions(zoomControl = FALSE)) %>%
    .add_basemap(basemap) %>%
    leaflet::addPolygons(data = nwt, color = "black", weight = 1, opacity = 1, fillOpacity = 0) %>%
    leaflet::addPolygons(data = basin, color = "grey", weight = 1, fillOpacity = 0.3) %>%
    leaflet::fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
  if (!is.null(out_dir)) {
    tag <- paste0("map_inset_", gsub("[^A-Za-z0-9]+", "_", basin_name),
                  if (!is.null(file_tag)) paste0("_", file_tag))
    .save_map(map, out_dir, tag, save_png, img_width, img_height, img_zoom, webshot_delay)
  }
  map
}
