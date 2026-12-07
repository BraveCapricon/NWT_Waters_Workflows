# Basemaps shared by the leaflet map functions (hydro_map_basin(),
# hydro_map_cum_flows(), the climate station map in 2_Bulletin_Climate.R).
# snow.nwt has its own copy of the same choices (snow.nwt does not depend on
# hydroclim) - keep the two lists the same.

#' Basemap choices for the leaflet maps
#'
#' Names accepted by the `basemap` argument of the map functions:
#'
#' | Name | Background |
#' |---|---|
#' | `"carto"` | CARTO light, no labels (default) |
#' | `"carto_labels"` | CARTO light, with place names |
#' | `"carto_dark"` | CARTO dark, no labels |
#' | `"esri_topo"` | Esri topographic |
#' | `"esri_imagery"` | Esri satellite imagery |
#' | `"esri_gray"` | Esri light grey canvas |
#' | `"osm"` | OpenStreetMap |
#' | `"none"` | no background |
#'
#' The CARTO basemaps use your CARTO API key when `CARTO_API_KEY` is set in
#' `.Renviron` (Documents/.Renviron; restart R after editing it). Without a
#' key they fall back to the free CARTO tiles, so maps still work on any
#' computer. Any other leaflet provider name (see `names(leaflet::providers)`)
#' also works.
#'
#' @return Character vector of the basemap names.
#' @examples
#' basemap_options()
#' @export
basemap_options <- function() {
  c("carto", "carto_labels", "carto_dark", "esri_topo", "esri_imagery",
    "esri_gray", "osm", "none")
}

#' Add a basemap to a leaflet map
#'
#' @param map A leaflet map.
#' @param basemap One of [basemap_options()] (default `"carto"`), or any
#'   leaflet provider name.
#' @param group Optional leaflet layer group name.
#' @param borders Logical. Also draw the province/territory borders
#'   ([add_borders()])? The CARTO tiles only show country borders.
#' @return The map with the basemap added.
#' @examples
#' \dontrun{
#' leaflet::leaflet() |> add_basemap("carto")
#' leaflet::leaflet() |> add_basemap("esri_imagery")
#' }
#' @export
add_basemap <- function(map, basemap = basemap_options(), group = NULL, borders = TRUE) {
  map <- .add_tiles(map, basemap, group)
  if (borders) map <- add_borders(map)
  map
}

#' Add province/territory borders to a leaflet map
#'
#' Draws the borders between provinces and territories (NWT-AB, AB-BC,
#' YT-NWT, NU-NWT, ...), which the CARTO basemaps do not show. Coastlines are
#' left out, so the lines do not sit over the basemap's own coast. Borders are
#' from Statistics Canada (via the canadianmaps package), simplified, stored in
#' the package as `extdata/province_borders.gpkg`.
#'
#' Layers are drawn in the order they are added: add the borders after your
#' data to see them on top of it.
#'
#' @param map A leaflet map.
#' @param color,weight,opacity Line colour, width (pixels) and opacity.
#' @param dash Line dash pattern, e.g. `"4,4"`; `NULL` (default) = solid.
#' @param group Optional leaflet layer group name.
#' @return The map with the borders added.
#' @export
add_borders <- function(map, color = "#666666", weight = 1.2, opacity = 0.9,
                        dash = NULL, group = NULL) {
  f <- system.file("extdata", "province_borders.gpkg", package = "hydroclim", mustWork = TRUE)
  b <- sf::st_read(f, quiet = TRUE)
  leaflet::addPolylines(map, data = b, color = color, weight = weight, opacity = opacity,
                        dashArray = dash, group = group, label = ~border)
}

.add_tiles <- function(map, basemap, group) {
  basemap <- basemap[1]
  if (is.null(basemap) || is.na(basemap) || basemap == "none") return(map)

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
         paste(basemap_options(), collapse = ", "),
         ", or a name from names(leaflet::providers).", call. = FALSE)
  }
  leaflet::addProviderTiles(map, basemap, group = group)
}
