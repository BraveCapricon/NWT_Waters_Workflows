

# Creating a Leaflet Map with shapefiles and gauge locations

# Call on libraries
# (packages must not call library(); functions below use leaflet::, sf::,
#  htmlwidgets:: explicitly - these are Suggested packages)
# library(leaflet)
# library(sf)
# library(raster)
# library(htmlwidgets)

#' Map the drainage basin of a hydrometric station
#'
#' Requires the suggested packages `leaflet`, `sf`, `sp`, `stringr`,
#' `viridis`, `htmlwidgets` and `webshot` (+ PhantomJS to save a PNG), and
#' the WSC basin shapefiles in `Documents/Shapefiles/`.
#'
#' @param station Character. WSC station number.
#' @param zoom Zoom used for the PNG snapshot.
#' @param Mack_basin Logical. Draw the Mackenzie River Basin outline?
#' @param NWT_border Logical. Draw the NWT border?
#' @param user Unused (kept for compatibility).
#' @param save Logical. Save HTML + PNG to `save_path`?
#' @param save_path Folder to save to (default: `save_path` variable if it
#'   exists, otherwise the working directory).
#' @param phantomjs_path Folder containing PhantomJS (for webshot).
#' @return A leaflet map.
#' @export
hydro_map_basin <- function(
    station = "07SB002",
    zoom = 2,
    Mack_basin = T,
    NWT_border = T,
    user = "jad_saade",
    save = T,
    save_path = if (exists("save_path", envir = globalenv())) get("save_path", envir = globalenv()) else getwd(),
    phantomjs_path = "C:/Users/jad_saade/Documents/Modelling/Phantomjs/phantomjs/bin"
      )

{

proj <- '+proj=longlat +datum=WGS84'

# Create a list of shapefile for the basin of interest

user_path <- paste0("C:/Users/",
                    tolower(Sys.getenv("USERNAME")),
                    #".CORP",
                    "/Documents/Shapefiles/")

basin <- sf::st_read(paste0(user_path,
                            stringr::str_sub(station, 1,2),
                            "/",
                            station,
                            "/",
                            station,
                            "_DrainageBasin_BassinDeDrainage.shp"),
                     layer = paste0(station,
                                    "_DrainageBasin_BassinDeDrainage"))
basin <- sf::st_transform(basin, sp::CRS(proj)) # Change the projection
basin <- sf::st_zm(basin)# Remove the z coordinate information to make Leaflet happy

# Read in a proper Mackenzie River shapefile (if desired)
if(Mack_basin == T) {
  Mack <- sf::st_read("C:/Users/jad_saade/Documents/Shapefiles/MackenzieRiverBasin_FDA.shp",
                      layer = "MackenzieRiverBasin_FDA")
  Mack <- sf::st_transform(Mack, sp::CRS(proj))
  Mack <- sf::st_zm(Mack)
}

if(NWT_border == T) {
  NWT <- sf::st_read(paste0("C:/Users/",
                            tolower(Sys.getenv("USERNAME")),
                            #".CORP",
                            "/Documents/Shapefiles/NWT_Boundary/NWT_ENR_BND_FND.shp"),
                            layer = "NWT_ENR_BND_FND")
  NWT <- sf::st_transform(NWT, sp::CRS(proj))
  NWT <- sf::st_zm(NWT)
  # ZM is just a cleanup to strip away any 3D info from the shapefile to only show 2D data (==> make leaflet friendly)
  # ZM meaning: Z: Refers to Altitude/Elevation (height). M: Refers to Measurement (extra metadata like timestamps or GPS error margins).
}

factpal <- leaflet::colorFactor(viridis::viridis(length(station)), basin$Station)

# Create map

map <- leaflet::leaflet() %>%
  leaflet::addProviderTiles(leaflet::providers$OpenStreetMap.Mapnik, group = "Open Street Map") %>%
  leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery, group = "ESRI Aerial") %>%
  leaflet::addProviderTiles(leaflet::providers$CartoDB.PositronNoLabels, group = "CartoDB")  #%>%
  # leaflet::addLayersControl(
  #   baseGroups = c("CartoDB", "Open Street Map", "ESRI Aerial"),
  #   options = leaflet::layersControlOptions(collapsed = T))

map <- map %>%
  leaflet::addPolygons(data = basin, color = "darkgrey", weight = 2, opacity = 0.5, fillOpacity = 0.2, group = "Basin") %>% #ER: I changed ~factpal(station) to "darkgrey" for the color argument here
  leaflet::addScaleBar()

if(NWT_border == T) {
  map <- map %>%
    leaflet::addPolygons(data = NWT, color = "black", weight = 1, opacity = 0.7, fillOpacity = 0, group = "NWT Border")
}

if(Mack_basin == T) {
  map <- map %>%
    leaflet::addPolygons(data = Mack, color = "grey", weight = 2, opacity = 0.5, fillOpacity = 0.2, group = "NWT Border")
}

if(save == T){
  # FIX: prepend PhantomJS to PATH instead of replacing the whole PATH
  # (was: Sys.setenv(PATH = "C:/.../Phantomjs/phantomjs/bin"))
  Sys.setenv(PATH = paste(phantomjs_path, Sys.getenv("PATH"), sep = .Platform$path.sep))
  htmlwidgets::saveWidget(map, file = paste0(save_path, "/map.html"), selfcontained = TRUE)
  webshot::webshot(paste0(save_path, "/map.html"),
                   paste0(save_path, "/map_", station, ".png"),
                   delay = 5, vwidth = 800, vheight = 600, zoom = zoom)
}

map

}


# Example ----
# hydro_map_basin(
#   station = c("10ED001"),
#   zoom = 2,
#   Mack_basin = F,
#   NWT_border = F,
#   save = T
# )



