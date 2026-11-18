# Call on libraries
# (packages must not call library(); functions below use leaflet::, sf::,
#  htmlwidgets:: explicitly - these are Suggested packages)
# library(leaflet) # for interactive web maps
# library(sf) # handles spacial vector data (points, lines, polygons)
# library(raster) # handles raster data (grids like elevation/temperature/land cover)
# library(htmlwidgets) # allows creation of interactive HTML widgets
# library(RColorBrewer) # provides a set of color palettes (color blind friendly)

#' hydro_map_basin_working
#'
#' Purpose: This function maps the basin of the particular station in leaflet,
#' optionally with communities coloured by cumulative precipitation percentile.
#' Dependency: Shapefile (.shp) of the basin should be known.
#' Exports figure.
#'
#' @inheritParams hydro_map_basin
#' @param sub_basin_delineate Logical. Draw the station's drainage basin?
#' @param communities Character vector of community names to plot.
#' @param plot_communities Logical. Plot the communities?
#' @param cum_precip Logical. Colour communities by precipitation percentile?
#' @param plot_legend Logical. Add the precipitation legend?
#' @param save_path Folder to save the HTML/PNG to.
#' @return A leaflet map.
#' @export

hydro_map_basin_working <- function(
    station = "07SB002",
    sub_basin_delineate,
    zoom = 2,
    Mack_basin = T,
    NWT_border = T,
    user = "jad_saade",
    save = T,
    communities,
    plot_communities = F,
    cum_precip,
    plot_legend,
    save_path,
    phantomjs_path = "C:/Users/jad_saade/Documents/Modelling/Phantomjs/bin"
)

{

  proj <- '+proj=longlat +datum=WGS84'

  # Create a list of shapefile for the basin of interest

  user_path <- paste0("C:/Users/",
                      tolower(Sys.getenv("USERNAME")),
                      "/Documents/Shapefiles/")    ########CHANGED THIS HERE

  ### OLD ONE
  #user_path <- paste0("C:/Users/",
  #                    tolower(Sys.getenv("USERNAME")),
  #                    ".CORP/Documents/Shapefiles/")    ########CHANGED THIS HERE

  # Example data: Cumulative percent normals (replace with your actual values)
  community_precip <- tibble::tibble(
    clean_name = c(
      "Fort St John", "Mackenzie", "Peace River", "High Level", "Athabasca",
      "Fort McMurray", "Fort Chipewyan", "Fort Smith", "Fort Liard", "Fort Nelson",
      "Watson Lake", "Hay River", "Fort Simpson", "Yellowknife",
      "Norman Wells", "Inuvik", "Fort Good Hope"
    ),
    precip_percentile = c(
      49, 74, 62, 12, 28, 25, 45, 25, 12, 15, 42, 16, 15, 16, 19, 84, 19
    )
  )

  # 1) Load and filter weather stations located in or near NWT
  mack_stations <- weathercan::stations() %>%
    dplyr::filter(prov == "NT"|prov == "BC"|prov == "AB") %>%
    dplyr::distinct(station_name, lat, lon)  # Keep only necessary columns

  stations <- mack_stations %>%
    dplyr::filter(station_name != "HAY RIVER") %>%
    dplyr::mutate(
      # Remove trailing single letters or suffix words
      clean_name = station_name %>%
        stringr::str_remove("\\s(?:[A-Z]|hydro|climate|airport|station|weather)$") %>%
        stringr::str_to_title()  # Convert to title case
    ) %>%
    dplyr::group_by(clean_name) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup()

  plot_stations <- stations %>%
    dplyr::filter(clean_name %in% communities)

  # Create a data frame for manually added communities
  manual_communities <- tibble::tibble(
    clean_name = c("Jean Marie River", "Katlodeeche First Nation", "Fort McPherson", "Watson Lake"),
    lat = c(61.5250, 60.83010, 67.4324, 60.05843),  # Replace with correct coordinates if needed
    lon = c(-120.62888, -115.76930, -134.8788, -128.72217)
  )

  # Add manual communities if they are in the community_names argument
  manual_communities <- manual_communities %>%
    dplyr::filter(clean_name %in% communities)

  # Combine the automatic and manual community data
  plot_stations <- dplyr::bind_rows(plot_stations, manual_communities)

  plot_stations <- plot_stations %>%
    dplyr::left_join(community_precip, by = 'clean_name')

  if(sub_basin_delineate == T){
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
  }

  # Read in a proper Mackenzie River shapefile (if desired)
  if(Mack_basin == T) {
    Mack <- sf::st_read("C:/Users/jad_saade/Documents/Shapefiles/MackenzieRiverBasin_FDA.shp", # changed from jad_saade.CORP to jad_saade
                        layer = "MackenzieRiverBasin_FDA")
    Mack <- sf::st_transform(Mack, sp::CRS(proj))
    Mack <- sf::st_zm(Mack)
  }

  if(NWT_border == T) {
    NWT <- sf::st_read(paste0("C:/Users/",
                              tolower(Sys.getenv("USERNAME")),".CORP",
                              "/Documents/Shapefiles/NWT_Boundary/NWT_ENR_BND_FND.shp"),
                       layer = "NWT_ENR_BND_FND")
    NWT <- sf::st_transform(NWT, sp::CRS(proj))
    NWT <- sf::st_zm(NWT)
  }

  if(sub_basin_delineate == T){
  factpal <- leaflet::colorFactor(viridis::viridis(length(station)), basin$Station)
  }

  if(cum_precip == T){
    legend_numbers <-  c(0, 10, 25, 40, 55, 70, 85, 100)
    legend_labels <-  c("< 10", "10 - 24", "25 - 39", "40 - 54", "55 - 69",
                        "70 - 84", "85 - 100")

    plot_stations$bin <- cut(plot_stations$precip_percentile,
                  legend_numbers,
                  include.lowest = T,
                  labels = legend_labels)

    custom_palette <- grDevices::colorRampPalette(c("red", "yellow", "white", "lightblue", "darkblue"))

    bin_colours <- leaflet::colorNumeric(
      palette = custom_palette(100),
      domain = c(0, 100),  # Range from 0% to 100%
      na.color = "gray"
    )
  }

  # Create map

  map <- leaflet::leaflet() %>%
    leaflet::addProviderTiles(leaflet::providers$OpenStreetMap.Mapnik, group = "Open Street Map") %>%
    leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery, group = "ESRI Aerial") %>%
    leaflet::addProviderTiles(leaflet::providers$CartoDB.PositronNoLabels, group = "CartoDB")  %>%
    leaflet::addLayersControl(
    baseGroups = c("CartoDB", "Open Street Map", "ESRI Aerial"),
    options = leaflet::layersControlOptions(collapsed = T))

  if(sub_basin_delineate == T){
  map <- map %>%
    leaflet::addPolygons(data = basin, color = "darkgrey", weight = 2, opacity = 0.5, fillOpacity = 0.2, group = "Basin") %>% #ER: I changed ~factpal(station) to "darkgrey" for the color argument here
    leaflet::addScaleBar()
  }

  if(NWT_border == T) {
    map <- map %>%
      leaflet::addPolygons(data = NWT, color = "black", weight = 1, opacity = 0.7, fillOpacity = 0, group = "NWT Border")
  }

  if(Mack_basin == T) {
    map <- map %>%
      leaflet::addPolygons(data = Mack, color = "grey", weight = 2, opacity = 0.5, fillOpacity = 0.2, group = "NWT Border")
  }

  if(plot_communities == T & cum_precip == F){
    map <- map %>%
      leaflet::addCircleMarkers(
        data = plot_stations,
        ~lon, ~lat,
        radius = 5,
        color = "blue",
        fillColor = "blue",
        fillOpacity = 1,
        opacity = 1,
        popup = ~clean_name,
        group = "NWT Communities")
  }

  if(plot_communities == T & cum_precip == T){
    map <- map %>%
      leaflet::addCircleMarkers(
        data = plot_stations,
        ~lon, ~lat,
        radius = 8,
        weight = 1,
        color = "black",  # Apply the color palette
        fillColor = ~bin_colours(plot_stations$precip_percentile),
        fillOpacity = 0.6,
        opacity = 1,
        popup = ~paste0(clean_name, ": ", precip_percentile, "th percentile"),
        group = "NWT Communities"
      )
    if (plot_legend == T){
    map <- map %>%
      leaflet::addLegend(
        position = "bottomright",
        pal = bin_colours,
        values = c(0, 25, 50, 75, 100),  # Custom legend breaks
        title = "Cumulative Precipitation (%)",
        labFormat = leaflet::labelFormat(suffix = "%"),
        opacity = 1
      )
    }

  }

  map <- map %>%
    leaflet::addScaleBar(position = "bottomright")

  if(save == T){
    # FIX: prepend PhantomJS to PATH instead of replacing the whole PATH
    Sys.setenv(PATH = paste(phantomjs_path, Sys.getenv("PATH"), sep = .Platform$path.sep))
    htmlwidgets::saveWidget(map, file = paste0(save_path, "/map.html"), selfcontained = TRUE)
    webshot::webshot(paste0(save_path, "/map.html"),
                     paste0(save_path, "/map_", station, ".png"),
                     delay = 5, vwidth = 800, vheight = 600, zoom = zoom)
  }

  map

}


# Example ---- (must not run at top level inside a package)

# hydro_map_basin_working(
#   station = c("07OB001"),
#   zoom = 4,
#   Mack_basin = F,
#   NWT_border = F,
#   save = T,
#   sub_basin_delineate = T,
#   communities = c(  #"Mackenzie",
#                     #"Peace River",
#                     # "Fort St John",
#                      "High Level",
#                     # "Fort Chipewyan",
#                     # "Fort Smith",
#                      "Hay River"
#                     # "Yellowknife",
#                     #"Fort Simpson",
#                     # "Norman Wells",
#                     # "Inuvik",
#                     #"Fort Liard",
#                     #"Fort Nelson",
#                     #"Watson Lake"
#                     # "Athabasca",
#                     # "Fort McMurray",
#                     #"Fort Good Hope"
#                     ),
#   plot_communities = F,
#   cum_precip = F,
#   #plot_legend = F,
#   save_path = "C:/Users/jad_saade/Documents/NT_Hydrology/Figures"
# )

# # Creating a Leaflet Map with shapefiles and gauge locations

# #The following communities are useful for certain maps:

# Communities <- c(
#   "Mackenzie",
#   "Peace River",
#   "Fort St John",
#   "High Level",
#   "Fort Chipewyan",
#   "Fort Smith",
#   "Hay River",
#   "Yellowknife",
#   "Fort Simpson",
#   "Norman Wells",
#   "Inuvik",
#   "Fort Liard",
#   "Fort Nelson",
#   "Watson Lake",
#   "Athabasca",
#   "Fort McMurray",
#   "Fort Good Hope"
# )

