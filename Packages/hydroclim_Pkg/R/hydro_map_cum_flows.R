#Hydro map cumulative flows
#
# Was a stand-alone script that sourced
#   C:/Users/<user>.CORP/Documents/R_Scripts/Functions/Workflows/nwtclimate_functions.R
# Now a package function; the old top-level settings are arguments with the
# same defaults.

#' Map trends in cumulative summer flows
#'
#' For each station, sums daily flows over `months` for every year, drops
#' years with more than `max_missing_days` missing days, then (for stations
#' with more than 21 years) runs a Mann-Kendall test and Sen's slope, and maps
#' the slopes with leaflet. Requires the suggested packages `Kendall`,
#' `trend`, `sf`, `sp` and `leaflet`.
#'
#' @param stations Character vector of WSC station numbers.
#' @param Mack_basin Logical. Clip to the Mackenzie River Basin?
#' @param NWT_border Logical. Clip to the NWT border?
#' @param start_date,end_date Period of flow data used.
#' @param months Months summed each year (default May-July).
#' @param max_missing_days Years with more missing days are set to NA.
#' @param mack_shapefile,nwt_shapefile Shapefiles used for clipping.
#' @param basemap Background map: one of [basemap_options()] (default
#'   `"carto"`, CARTO light without labels, using `CARTO_API_KEY` if set).
#'   The layer switcher still offers OpenStreetMap and Esri imagery.
#' @return A leaflet map. The trend table is attached as attribute
#'   `"trend_results"`.
#' @export
hydro_map_cum_flows <- function(
    stations = c("10LC003", #Rengleng River
                 "10JA002", #Camsell River
                 "10KB001", #Carcajou River
                 "10LB004", #Loon River
                 "10MC002", #Peel River
                 "07SB002", #YK River at Prosperous
                 "07SB010", #Cameron River
                 "07SA002", #Snare below ghost
                 "07QC007", #Tazin river
                 "07QC005", #Abitau River
                 "07QC006", #Tazin River
                 "07OB001", #Hay River
                 #"07NB001", #Slave River
                 "07QD007", #Taltson River below dam
                 "10LA002", #Arctic Red River
                 "07UC001", #Kakisa River
                 "10ED002", #Liard River
                 "07TA001", #La Martre River
                 "10FA002", #Trout River
                 "10GA001", #Root River
                 "10HB005", #Redstone River
                 "10KC001"), #Mountain River
    Mack_basin = T,
    NWT_border = F,
    start_date = "1995-01-01",
    end_date = "2024-08-01",
    months = 5:7,
    max_missing_days = 10,
    mack_shapefile = paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/Shapefiles/MackenzieRiverBasin_FDA.shp"),
    nwt_shapefile = paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), ".corp",
                           "/Documents/Shapefiles/NWT_Boundary/NWT_ENR_BND_FND.shp"),
    basemap = basemap_options()
)
{

# (old script header, kept for reference)
# user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), ".CORP", "/Documents/")
# wf_path <- paste0(user, "R_Scripts/Functions/Workflows/")
# source(paste0(wf_path, "nwtclimate_functions.R"))  # no longer needed: library(hydroclim)

trend_results <- data.frame(
  Station = character(),
  Latitude = numeric(),
  Longitude = numeric(),
  Tau = numeric(),
  P_value = numeric(),
  Sen_slope = numeric()
)

# loop for all hydrometric stations listed above
for (i in stations){

  # 1. download daily flow data for all stations
df <- hydro_calc_daily(station_number = i, # was `station = i` (partial match)
                       parameter = "flow",
                       water_year_start = 1,
                       start_date = start_date,
                       end_date = end_date)

# Filter to flows during summer months (May - July)
df <- df %>%
  dplyr::filter(Month %in% months) %>% # was: Month > 4 (May), Month < 8 (August)
  dplyr::group_by(CalendarYear) %>%
  dplyr::mutate(Count = ifelse(is.na(Value), 1, 0))


df <- df %>%
  dplyr::group_by(CalendarYear) %>%
  dplyr::summarise(cum_value = sum(Value, na.rm=T),
                missing_days = sum(Count, na.rm=T))

df$cum_value <- ifelse(df$missing_days > max_missing_days, NA, df$cum_value)

meta <- tidyhydat::hy_stations(station_number = i)

# If station has more than 21 valid years

if(length(!is.na(df$cum_value))>21){
  # Mann-Kendall trend test
  test_mk <- Kendall::MannKendall(df$cum_value)
  # Sen's slope (magnitude of trend)
  sen_slope <- trend::sens.slope(na.omit(df$cum_value))

# Save results
  trend_results <- trend_results %>%
    dplyr::add_row(
      Station = i,
      Longitude = meta$LONGITUDE,
      Latitude = meta$LATITUDE,
      Tau = test_mk$tau,
      P_value = test_mk$sl,
      Sen_slope = sen_slope$estimates
    )

}

}

#Bring in shapefiles
proj <- '+proj=longlat +datum=WGS84'

# Convert trend results to spatial data (an sf object)
trend_sf <- sf::st_as_sf(trend_results, coords = c("Longitude", "Latitude"), crs = proj)

if(Mack_basin == T) {
  Mack <- sf::st_read(mack_shapefile,
                      layer = tools::file_path_sans_ext(basename(mack_shapefile)))
  Mack <- sf::st_transform(Mack, sp::CRS(proj)) # Change the projection
  Mack <- sf::st_zm(Mack)
  trend_sf <- sf::st_intersection(trend_sf, Mack)
}

if(NWT_border == T) {
  NWT <- sf::st_read(nwt_shapefile,
                     layer = tools::file_path_sans_ext(basename(nwt_shapefile)))
  NWT <- sf::st_transform(NWT, sp::CRS(proj)) # Change the projection
  NWT <- sf::st_zm(NWT)
  trend_sf <- sf::st_intersection(trend_sf, NWT)
}

# Ensure the sf object is not empty
if (nrow(trend_sf) == 0) stop("No data to plot after clipping.")

# Create a column for opacity (add trend categories for visualization)
trend_sf <- trend_sf %>%
  dplyr::mutate(
    opacity = ifelse(P_value < 0.05, 1, 0.5),
    #create a column for units (mm -> mm/decade)
    m3_per_year = Sen_slope,
    Bin = cut(
      m3_per_year,
      breaks = c(-5000, -100, -50, -25, -10, 0, 10, 25, 50, 100, 5000),
      labels = c("<(-100)", "(-100) - (-50)", "(-50) - (-25)", "(-25) - (-10)",
                 "(-10) - 0", "0 - 10", "10 - 25", "25 - 50", "50 - 100", ">100"),
      include.lowest = TRUE
    )
  )

#filter trend results with weird p values (few data points over lakes)
#trend_sf <- trend_sf[trend_sf$P_value != 1, ]

#filter significant results only
# if (significantonly == T){
#   trend_sf <- trend_sf[trend_sf$P_value < 0.05, ]
# }

PerCol <- leaflet::colorFactor(palette = "RdYlBu", trend_sf$Bin)

# Plot interactive map with leaflet
# Chosen basemap first (shown by default), then two alternatives in the layer switcher
map <- leaflet::leaflet() %>%
  add_basemap(basemap[1], group = basemap[1], borders = FALSE) %>%
  add_basemap("osm", group = "Open Street Map", borders = FALSE) %>%
  add_basemap("esri_imagery", group = "ESRI Aerial", borders = FALSE) %>%
  add_borders() %>% # province/territory borders, shown on every basemap
  leaflet::addLayersControl(
    baseGroups = c(basemap[1], "Open Street Map", "ESRI Aerial"),
    options = leaflet::layersControlOptions(collapsed = T))

# mark each station appear as a colored circle
map <- map %>%
  leaflet::addCircleMarkers(data = trend_sf,
                            fillColor = ~PerCol(Bin),
                            fillOpacity = ifelse(trend_sf$P_value<0.05, 1, 1),
                            weight = ifelse(trend_sf$P_value<0.05, 3, 0),
                            radius = 10,
                            color = "black",
                            opacity = 1,
                            popup =~ paste0("Site name: ", Station, "<br>",
                                            "Magnitude of change: ", round(Sen_slope, 2), " m3/year", "<br>",
                                            "p value: ", P_value)) %>%
  leaflet::addLegend(
    position = "bottomleft",
    pal = PerCol,
    values = trend_sf$Bin,
    title = paste0("Change in Flows", "<br>",
                   "(m3/year)")
  ) %>%
  leaflet::addMiniMap(
    tiles = leaflet::providers$CartoDB.PositronNoLabels,
    position = "topright", width = 100, height = 100,
    toggleDisplay = F, zoomLevelOffset = -4
  ) %>%
  leaflet::addScaleBar(position = "bottomright")

map

attr(map, "trend_results") <- trend_results
map

}

# Example (must not run at top level inside a package):
# hydro_map_cum_flows()
