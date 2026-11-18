
# 1. Start execution timer
cat("Starting bulletin assembly...\n")
start_time <- Sys.time()

# 1. SETUP ----
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")),"/Documents/")

## 1.1 Set base directory -----
# Define reporting date as today's date
path <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/")
report_date <- Sys.Date() # lubridate::day(Sys.Date())
save_path <- paste0(path, report_date)
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
setwd(save_path)
#getwd()

# 2 Source hydroclim functions and Update Climate ----
wf_path <- paste0(user, "R_Scripts/Functions/Workflows/")

# 1) nwtclimate_functions has functions in hydroclim package # takes< 1 min
## Load climate/hydro utility functions and update the climate data
source(paste0(wf_path, "nwtclimate_functions.R")) # calls all the hydroclim functions
#download_hydat() # use when hydat version needs updating

# 2) update_climate has functions in nwtclimate package (takes ~10-15 min)
source(paste0(wf_path, "update_climate.R")) # updates data for 138 climate stations in 46 locations

# 3. HYDRO Plots  ----------------------

## 3.1) Define list of hydrometric Sites (~28 Sites total) ---------------

# listed moving Downstream (better operational sense)

Hydro_sites <- c(
  # (4) Slave River
  "07KC001", # PEACE RIVER AT PEACE POINT [AB]               (Level and Flow)
  "07DA001", # ATHABASCA RIVER BELOW FORT MCMURRAY  [AB]     (Level and Flow) 
  "07DD001", # ATHABASCA RIVER NEAR OLD FORT [AB]            (Level only)
  "07NB001", # SLAVE RIVER AT FITZGERALD                     (Level and Flow)
  # (3) Hay River
  "07OB008", # Hay River near Alberta-NWT Boundary           (Level and Flow)
  "07OB001", # HAY RIVER NEAR HAY RIVER                      (Level and Flow)
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER                 (Level only)
  # (3) Taltson River
  "07QC002", # TAZIN LAKE NEAR OUTLET                        (Level only)
  "07QC007", # TAZIN RIVER NEAR THE MOUTH                    (Level and Flow)
  "07QD007", # TALTSON RIVER BELOW HYDRO DAM                 (Level and Flow)
  # (4) Smaller Rivers Feeding into GSL (eventually into Mack)
  "07RD001", # LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE    (Level and Flow)
  "07SA002", # SNARE RIVER BELOW GHOST RIVER                 (Level and Flow)
  "07SC004", # HOARFROST RIVER NEAR THE MOUTH                (Level only)
  "07TA001", # LA MATRE RIVER BELOW OUTLET OF LAC LA MARTRE  (Level and Flow)
  # (5) Yellowknife Area
  "07SB010", # CAMERON RIVER BELOW REID LAKE                 (Level and Flow)
  "07SB017", # PRELUDE LAKE NEAR YELLOWKNIFE                 (Level Only)
  "07SB014", # PROSPEROUS LAKE NEAR MCKEEKAN BAY             (Level only)
  "07SB002", # YELLOWKNIFE RIVER AT OUTLET OF PROSPEROUS LAKE(Level only)
  "07SB001", # GREAT SLAVE LAKE AT YELLOWKNIFE BAY           (Level and Flow)
  # (3) Liard River
  "10EB001", # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS      (Level and Flow)
  "10ED001", # LIARD RIVER AT FORT LIARD                     (Level and Flow)
  "10ED002", # LIARD RIVER NEAR THE MOUTH                    (Level and Flow)
  # (5) Mack tributaries in Dehcho
  "10GA001", # ROOT RIVER NEAR THE MOUTH                     (Level and Flow)
  "10HA004", # KEELE RIVER ABOVE TWITYA RIVER                (Level and Flow)
  "10HB005", # REDSTONE RIVER 63KM ABOVE THE MOUTH           (Level and Flow)
  "10KB001", # CARCAJOU RIVER BELOW IMPERIAL RIVER           (Level and Flow)
  "10KC001", # MOUNTAIN RIVER BELOW CAMBRIAN CREEK           (Level and Flow)
  # (4) Great Bear
  "10JA002", # CAMSELL RIVER AT OUTLET OF CLUT LAKE          (Level and Flow)
  "10JD002", # WHITEFISH RIVER NEAR THE MOUTH                (Level and Flow)
  "10JE002", # GREAT BEAR LAKE AT HORNBY BAY                 (Level Only)
  "10JC003", # GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE (Level and Flow) 
  # (9) Mack Stem and Peel and Arctic Red and Delta
  "10FB006", # MACKENZIE RIVER AT STRONG POINT               (Level and Flow)
  "10GC001", # MACKENZIE RIVER AT FORT SIMPSON               (Level and Flow)
  "10KA001", # MACKENZIE RIVER AT NORMAN WELLS               (Level and Flow)
  "10LD001", # MACKENZIE RIVER AT FORT GOOD HOPE             (Level Only)
  "10LA002", # ARCTIC RED RIVER NEAR THE MOUTH               (Level and Flow)
  "10LC014", # MACKENZIE RIVER AT ARCTIC RED RIVER           (Level and Flow)
  "10MC002", # PEEL RIVER ABOVE FORT MCPHERSON               (Level and Flow)
  "10LC002", # MACKENZIE RIVER (EAST CHANNEL) AT INUVIK      (Level and Flow)
  "10MC003", # MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK  (Level and Flow)
  # (4) Other Rivers not feeding into Mack
  "06KB003", # DUBAWNT RIVER ABOVE DUBAWNT LAKE              (Level and Flow)
  "10PA001", # COPPERMINE RIVER BELOW DESTEFFANY LAKE        (Level and Flow)
  "10PA002", # YAMBA RIVER BELOW DARING LAKE                 (Level and Flow)
  "10PB003"  # POINT LAKE NEAR THE OUTLET                    (Level only)
)

Hydro_sites_IDs_Names <- c(
  # (4) Slave River
  "07KC001_PEACE RIVER AT PEACE POINT [AB]",
  "07DA001_ATHABASCA RIVER BELOW FORT MCMURRAY [AB]",
  "07DD001_ATHABASCA RIVER NEAR OLD FORT [AB]",
  "07NB001_SLAVE RIVER AT FITZGERALD",
  # (3) Hay River
  "07OB008_HAY RIVER NEAR ALBERTA_NWT BOUNDARY",
  "07OB001_HAY RIVER NEAR HAY RIVER",
  "07OB002_GREAT SLAVE LAKE AT HAY RIVER",
  # (3) Taltson River
  "07QC002_TAZIN LAKE NEAR OUTLET",
  "07QC007_TAZIN RIVER NEAR THE MOUTH",
  "07QD007_TALTSON RIVER BELOW HYDRO DAM",
  # (4) Smaller Rivers Feeding into GSL (eventually into Mack)
  "07RD001_LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE",
  "07SA002_SNARE RIVER BELOW GHOST RIVER",
  "07SC004_HOARFROST RIVER NEAR THE MOUTH",
  "07TA001_LA MATRE RIVER BELOW OUTLET OF LAC LA MARTRE",
  # (5) Yellowknife Area
  "07SB010_CAMERON RIVER BELOW REID LAKE",
  "07SB017_PRELUDE LAKE NEAR YELLOWKNIFE",# Cameron River feeds in Prelude then in Prosperous then YK river then GSL
  "07SB014_PROSPEROUS LAKE NEAR MCKEEKAN BAY", # YK River feeds into Prosperous (Cameron and YK Rivers feeding Prosperous)
  "07SB002_YELLOWKNIFE RIVER AT OUTLET OF PROSPEROUS LAKE",
  "07SB001_GREAT SLAVE LAKE AT YELLOWKNIFE BAY",
  # (3) Liard River
  "10EB001_SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS",
  "10ED001_LIARD RIVER AT FORT LIARD",
  "10ED002_LIARD RIVER NEAR THE MOUTH",
  # (5) Mack tributaries in Dehcho
  "10GA001_ROOT RIVER NEAR THE MOUTH",
  "10HA004_KEELE RIVER ABOVE TWITYA RIVER",
  "10HB005_REDSTONE RIVER 63KM ABOVE THE MOUTH",
  "10KB001_CARCAJOU RIVER BELOW IMPERIAL RIVER",
  "10KC001_MOUNTAIN RIVER BELOW CAMBRIAN CREEK",
  # (4) Great Bear
  "10JA002_CAMSELL RIVER AT OUTLET OF CLUT LAKE", # tributary of GBL
  "10JD002_WHITEFISH RIVER NEAR THE MOUTH",
  "10JE002_GREAT BEAR LAKE AT HORNBY BAY",
  "10JC003_GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE",
  # (9) Mack Stem and Peel and Arctic Red and Mack Delta
  "10FB006_MACKENZIE RIVER AT STRONG POINT",
  "10GC001_MACKENZIE RIVER AT FORT SIMPSON",
  "10KA001_MACKENZIE RIVER AT NORMAN WELLS",
  "10LD001_MACKENZIE RIVER AT FORT GOOD HOPE",
  "10LA002_ARCTIC RED RIVER NEAR THE MOUTH",
  "10LC014_MACKENZIE RIVER AT ARCTIC RED RIVER",
  "10MC002_PEEL RIVER ABOVE FORT MCPHERSON",
  "10LC002_MACKENZIE RIVER (EAST CHANNEL) AT INUVIK",
  "10MC003_MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK",
  # (4) Other River not feeding into Mack
  "06KB003_DUBAWNT RIVER ABOVE DUBAWNT LAKE",
  "10PA001_COPPERMINE RIVER BELOW DESTEFFANY LAKE",
  "10PA002_YAMBA RIVER BELOW DARING LAKE",
  "10PB003_POINT LAKE NEAR THE OUTLET"
)

## 3.2) Post-Bennet Dam Sites ----
# stations after Peace River into Lake Athabasca and then Slave river/lake

Post_Bennett <- c(
  "07KC001", # PEACE RIVER AT PEACE POINT [AB]
  "07NB001", # SLAVE RIVER AT FITZGERALD
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER
  "07SB001"  # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
)

## 3.3) Generate Hydrographs for All Sites for (1) Flow and (2) Level ---------

for(i in Hydro_sites) { # runtime ~10-15 min; should get 2x the number of stations in Hydro_sites (if they all have flow and level data)
  tryCatch({ # use "tryCatch" so the script does not crash if there is 1 error somewhere, the code will skip it and continue to work
    
    site_name <- Hydro_sites_IDs_Names[match(i,Hydro_sites)]
    
    # Daily level plots
    hydro_plot_dayofyear(
      station_number = i,
      parameter = "Level",
      select_year = c(2025, 2026),
      line_colours = c("dodgerblue",
                       "blue4"),
      save = T,
      file_name = paste0(site_name, "_Level")
    )
    
    # Daily level plots - Post-Bennet version if applicable
    if(i %in% Post_Bennett) {
      hydro_plot_dayofyear(
        station_number = i,
        parameter = "Level",
        select_year = c(2025, 2026),
        line_colours = c("dodgerblue",
                         "blue4"),
        after_bennett = T,
        save = T,
        file_name = paste0(site_name, "_Level")
      )
    }
    
    # Daily flow plot
    hydro_plot_dayofyear(
      station_number = i,
      parameter = "flow",
      select_year = c(2025, 2026),
      line_colours = c("dodgerblue",
                       "blue4"),
      save = T,
      file_name = paste0(site_name, "_Flow")
    )
    
    # Daily flow plot - Post-Bennett version if applicable
    if(i %in% Post_Bennett) {
      hydro_plot_dayofyear(
        station_number = i,
        parameter = "Flow",
        select_year = c(2025, 2026),
        line_colours = c("dodgerblue",
                         "blue4"),
        after_bennett = T,
        save = T,
        file_name = paste0(site_name, "_Flow")
      )
    }
    # (using tryCatch) for errors, instead of crashing the whole script, it catches the error, sends it to this error function
    # and prints a message like "Error: object 'x' not found"
    # or prints a message like "Error: Invalid date format. start_date need to be in either YYYY-MM-DD or YYYY-MM-DD HH:MM:SS formats"
    # Directly prints the station name, ID, and error on a single line
  }, error=function(e){cat("ERROR [ Station:", site_name, "| ID:", i, "] :", conditionMessage(e), "\n")})
  
  #}, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
}

#07SA002 - Snare
#07SB002- Yellowknife
#07SB015

# ## 🔹3.3.a) EXAMPLE Hydro PLOT ------
hydro_plot_dayofyear(station_number = "07KC005",
                     parameter = "flow",
                     after_bennett = F,
                     historic_max = 2024,
                     select_year = c(2025, 2026),
                     #select_year = c(2007, 2011, 2015),
                     # start_month = 10,
                     # start_day = 25,
                     # end_month =11,
                     # end_day = 24,
                     line_colours = c(
                        #"brown",
                        #"purple",
                        #"green",
                        #"red",
                       "dodgerblue",
                       "blue4"),
                    save = F,
                    file_name = paste0(
                      # "08MF005_FRASER RIVER AT HOPE [BC]"
                      #"01AK003_SAINT JOHN RIVER AT FREDRICTON [NF]"
                      # "05OC001_RED RIVER AT EMERSON [MB]"
                      # "07DA001_ATHABASCA RIVER BELOW FORT MCMURRAY [AB]"
                      # "07KC001_PEACE RIVER AT PEACE POINT [AB]"
                      # "07FD010_PEACE RIVER ABOVE ALCES RIVER [AB]"
                      # "07OB001_HAY RIVER NEAR HAY RIVER"
                      # "10ED001_LIARD RIVER AT FORT LIARD"
                      # "10GC001_MACKENZIE RIVER AT FORT SIMPSON"
                      # "10KA001_MACKENZIE RIVER AT NORMAN WELLS"
                       "10MC002_PEEL RIVER ABOVE FORT MCPHERSON"
                      #"10PA002_YAMBA RIVER BELOW DRAING LAKE")
                      #"10LC014 MACKENZIE RIVER AT ARCTIC RED RIVER")
                      # "10GC001 MACKENZIE RIVER AT FORT SIMPSON)
                    ))
                    

# 4. CLIMATE PLOTS -----
## 4.1 Load Updated Climate Data and Community List -----

Master <- readRDS(paste0(data_path, merged_data, extension))

Inuvik <- Master%>%
  dplyr::filter(merged_name == "Inuvik")%>%
  dplyr::select(station_name, merged_name, date, total_precip)
Ft_Simp <- Master%>%
  dplyr::filter(merged_name == "Fort Simpson")%>%
  dplyr::select(station_name, merged_name, date, total_precip)
Ft_Smith <- Master%>%
  dplyr::filter(merged_name == "Fort Smith")%>%
  dplyr::select(station_name, merged_name, date, total_precip)
Yellowknife <- Master%>%
  dplyr::filter(merged_name == "Yellowknife")%>%
  dplyr::select(station_name, merged_name, date, total_precip)
Ft_Liard <- Master%>%
  dplyr::filter(merged_name == "Fort Liard")%>%
  dplyr::select(station_name, merged_name, date, total_precip)
Norman_Wells <- Master%>%
  dplyr::filter(merged_name == "Norman Wells")%>%
  dplyr::select(station_name, merged_name, date, total_precip)



### 4.1.a Map Weather Network Record Summary ---- 
# 1. Summarize precipitation record metrics AND extract coordinates per station

stations_record_sf <- Master %>%
  dplyr::group_by(station_name) %>%
  dplyr::summarise(
    merged_name    = dplyr::first(merged_name[!is.na(merged_name)]),
    lat            = dplyr::first(lat[!is.na(lat)]),
    lon            = dplyr::first(lon[!is.na(lon)]),
    n_years        = dplyr::n_distinct(year[!is.na(total_precip)]),
    start_year     = if (any(!is.na(total_precip))) min(year[!is.na(total_precip)]) else NA_real_,
    end_year       = if (any(!is.na(total_precip))) max(year[!is.na(total_precip)]) else NA_real_,
    
    # Direct calculation of record periods inline:
    record_periods = {
      y <- sort(unique(year[!is.na(total_precip)]))
      if (length(y) == 0) {
        NA_character_
      } else {
        b <- cumsum(c(1, diff(y) != 1))
        paste(tapply(y, b, function(x) if (length(x) == 1) as.character(x) else paste0(min(x), "-", max(x))), collapse = ", ")
      }
    },
    obs_days       = sum(!is.na(total_precip)),
    .groups        = "drop"
  ) %>%
  dplyr::arrange(station_name) %>%
  dplyr::filter(!is.na(lat), !is.na(lon)) %>%
  sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, sf_column_name = "location")

stations_record_sf

# 2. Define a color palette mapped to 'merged_name'

num_pal <- leaflet::colorNumeric(
  palette = "RdYlBu",  # High contrast Red-Yellow-Blue palette
  domain  = stations_record_sf$n_years,
  reverse = TRUE       # Set TRUE so Blue = High years, Red = Low years
)

# 3. Build HTML popups for detailed stats when clicking a point
popup_content <- paste0(
  "<b>Station: </b>", stations_record_sf$station_name, "<br/>",
  "<b>Group: </b>", stations_record_sf$merged_name, "<br/>",
  "<b>Record Period: </b>", stations_record_sf$record_periods, "<br/>",
  "<b>Total Years: </b>", stations_record_sf$n_years, "<br/>",
  "<b>Observation Days: </b>", stations_record_sf$obs_days
)

# 4. Create the leaflet map
weather_station_map <- leaflet::leaflet(stations_record_sf) %>%
  leaflet::addProviderTiles(leaflet::providers$OpenStreetMap) %>%
  leaflet::addCircleMarkers(
    radius      = 7,
    stroke      = TRUE,
    color       = "black",                # Black outline around circles
    weight      = 1,
    fillColor   = ~num_pal(n_years),      # <-- Pass n_years (numeric)
    fillOpacity = 0.8,
    label       = ~station_name,
    popup       = popup_content
  ) %>%
  leaflet::addLegend(
    pal      = num_pal,
    values   = ~n_years,                  # <-- Pass n_years (numeric)
    title    = "Record Length (Years)",
    position = "bottomright"
  )

# Display the map in RStudio Viewer
weather_station_map

# 5. Save map as a standalone HTML file using htmlwidgets
# htmlwidgets::saveWidget(
#   widget     = weather_station_map, 
#   file       = "ECCC_weather_network_records_map.html", 
#   selfcontained = TRUE
# )

### 4.1.b Define Communities to plot -------
Communities <- c(
  "Mackenzie",
  "Peace River",
  "Fort St John",
  "High Level",
  "Fort Chipewyan",
  "Fort Nelson",
  "Watson Lake",
  #"Athabasca",
  "Fort McMurray",
  "Fort Smith",
  "Hay River",
  "Yellowknife",
  "Fort Simpson",
  "Fort Good Hope",
  "Norman Wells",
  "Inuvik",
  "Fort Liard",
  "Fort McPherson"
)


## 4.2 Monthly Rainfall Boxplots ------

for(i in Communities) {
  clim_plot_monthly(
    site = i,
    parameter = "rain",
    water_year = T,
    start_year = 1950,
    end_year = 2026, # you have to specify the end_year so the plot works for water_year = T
    select_year = 2027,
    water_year_start = 10,
    water_year_end = 3,
    save = T,
    max_missing_days = 3,
    file_name = paste0(i, "_rain")
  )
}

## 🔹 4.2.a) Example plot -----
# clim_plot_monthly(
#   site = "Yellowknife",
#   parameter = "precip",
#   water_year = F,
#   water_year_start = 4, # changed was 4 (April) - 10 (October)
#   water_year_end = 9,# changed, was 9 (Sept) - 3 (March)
#   max_missing_days = 3,
#   select_year = 2026,
#   save = F,
#   file_name = paste0(i, "_rain")
# )

## 4.3 Monthly Precipitation Boxplots ----
for(i in Communities) {
  clim_plot_monthly(
    site = i,
    start_year = 1950,
    end_year = 2026, # you have to specify the end_year so the plot works for water_year = T
    select_year = 2027, # year to highlight in the plot
    water_year_start = 10, # changed was 4 (April) - 10 (October)
    water_year_end = 3,# changed, was 9 (Sept) - 3 (March)
    max_missing_days = 4,
    legend_position = c(0.5, 0.99),
    parameter = "Precipitation",
    save = T,
    file_name = paste0(i, "_total_precip"),
    water_year = T # make True ONLY when in Jan/Feb/March
  )
}

### 🔹 4.3.a) EXAMPLE Plot ----

clim_plot_monthly(
  site = "Norman Wells",
  parameter = "precip",
  start_year = 1950,
  end_year = 2026, # you have to specify the end_year so the plot works for water_year = T
  select_year = 2027, # year to highlight in the plot
  water_year_start = 10, # changed was 4 (April) - 10 (October)
  water_year_end = 3,# changed, was 9 (Sept) - 3 (March)
  max_missing_days = 11,
  y_min = 0,
  y_max = 80,
  legend_position = c(0.1, 0.99),
  save = T,
  file_name = paste0(site,"_y_axis_fix", "_total_precip"),
  water_year = T # make True ONLY when in Jan/Feb/March
  )

## 4.4 Monthly Temperature Boxplots ----
for(i in Communities) {
  clim_plot_monthly(
    site = i,
    parameter = "mean_temp",
    start_year = 1950,
    end_year = 2026, # you have to specify the end_year so the plot works for water_year = T
    select_year = 2027,
    water_year_start = 10, # changed was 4 (April) - 10 (October)
    water_year_end = 3,# changed, was 9 (Sept) - 3 (March)
    water_year = T, # make True ONLY when in Jan/Feb/March
    legend_position = c(0.5, 0.99),
    save = T,
    max_missing_days = 4,
    file_name = paste0(i, "_temp_wy"), # changed to '_temp_wy1' (note - 'wy' for water year)
  )
}

### 🔹 4.4.a) EXAMPLE Plot ----

clim_plot_monthly(
  site = "Fort Simpson",
  parameter = "temp",
  start_year = 1950,
  end_year = 2026, # you have to specify the end_year so the plot works for water_year = T
  select_year = 2027, # year to highlight in the plot
  water_year_start = 10, # changed was 10 (October)
  water_year_end = 3,# changed, was 3 (March)
  max_missing_days = 3,
  # y_min = 0,
  # y_max = 100,
  legend_position = c(0.5, 0.99),
  save = F,
  file_name = paste0(site,"_y_axis_fix", "_temp_wy"),
  water_year = T # make True ONLY when in Jan/Feb/March
)


## 4.6 Cumulative precipitation Plots ----
# IMPORTANT NOTE
# after the climate data is updated to sys.date() - say today is July 8, the last daily precip data point is for July 7
# this is a note for the boxplot subtitles

# Cross-reference precip/temp values from this ECCC network data for AB and BC communities with AB-Gov-led or BC-Gov-led station data :
# - AB-Gov-led source: https://acis.alberta.ca/acis/weather-data-viewer.jsp
# - BC-Gov-led source: https://services.pacificclimate.org/met-data-portal-pcds/app/


### Select NWT Communities -----

clim_plot_to_date(
  site = c("Fort Smith", "Hay River", "Fort Simpson", "Yellowknife", "Norman Wells", "Inuvik"),
  parameter = "precip",
  select_year = 2026,
  water_year_start = 10, # changed, was 4 for April to Sept and 10 for Oct/Nov/Dec/Jan/Feb/March
  #end_date = as.Date("2023-04-01"),
  end_date = Sys.Date(),
  max_missing_days = 10, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  y_max = 80,
  legend_position = c(0.5, 0.99),
  save = T,
  title = "Cumulative precipitation for select NWT communities",
  file_name = paste0("Cumulative Precip for Select NWT communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = F # water_year = T only in Jan/Feb/March
)

### Slave River Basin -----
clim_plot_to_date(
  site = c("Mackenzie", "Fort St John", "Peace River", "High Level", "Fort McMurray", "Fort Chipewyan", "Fort Smith"),
  parameter = "precip",
  select_year = 2026,
  water_year_start = 10, # changed, was 4 for April to Sept and 10 for Oct/Nov/Dec/Jan/Feb/March
  #end_date = as.Date("2025-11-14"),
  end_date = Sys.Date(),
  max_missing_days = 14, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  #y_max = 125,
  legend_position = c(0.5, 0.99),
  save = T,
  title = "Cumulative precipitation for AB/BC/NWT communities in the Slave River Basin",
  file_name = paste0("Cumulative Precip for Slave River Basin communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = F  # water_year = T only in Jan/Feb/March
)

### Liard River Basin -----
clim_plot_to_date(
  site = c("Fort Liard", "Fort Nelson", "Fort Simpson", "Watson Lake"),
  parameter = "precip",
  select_year = 2026,
  water_year_start = 10, # changed, was 4 for April to Sept and 10 for Oct/Nov/Dec/Jan/Feb/March
  end_date = Sys.Date(),
  # end_date = "2026-02-09", # update this always yyyy-mm-dd
  max_missing_days = 10, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  y_max = 80,
  legend_position = c(0.5, 0.99),
  save = T,
  title = "Cumulative precipitation for BC_NWT_YT communities in the Liard River Basin",
  file_name = paste0("Cumulative Precip for Liard River Basin communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = F  # water_year = T only in Jan/Feb/March
)

# 4.7 Additional - Download FTS Station Data (csv) -----
# NOTE - one can download FTS data from 3 ways:
# - FTS 360 website 
# - downloadFTS() function in R
# - Oracle Database connection in R

downloadFTS(start_date = paste0("2026-10-01", "T05:00:00Z"),
             end_date = paste0((Sys.Date()), "T07:00:00Z"),
             output_date = Sys.Date())


# 5. Print total elapsed assembly time ----
# Time expressed in MM:SS
end_time <- Sys.time()
elapsed_secs <- as.numeric(end_time - start_time, units = "secs")
cat(sprintf("Total Run time for bulletin in: %02d:%02d\n", elapsed_secs %/% 60, round(elapsed_secs %% 60)))
