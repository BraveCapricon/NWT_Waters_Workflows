
# 1. SETUP ----
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")),"/Documents/")

## 1.1 Set base directory -----
# Define reporting date as today's date
path <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/")
report_date <- Sys.Date() # lubridate::day(Sys.Date())
save_path <- paste0(path, report_date)
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
save_path
setwd(save_path)
getwd()

## 1.1 Source hydroclim functions and Update Climate ----
wf_path <- paste0(user, "R_Scripts/Functions/Workflows/")

# 1) nwtclimate_functions has functions in hydroclim package
## Load climate/hydro utility functions and update the climate data
source(paste0(wf_path, "nwtclimate_functions.R")) # calls all the hydroclim functions

# 2) update_climate has functions in nwtclimate package
source(paste0(wf_path, "update_climate.R")) # updates data for 138 climate stations in 46 locations

# 3. HYDRO Plots  ----------------------

## 3.1) Define list of hydrometric Sites (~28 Sites total) ---------------

Hydro_sites <- c(
  "06KB003", # DUBAWNT RIVER ABOVE DUBAWNT LAKE              (Level and Flow)
  "07NB001", # SLAVE RIVER AT FITZGERALD                     (Level and Flow)
  "07DD001", # ATHABASCA RIVER NEAR OLD FORT                 (Level only)
  "07OB001", # HAY RIVER NEAR HAY RIVER                      (Level and Flow)
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER                 (Level only)
  "07OB008", # Hay River near Alberta-NWT Boundary           (Level and Flow)
  "07QD007", # TALTSON RIVER BELOW HYDRO DAM                 (Level and Flow)
  "07QC002", # TAZIN LAKE NEAR OUTLET                        (Level only)
  "07RD001", # LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE    (Level and Flow)
  "07SA002", # SNARE RIVER BELOW GHOST RIVER                 (Level and Flow)
  "07SB001", # GREAT SLAVE LAKE AT YELLOWKNIFE BAY           (Level only)
  "07SB010", # CAMERON RIVER BELOW REID LAKE                 (Level and Flow)
  "07SB014", # PROSPEROUS LAKE NEAR MCKEEKAN BAY             (Level only)
  "07SB017", # PRELUDE LAKE NEAR YELLOWKNIFE                 (Level Only)
  "07SC004", # HOARFROST RIVER NEAR THE MOUTH                (Level only)
  "07TA001", # LA MATRE RIVER BELOW OUTLET OF LAC LA MARTRE  (Level and Flow)
  "10EB001", # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS      (Level and Flow)
  "10ED001", # LIARD RIVER AT FORT LIARD                     (Level and Flow)
  "10ED002", # LIARD RIVER NEAR THE MOUTH                    (Level and Flow)
  "10FB006", # MACKENZIE RIVER AT STRONG POINT               (Level and Flow)
  "10GC001", # MACKENZIE RIVER AT FORT SIMPSON               (Level and Flow)
  "10JC003", # GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE (Level and Flow)
  "10JE002", # GREAT BEAR LAKE AT HORNBY BAY                 (Level Only)
  "10KA001", # MACKENZIE RIVER AT NORMAN WELLS               (Level and Flow)
  "10LA002", # ARCTIC RED RIVER NEAR THE MOUTH               (Level and Flow)
  "10LC002", # MACKENZIE RIVER (EAST CHANNEL) AT INUVIK      (Level and Flow)
  "10LC014", # MACKENZIE RIVER AT ARCTIC RED RIVER           (Level and Flow)
  "10LD001", # MACKENZIE RIVER AT FORT GOOD HOPE             (Level Only)
  "10MC002", # PEEL RIVER ABOVE FORT MCPHERSON               (Level and Flow)
  "10MC003", # MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK  (Level and Flow)
  "10PA001"  # COPPERMINE RIVER BELOW DESTEFFANY LAKE        (Level and Flow)
)

Hydro_sites_IDs_Names <- c(
  "06KB003_DUBAWNT RIVER ABOVE DUBAWNT LAKE",
  "07NB001_SLAVE RIVER AT FITZGERALD",
  "07DD001_ATHABASCA RIVER NEAR OLD FORT",
  "07OB001_HAY RIVER NEAR HAY RIVER",
  "07OB002_GREAT SLAVE LAKE AT HAY RIVER",
  "07OB008_Hay River near Alberta_NWT Boundary",
  "07QD007_TALTSON RIVER BELOW HYDRO DAM",
  "07QC002_TAZIN LAKE NEAR OUTLET",
  "07RD001_LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE",
  "07SA002_SNARE RIVER BELOW GHOST RIVER",
  "07SB001_GREAT SLAVE LAKE AT YELLOWKNIFE BAY",
  "07SB010_CAMERON RIVER BELOW REID LAKE",
  "07SB014_PROSPEROUS LAKE NEAR MCKEEKAN BAY",
  "07SB017_PRELUDE LAKE NEAR YELLOWKNIFE",
  "07SC004_HOARFROST RIVER NEAR THE MOUTH",
  "07TA001_LA MATRE RIVER BELOW OUTLET OF LAC LA MARTRE",
  "10EB001_SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS",
  "10ED001_LIARD RIVER AT FORT LIARD",
  "10ED002_LIARD RIVER NEAR THE MOUTH",
  "10FB006_MACKENZIE RIVER AT STRONG POINT",
  "10GC001_MACKENZIE RIVER AT FORT SIMPSON",
  "10JC003_GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE",
  "10JE002_GREAT BEAR LAKE AT HORNBY BAY",
  "10KA001_MACKENZIE RIVER AT NORMAN WELLS",
  "10LA002_ARCTIC RED RIVER NEAR THE MOUTH",
  "10LC002_MACKENZIE RIVER (EAST CHANNEL) AT INUVIK",
  "10LC014_MACKENZIE RIVER AT ARCTIC RED RIVER",
  "10LD001_Mackenzie River at Fort Good Hope",
  "10MC002_PEEL RIVER ABOVE FORT MCPHERSON",
  "10MC003_MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK",
  "10PA001_COPPERMINE RIVER BELOW DESTEFFANY LAKE"
)


#class(Hydro_sites) # "Character"
#length(Hydro_sites) # 29

## 3.2) Post-Bennet Dam Sites ----
# stations after Peace River into Lake Athabasca and then Slave river/lake

Post_Bennett <- c(
  "07NB001", # SLAVE RIVER AT FITZGERALD
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER
  "07SB001"  # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
  # should probably also add gauges along Peace river post Bennett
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
    # for errors, instead of crashing the whole script, it catches the error, sends it to this error function
    # and prints a message like "Error: object 'x' not found"
    # or prints a message like "Error: Invalid date format. start_date need to be in either YYYY-MM-DD or YYYY-MM-DD HH:MM:SS formats"
  }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
}

## 🔹3.3.a) EXAMPLE Hydro PLOTS ------
#plotly::ggplotly(

#10AA001 - LIARD RIVER AT UPPER CROSSING
#10BE001 - LIARD RIVER AT LOWER CROSSING
#10ED001 - LIARD RIVER AT FORT LIARD
#10EB001 - SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
#10EC004 - SOUTH NAHANNI RIVER NEAR LIARD RIVER CONFLUENCE
# 
# stations_Liard <- c("10AA001",#10AA001 - LIARD RIVER AT UPPER CROSSING
#                     "10BE001", # LIARD RIVER AT LOWER CROSSING
#                     "10ED001", #LIARD RIVER AT FORT LIARD
#                     "10EB001", #SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
#                     "10EC004" # SOUTH NAHANNI RIVER NEAR LIARD RIVER CONFLUENCE
#                     )
# 
# for (station in stations_Liard) {
#   tryCatch({
#     print(
#     hydro_plot_dayofyear(station_number = station,
#                        parameter = "level",
#                        after_bennett = F,
#                        historic_max = 2024,
#                        select_year = c(2012,2025, 2026),
#                        # start_month = 5,
#                        # start_day = 01,
#                        # end_month = 7,
#                        # end_day = 30,
#                        line_colours = c(
#                          "dodgerblue",
#                          "blue4"),
#                        save = T,
#                        # Dynamically names the file based on the station ID
#                        file_name = paste0(station, "_level")
#                        )
#     )
#     print(
#     hydro_plot_dayofyear(station_number = station,
#                            parameter = "flow",
#                            after_bennett = F,
#                            historic_max = 2024,
#                            select_year = c(2012,2025, 2026),
#                            # start_month = 5,
#                            # start_day = 01,
#                            # end_month = 7,
#                            # end_day = 30,
#                            line_colours = c(
#                              "dodgerblue",
#                              "blue4"),
#                            save = T,
#                            # Dynamically names the file based on the station ID
#                            file_name = paste0(station, "_flow")
#       )
#     )
#     }, error = function(e) {
#     # This prevents one bad station from crashing your whole loop
#     message(paste("Skipping station", station, "due to error:", e$message))
#   })
#   # OPTIONAL - Force R to pause so you can look at the plot before it loads the next one
#   #cat("Showing plot for", station, "- Press [Enter] to see the next station...")
#   #readline()
# 
# }

# Example
# hydro_plot_dayofyear(station_number = "07OB002",
#                      parameter = "level",
#                      after_bennett = F,
#                      historic_max = 2024,
#                      #select_year = c(2025, 2026),
#                      select_year = c(2021, 2022,2023, 2024, 2025, 2026),
#                      # start_month = 6,
#                      #  start_day = 01,
#                      #  end_month =7,
#                      #  end_day = 10,
#                      line_colours = c(
#                        "brown",
#                        "purple",
#                        "green",
#                        "red",
#                        "dodgerblue",
#                        "blue4"),
#                     save = T,
#                     file_name = paste0(
#                       "GSL at YKaaaa")
#                       #"10LC014 MACKENZIE RIVER AT ARCTIC RED RIVER")
#                     # "10GC001 MACKENZIE RIVER AT FORT SIMPSON)
#                     )

# 4. CLIMATE PLOTS -----
## 4.1 Load Updated Climate Data and Community List -----

Master <- readRDS(paste0(data_path, merged_data, extension))

### 4.1.a Data Exploration ----
# know how many stations are in merged_name
# Check all communities where we have stations (we can have more than 1 station per community)
# colnames(Master)
# unique(Master$merged_name) # ~46 communities listed
# unique(Master$merged_name) # 46 names same as climate
# unique(Master$station_id) # ~101 stations listed (total 101 station ID's)
# unique(Master$station_operator)
# unique(Master$station_name)
# 
# # find record period for each location
# Data_Records <- Master%>%
#   dplyr::group_by(station_name, station_id) %>%
#   dplyr::summarise(
#     start_year  = min(year, na.rm = TRUE),
#     end_year    = max(year, na.rm = TRUE),
#     total_unique_years = dplyr::n_distinct(year),
#     time_span = end_year - start_year +1,
#     .groups = "drop"
#   ) %>%
#   dplyr::arrange(start_year)
# 
# Yohin <- Master%>%
#   dplyr::filter(merged_name == "Yohin")
# 
# 
# Fort_McPH <- Master%>%
#   dplyr::filter(merged_name == "Fort McPherson")
# # Check record for particular station
# colnames(Fort_McPH)
# years_available <- Fort_McPH %>%
#   dplyr::filter(!is.na(total_precip)) %>%
#   dplyr::pull(year) %>%
#   unique() %>%
#   sort()
# years_available
# record_length <- length(years_available)
# record_length
# runs <- split(years_available, cumsum(c(1, diff(years_available) != 1)))
# runs
# 
# # number of days of record per year
# 
# fort_mcph_daily <- Master %>%
#   dplyr::filter(merged_name == "Fort McPherson") %>%
#   dplyr::group_by(year) %>%
#   dplyr::summarise(
#     days_recorded = sum(!is.na(total_precip)),             # Counts days with actual data
#     .groups = "drop"
#   ) %>%
#   dplyr::arrange(year)
# 
# fort_mcph_daily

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


# clim_compile_daily(site = "Fort Simpson", #' Returns daily values of selected climate data
#     parameter ="precip",
#     start_year = 1950,
#     end_year = 2020,
#     select_year = NA)


## 4.2 Monthly Rainfall Boxplots ------

for(i in Communities) {
  clim_plot_monthly(
    site = i,
    parameter = "rain",
    water_year = F,
    select_year = 2026,
    water_year_start = 4,
    water_year_end = 9,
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
    select_year = 2026, # year to highlight in the plot
    water_year_start = 4, # changed was 4 (April) - 10 (October)
    water_year_end = 9,# changed, was 9 (Sept) - 3 (March)
    # water_year_start = 10, # changed was 4 (April) - 10 (October)
    # water_year_end = 3,# changed, was 9 (Sept) - 3 (March)
    max_missing_days = 4,
    legend_position = c(0.1, 0.99),
    parameter = "Precipitation",
    save = T,
    file_name = paste0(i, "_total_precip"),
    water_year = F # make True ONLY when in Jan/Feb/March
  )
}


### 🔹 4.3.a) EXAMPLE Plot ----
# 
# clim_plot_monthly(
#   site = "Fort McPherson",
#   parameter = "precip",
#   start_year = 1950,
#   select_year = 2026, # year to highlight in the plot
#   water_year_start = 4, # changed was 10 (October)
#   water_year_end = 9,# changed, was 3 (March)
#   max_missing_days = 4,
#   y_min = 0,
#   y_max = 80,
#   legend_position = c(0.1, 0.99),
#   save = T,
#   file_name = paste0(site, "_total_precip"),
#   water_year = F # make True ONLY when in Jan/Feb/March
#   )


## 4.4 Monthly Temperature Boxplots ----
for(i in Communities) {
  clim_plot_monthly(
    site = i,
    parameter = "mean_temp",
    start_year = 1950,
    select_year = 2026,
    water_year_start = 4,
    water_year_end = 9,
    water_year = F, # make True ONLY when in Jan/Feb/March
    legend_position = c(0.1, 0.99),
    save = T,
    max_missing_days = 4,
    file_name = paste0(i, "_temp_wy"), # changed to '_temp_wy1' (note - 'wy' for water year)
    #y_max = 50
  )
}


### 🔹 4.4.1) Example Plot ----
# 
# clim_plot_monthly(
#   site = "Fort McPherson",
#   parameter = "mean_temp",
#   start_year = 1950,
#   select_year = 2026,
#   end_year = 2025,
#   water_year = F, # make True ONLY when in Jan/Feb/March
#   water_year_start = 4, # changed was 10 (October)
#   water_year_end = 9, # changed, was 3 (March)
#   legend_position = c(0.1, 0.99),
#   save = F,
#   file_name = paste0(site, "_temp_wy"), # 'wy' for water year
#   #y_max = 130
#   #y_min = 20
#   #max_missing_days = 4
# )

## 4.5 Plot TimeSeries -----
clim_plot_timeseries(
  site = c("Hay River", "Yellowknife", "Fort Simpson", "inuvik"),   # Comparing sites
  parameter = "temp",              # Climate parameter to plot
  start_year = 2020,                      # Start of historical period
  end_year = 2024,                        # End of historical period
  select_year = 2024,                     # Target year to focus on/analyze
  water_year_start = 10,                  # Water year starting in October
  zoom_x = c(as.Date("2024-06-01"), as.Date("2024-08-31")),
  zoom_y = c(-10, 35),                    # Zoom y-axis to focus on warm temps
  save = TRUE,
  file_name = "HayRiver_vs_Yellowknife_vs_FortSimpson_Summer2020-2024",
  extension = "png",
  plot_width = 18,
  plot_height = 10,
  dpi = 600
)

## 4.6 Cumulative precipitation Plots ----
# IMPORTANT NOTE
# after the climate data is updated to sys.date() - say today is July 8, the last daily precip data point is for July 7
# this is a note for the boxplot subtitles
### Select NWT Communities -----

clim_plot_to_date(
  site = c("Fort Smith", "Hay River", "Fort Simpson", "Yellowknife", "Norman Wells", "Inuvik"),
  parameter = "precip",
  select_year = 2026,
  water_year_start = 4, # changed, was 10 for Oct/Nov/Dec/Jan/Feb/March
  #end_date = as.Date("2025-11-14"),
  end_date = Sys.Date(),
  max_missing_days = 10, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  #y_max = 125,
  legend_position = c(0.5, 0.99),
  save = TRUE,
  title = "Cumulative precipitation for select NWT communities",
  file_name = paste0("Cumulative Precip for Select NWT communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = F
)


### Slave River Basin -----

clim_plot_to_date(
  site = c("Mackenzie", "Fort St John", "Peace River", "High Level", "Fort McMurray", "Fort Chipewyan", "Fort Smith"),
  parameter = "precip",
  select_year = 2026,
  water_year_start = 4, # changed, was 10 for Oct/Nov/Dec/Jan/Feb/March
  #end_date = as.Date("2025-11-14"),
  end_date = Sys.Date(),
  max_missing_days = 10, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  #y_max = 125,
  legend_position = c(0.5, 0.99),
  save = TRUE,
  title = "Cumulative precipitation for AB/BC/NWT communities in the Slave River Basin",
  file_name = paste0("Cumulative Precip for Slave River Basin communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = F
)

### Liard River Basin -----
clim_plot_to_date(
  site = c("Fort Liard", "Fort Nelson", "Fort Simpson", "Watson Lake"),
  parameter = "precip",
  select_year = 2026,
  water_year_start = 4, # changed, was 10 for Oct/Nov/Dec/Jan/Feb/March
  end_date = Sys.Date(),
  # end_date = "2026-02-09", # update this always yyyy-mm-dd
  max_missing_days = 10, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  #y_max = 50,
  legend_position = c(0.5, 0.99),
  save = TRUE,
  title = "Cumulative precipitation for BC_NWT_YT communities in the Liard River Basin",
  file_name = paste0("Cumulative Precip for Liard River Basin communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = F
  )


### Hay River Basin ----

clim_plot_to_date(
  site = c("Fort Nelson", "High Level", "Hay River"),
  parameter = "total_precip",
  select_year = 2026,
  water_year_start = 10, # changed, was 10
  #end_date = as.Date("2026-03-31"),
  end_date = Sys.Date(),
  # end_date = "2026-02-09", # update this always yyyy-mm-dd
  max_missing_days = 10, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  #y_max = 300,
  legend_position = c(0.5, 0.99),
  save = FALSE,
  title = "Cumulative precipitation for BC_NWT_YT communities in the Hay River Basin",
  file_name = paste0("Cumulative Precip for Hay River Basin communities", "_", Sys.Date()),
  extension = "png",
  plot_width = 20,
  plot_height = 10,
  water_year = T
  )

### Other -----
clim_plot_to_date(
  # AB/BC/YK/NWT Communities in MRB
  site = c("Fort Smith", "Hay River", "Yellowknife", "Fort Liard", "Fort Simpson",
              "Norman Wells", "Inuvik", "Fort Nelson","Peace River", "Fort McMurray", "High Level"),

  # For BC/AB/NWT Communities in the Slave River Basin
  # site = c("Mackenzie", "Fort St John", "Peace River", "High Level", "Fort Chipewyan","Fort McMurray", "Fort Smith"),
  # 1 Oct 2025 - JS and ER took out Athabasca from this list, since ECCC has not been uploading data for it for 2025,
  # so it is no longer being treated as an active station and so we do not need to report on it
  # CHECK Mackenzie and Athabasca from BC and AB websites

  parameter = "precip",
  select_year = 2026,
  water_year_start = 10, # changed, was 10
  #end_date = "2025-03-31",
  end_date = Sys.Date(),
  # end_date = "2026-02-09", # update this always yyyy-mm-dd
  max_missing_days = 14, # this is usually 10 but change it to 12 for Watson Lake since it has more missing
  y_min = 0,
  #y_max = 300,
  legend_position = c(0.5, 0.99),
  save = T,
  title = "Cumulative precipitation for select communities in the Mackenzie River Basin",
  file_name = paste0("Cumulative Precip for Mackenzie River Basin communities", "_", Sys.Date()),
  extension = "png",
    plot_width = 20,
    plot_height = 10,
  water_year = T
)


