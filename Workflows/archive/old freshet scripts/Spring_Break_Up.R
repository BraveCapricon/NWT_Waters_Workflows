
# 1. Setup -----
## 1.1 Define file paths, Libraries, timezone -----
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/")

#required libraries
library(RSQLite)
library(tidyhydat)
library(dplyr)
library(sf)
library(leaflet)
library(ggplot2)
library(DBI)
library(waiter)
library(fasstr)
library(officer)
library(tidyhydat)
library(httr)
library(xml2)
library(ggplot2)
library(lubridate)
library(knitr)
library(rmarkdown)
library(flextable)
library(tidyquant)
library(readxl)
library(webshot)
library(freshet) # added by JS on 16 Nov 2026

#set time zone
# this is good for the downloaded nupoint photos
current_datetime <- with_tz(Sys.time(), tzone = "America/Edmonton")
formatted_date <- format(current_datetime, "%Y_%m_%d")
formatted_time <- format(current_datetime, "%H%M") # e.g., if time is 17:01 now, it will produce 1701

#Source files/functions

freshet_path <- paste0(user, "Documents/R_Scripts/Freshet/")
report_path <- paste0(freshet_path, "Reports/")
# Generate report output path (this is the NAME of the report)
output_path <- paste0(report_path, "Spring_Break_Up_Report_", formatted_date, "_",formatted_time, ".docx")
#input last report information (for WL_Change_table)
Last_Report <- "2026-11-10 14:00:00" #  used by WL_change_table() to compute the water level change since the last bulletin was issued.

dir.create(paste0(report_path))
dir.create(paste0(freshet_path))

## 1.2 Source Functions -----
#source(paste0(freshet_path, "/Spring_Break_Up_Functions.R")) # source core plotting and reporting functions
source(paste0(freshet_path, "/Spring_Break_Up_Functions_Git_JSModified.R")) # source core plotting and reporting functions
source(paste0(freshet_path, "/image_download_utils.R")) # Retrieve station photos from Field cameras
source(paste0(freshet_path, "/Station_photos_lists.R")) # List which WSC station have field cameras organized by P/T (AB/NT/YT/BC)
source(paste0(user, "Documents/R_Scripts/Functions/Workflows/nwtclimate_functions.R")) # source functions to update climate database
# update climate
source(paste0(user, "Documents/R_Scripts/Functions/Workflows/update_climate.R")) # update climate
# ADDED BY JS
source(paste0(freshet_path, "/Station_Status_Table.R")) # Show status of stations as of today


## 1.3 Read historical peaks -----
peak_data <- read_excel(paste0(freshet_path, "/data/Historic_Peaks_rough.xlsx"))
peak_data
# 2. Define stations -----
# Define which hydro/clim stations to include

## 2.1 Hydro stations -----
# Hydrometric List - comment out stations not required (comment out Hay River and comment in all others if you're looking at Hay River for now)
Hydrometric_List <- c(

  # Slave River Basin
 #  "07KC001", # Peace River at Peace Point
 #  "07DD001", # Athabasca River at Embarras Airport
 #  "07NB001", # Slave River at Fitzgerald
 #  #
 #  # # Great Slave Lake
 #  "07SB001", # Great Slave Lake at Yellowknife Bay
 #  "07OB002", # Great Slave Lake at Hay River
 #
 # #  # Hay River Basin
 #  "07OB001", # Hay River at Hay River
 #  "07OB008", # Hay River at the border
 # # "07OB004", # **Seasonal** Steen River near Steen River
 # #  # #"07OB006", # **Seasonal** Lutose Creek near Steen River
 # #  #"07OB003", # **Seasonal** Hay River near Meander River
 #  "07OC001", # **Seasonal** Chinchaga River near High Level
 # #  #"07OA001", # **Seasonal** Sousa Creek near High Level

  # # # Liard River Basin
  #   "10AA006", # Liard River below Scurvy Creek
  #   "10AA001", # Liard River at Upper Crossing
  #   "10BE001", # Liard River at Lower Crossing,
  #   "10ED001", # Liard River at Fort Liard,
  #   "10EB001", # South Nahanni River above Virginia Falls
  #   "10ED002", # Liard River near the mouth
  #   "10DA001", # Petitot River below highway 77
  #
  # # Mackenzie River Basin
  # # "10FB001", # **Seasonal** Mackenzie River near Fort Providence
  # "10FB006", # Mackenzie River at Strong Point
  # "10FB007", # Mackenzie River at JMR
  # "10GC001",  # Mackenzie River at Fort Simpson
  # "10KA001", # Mackenzie River at Norman Wells
  # "10LA002",  # Arctic Red River near the mouth
  # # "10KD001", # **Seasonal** Mackenzie River at Sans Sault Rapids
  # # "10LD001", # **Seasonal** Mackenzie River at Fort Good Hope
  # "10LC014",  # Mackenzie River at Arctic Red River

  # Mackenzie Delta
  "10LC015", #Mackenzie River at Confluence East Channel
  "10MC003", # Mackenzie River (Peel Channel) above Aklavik
  "10MC008", # Mackenzie River (Middle Channel) below Raymond Channel
  "10LC019", # Mackenzie River (Kumak Channel) below Middle Channel
  "10LC002", # Mackenzie River (East Channel) at Inuvik
  "10MC023", # Mackenzie River (Napoiak Channel) above Shallow Bay

  # Peel River Basin
  #"10MA001", # Peel River above Canyon Creek
  "10MC002" # Peel River above Fort McPherson
  #"10MC002"  # **Seasonal** Peel River at Frog Creek

)

## 2.2. Climate Stations -----
# List all communities to generate an air temperature plot
# comment out stations not required (comment out Hay River and comment in all others if you're looking at Hay River for now)

Climate_List <- c(
  #"High Level",
  #"Fort Nelson",
  #"Hay River",
  #"Fort Liard",
  #"Fort Nelson",
  #"Fort Smith",
  "Fort Simpson",
  #"Sambaa Ke",
  #"Tulita",
  "Norman Wells",
  #"Fort Good Hope",
  # #"Yellowknife",
  "Fort McPherson",
  "Inuvik",
  "Aklavik"
  #"Tuktoyaktuk"

)

# 3. Start/End Dates ----

# Configurable start dates for climate and water level plots
# for the temps plots
climate_start_month <- 11 # for Temps() function plot (runs from this start to today's date)
climate_start_day <- 01
# for the double plots
plot_start_month <- "04"   # For Double_Level_Plot() in Appendix B (runs from this start to today's date)
plot_start_day <- "01"


# 4. Get ECCC's Weather Forecast for next 7 days ----
# Weather forecast URLs - uncomment communities as needed
# These are used to capture ECCC forecast screenshots in the report
Weather_URLs <- c(
   #"High Level" = "https://weather.gc.ca/en/location/index.html?coords=58.516,-117.138",
   #"Fort Nelson" = "https://weather.gc.ca/en/location/index.html?coords=58.806,-122.697",
   #"Hay River" = "https://weather.gc.ca/en/location/index.html?coords=60.815,-115.783",
   #"Fort Liard" = "https://weather.gc.ca/en/location/index.html?coords=60.235,-123.472",
   #"Fort Smith" = "https://weather.gc.ca/en/location/index.html?coords=60.009,-111.883",
   "Fort Simpson" = "https://weather.gc.ca/en/location/index.html?coords=61.863,-121.35",
   #"Sambaa Ke" = "https://weather.gc.ca/en/location/index.html?coords=60.443,-121.242",
   "Norman Wells" = "https://weather.gc.ca/en/location/index.html?coords=65.282,-126.831",
   "Fort McPherson" = "https://weather.gc.ca/en/location/index.html?coords=67.440,-134.861",
   "Inuvik" = "https://weather.gc.ca/en/location/index.html?coords=68.360,-133.725",
   "Aklavik" = "https://weather.gc.ca/en/location/index.html?coords=68.222,-135.009"
  #"Tuktoyaktuk" = "https://weather.gc.ca/en/location/index.html?coords=69.444,-133.025"
)

# Check PhantomJS -----
# Add PhantomJS to PATH for webshot (weather forecast screenshots)
#phantomjs_path <- paste0(user, "Documents/Modelling/phantomjs/bin")
#Sys.setenv(PATH = paste(phantomjs_path, Sys.getenv("PATH"), sep = ";"))

# test webshot
# for (name in names(Weather_URLs)) {
#   output_file <- paste0(name, "_forecast.png")
#   webshot(Weather_URLs[name], file = output_file, delay = 2)
#   # delay = 2 gives the page time to load the dynamic weather data
# }

#webshot:::phantom_paths()
#webshot::install_phantomjs()

# OPTIONAL troublehsooting on weather forecast
#webshot::is_phantomjs_installed() # checks if PhantomJS is installed and visible in R
# system("where phantomjs") # runs a Windows shell command to find where PhantomJS is on disk
file.exists("C:/Users/jad_saade/Documents/Modelling/phantomjs/bin/phantomjs.exe") # checks if the exe exists

# Confirm webshot sees PhantomJS
#options(webshot.phantomjs = "C:/Users/jad_saade/Documents/Modelling/phantomjs/bin/phantomjs.exe")

# 5.1 View Status of Stations as of NOW -----
# (Not in report)
# to be manually edited to be produced
freshet::generate_station_table(
  report_date = Sys.Date(),
  report_time = format(Sys.time(), "%H:%M")
)

# 5.2 VIEW Water Level change since Last Bulletin -----
water_levels_table <- freshet::WL_change_table(Hydrometric_List, Last_Report)
# you will get warnings for seasonal stations that it wont show the same as complete annual data
print(water_levels_table)
# NOTE: the column "2025 Level (m)" is for showing what the level in 2025 was for the same day back in 2025.

# 6. Generate Breakup Report -----
#Run the report function
tryCatch({
  generate_spring_breakup_report(
    Hydrometric_List = Hydrometric_List,
    output_path = output_path,
    Climate_List = Climate_List,
    climate_start_month = climate_start_month,
    climate_start_day = climate_start_day,
    plot_start_month = plot_start_month,
    plot_start_day = plot_start_day,
    Weather_URLs = Weather_URLs,
    days_back = 2
  )
  message("Report generated successfully at: ", output_path)
}, error = function(e) {
  message("Error generating report: ", e$message)
})

# OPTIONAL Non-automated Method ------
#Non-automated method - good for smaller reports or redoing certain elements
path <- paste0(user, "Documents/NT_Hydrology/Figures/Breakup/")
year <- paste0(lubridate::year(Sys.Date()), "/")
dir.create(paste0(path))
dir.create(paste0(path, year))
dir.create(paste0(path, year, Sys.Date()))
save_path <- paste0(path, year, Sys.Date())

# Run a for loop

# For loop for Climate stations (air temperature at ECCC airport stations)

directory = paste0(user, "Documents/R_Scripts/Packages/nwtclimate/data/")
merged_data = "ECCC_Climate_Data_Merged"
cd_rds <- readRDS(paste0(directory, merged_data))

cd_rds <- readRDS(paste0(data_path, merged_data, ".rds"))


#### a. Temps -----

for(i in Climate_List) {
  tryCatch({

    Temps(site = i,
          ymin = -40,
          ymax = 30,
          start_month = climate_start_month,
          start_day = climate_start_day,
          end_month = lubridate::month(Sys.Date()),
          end_day = lubridate::day(Sys.Date()))

  }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
}


Temps(
  site = "Fort McPherson",
  variable = "mean",
  select_year = 2026,
  start_year = 1991,
  end_year = 2024,
  ymin = -30,
  ymax = 30,
  start_month = 04,
  start_day = 01,
  end_month = 05,
  end_day = 19,
  percentile_plot = T,
  line_colour = "black",
  legend_position = "none",
  line_size = 0.5,
  point_size = 0.5,
  plot_width = 16,
  plot_height = 10,
)


## b. hydro_plot_dayofyear ------

# Hay River
# 10MC003 - Mack (Peel channel) at Aklavik
# 10LC002 - Mack (East Channel) at Inuvik
# 10MC008 - Mack (Middle Channel) Below Raymond Channel

plotly::ggplotly(hydro_plot_dayofyear(station_number = "10MC003",
                     parameter = "levels",
                     historic_max = 2024,
                     #select_year = c(2007, 2008,2015, 2017,2025, 2026),
                     select_year = c(2025, 2026),
                     after_bennett = F,
                     start_month = 05,
                     start_day = 01,
                     end_month = 07,
                     end_day = 01,
                     line_colours = c(
                       "dodgerblue",
                       "blue4"),
                     save = F,
                     file_name = paste0(
                      #"10MA001 PEEL RIVER ABOVE CANYON CREEK")
                       "10MC002 PEEL RIVER ABOVE FORT MCPHERSON")
                       #"07OB001 HAY RIVER NEAR HAY RIVER")
                      #"07OB008 Hay River near Alberta-NWT Boundary)

                     )
)

getwd()

# Run each individual functions below:

## c. Flows() -----
Flows(
  station_number = "07OB001",
  select_years = c(2025, 2026),
  log_scale = F,
  cumulative = F,
  line_colour_1 = "dodgerblue",
  line_colour_2 = "blue4",
  line_colour_3 = "black",
  line_size = 0.5,
  point_size = 0.5,
  plot_height = 10,
  plot_width = 16
  )

## d. levels -----
Levels(
  station_number = "10LD001",
  select_years = c(2025, 2026),
  line_colour_1 = "dodgerblue",
  line_colour_2 = "blue4",
  line_colour_3 = "green4",
  plot_height = 10,
  plot_width = 16,
  GSL_after_1972 = F
  )

test<- Levels(
  station_number = "10LD001",
  select_years = c(2025, 2026),
  line_colour_1 = "dodgerblue",
  line_colour_2 = "blue4",
  line_colour_3 = "green4",
  plot_height = 10,
  plot_width = 16,
  GSL_after_1972 = F

)

plotly::ggplotly(test) %>%
  plotly::ggplotly(tooltip = c("y", "x", "Year"))

p <- plotly::plotly_build(test)

p


## e. Double Level plot -----
#07OB001
#07OB008
#07OB004
#07OB006
#07OC001


# 10FB007: Mack at JMR
# 10FB001: Mack at Fort Prov
# 10GC001: Mack at Simpson

Double_Level_Plot(
  station_number = "10MC003",
  station_title = FALSE,
  start_month = "04",
  start_day = "01",
  end_month = "05",
  end_day = "30",
  legend_position = "none"
)



for(i in Hydrometric_List) {
  tryCatch({
    Double_Level_Plot(
      station_number = i,
      station_title = FALSE,
      start_month = climate_start_month,
      start_day = climate_start_day,
      end_month = lubridate::month(Sys.Date()),
      end_day = lubridate::day(Sys.Date()))

  }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
}


## f. Flow_HighRes() -----
Flows_HighRes(
  station_number = "10OB001",
  previous_days = 20,
  plot_width = 16,
  plot_height = 10,
  start_date = as.Date("2025-07-08"),
  end_date = as.Date("2025-07-13")
)

## g. Levels High Res -----
library(tidyhydat)
library(ggplot2)
library(lubridate)

# Define the point size (required by the geom_point line in your function)
point_size <- 1
plotly::ggplotly(Levels.HighRes2(
  station_number = "07OB001",
  #start_month = "5",
  #end_date = "15"
  y_min = 1,
  y_max = 6,
  plot_width = 18,
  plot_height = 11
  )
)

Levels.HighRes2(station_number = "10LC014",
                y_min = NA,
                y_max = NA,
                plot_width = 18,
                plot_height = 10,
                start_date = as.Date("2026-05-15"),
                end_date = as.Date("2026-05-22"))

test<- Levels.HighRes2(station_number = "07QD007",
                       y_min = NA,
                       y_max = NA,
                       plot_width = 18,
                       plot_height = 10,
                       start_date = as.Date("2026-04-20"),
                       end_date = as.Date("2026-05-12"))

plotly::ggplotly(test) %>%
  plotly::ggplotly(tooltip = c("y", "x", "Year"))

p <- plotly::plotly_build(test)

p

## a. airTempHighRes -----
AirTemp_HighRes(
  station_number = "10ED001",
  previous_days = 15
)

# Hydro_plot ------
#"10EB001", # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS      (Level and Flow)
#"10ED001", # LIARD RIVER AT FORT LIARD                     (Level and Flow)
#"10ED002", # LIARD RIVER NEAR THE MOUTH                    (Level and Flow)
#"10BE001", # LIARD RIVER AT LOWER CROSSING                     (Level and Flow)
#"10AA001", # LIARD RIVER AT UPPER CROSSING                    (Level and Flow)
#"10da001", # PETITOR RIVER BELOW HIGHWAY NO. 7                    (Level and Flow)

hydro_plot_dayofyear(station_number = "10MC002",
                     parameter = "level",
                     historic_max = 2024,
                     select_year = c(2010, 2013, 2026),
                     #select_year = c(2002, 2003, 2004, 2005, 2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013),
                     after_bennett = F,
                     # start_month = 5,
                     # start_day = 10,
                     # end_month = 6,
                     # end_day = 15,
                     line_colours = c(
                       "dodgerblue",
                       "blue4"),
                     save = F,
                     file_name = paste0(
                       "10ED001 LIARD RIVER AT FORT LIARD")
                       #"10ED002 LIARD RIVER NEAR THE MOUTH)
                     #"10EB001 SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS)
                     )

Peel <- hydro_calc_daily(station_number = "10MC002",
                         parameter = "level",
                         start_date = "2002-01-01",
                         end_date = Sys.Date())

colnames(Peel)

Peel_arranged <- Peel %>%
  dplyr::group_by(CalendarYear) %>%
  dplyr::slice_max(order_by = Value, n = 1, with_ties = FALSE) %>%
  dplyr::arrange(Value)

Peel_arranged
Peel_arranged<- Peel%>%
  dplyr::group_by(CalendarYear)%>%
  #mutate(Annual_Max = max(Value, na.rm = TRUE))%>%
  dplyr::summarise(Annual_Max = max(Value, na.rm = TRUE))%>%
  dplyr::arrange(Annual_Max)

Peel_arranged
.libPaths()

hydro_plot_dayofyear(station_number = "10FB007",
                     parameter = "level",
                     historic_max = 2024,
                     #select_year = c(2003, 2006, 2010, 2025, 2026),
                     select_year = c(2023, 2024, 2025, 2026),
                     after_bennett = F,
                     # start_month = 9,
                     # start_day = 01,
                     # end_month = 12,
                     # end_day = 30,
                     line_colours = c(
                       "dodgerblue",
                       "blue4"),
                     save = F,
                     #file_name = paste0(
                      # "10ED001 LIARD RIVER AT FORT LIARD-MarToJune")
                     #"10ED002 LIARD RIVER NEAR THE MOUTH)
                     #"10EB001 SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS)

                     )



# Hay

#"07OB001", # HAY RIVER NEAR HAY RIVER                      (Level and Flow)
#"07OB008", # Hay River near Alberta-NWT Boundary           (Level and Flow)

hydro_plot_dayofyear(station_number = "07QD007",
                     parameter = "level",
                     historic_max = 2024,
                     #select_year = c(2006, 2008,2022, 2023, 2024, 2025, 2026),
                     select_year = c(2025, 2026),
                     after_bennett = F,
                     #start_month = 10,
                     #start_day = 01,
                     #end_month = 11,
                     #end_day = 30,
                     line_colours = c(
                       "dodgerblue",
                       "blue4"),
                     save = F,
                     file_name = paste0(
                       #"10CD001 MUSKWA RIVER NEAR FORT NELSON")
                       #"10ED001 LIARD RIVER AT FORT LIARD")
                       #"10ED002 LIARD RIVER NEAR THE MOUTH)
                       #"07NB001 SLAVE RIVER AT FITZGERALD)
                       "07OB001 HAY RIVER NEAR HAY RIVER")
                     #"07OB008 Hay River near Alberta-NWT Boundary)
                     #"10EB001 SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS)
                     #"10FB006 MACKENZIE RIVER AT STRONG POINT)
                     #"10GC001 MACKENZIE RIVER AT FORT SIMPSON)

)


# Mack
#"10FB006", # MACKENZIE RIVER AT STRONG POINT               (Level and Flow)
#"10GC001", # MACKENZIE RIVER AT FORT SIMPSON               (Level and Flow)



plotly::ggplotly(hydro_plot_dayofyear(station_number = "07OB001",
                                      parameter = "level",
                                      historic_max = 2024,
                                      select_year = c(2025, 2026),
                                      after_bennett = F,
                                      # start_month = 10,
                                      # start_day = 01,
                                      # end_month = 11,
                                      # end_day = 30,
                                      line_colours = c(
                                        "dodgerblue",
                                        "blue4"),
                                      #save = T,
                                      file_name = paste0("10ED001 LIARD RIVER AT FORT LIARD")
                                      #"10ED002 LIARD RIVER NEAR THE MOUTH
                                      #"07NB001 SLAVE RIVER AT FITZGERALD
                                      #"07OB001 HAY RIVER NEAR HAY RIVER
                                      #"07OB008 Hay River near Alberta-NWT Boundary
                                      #"10EB001 SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
                                      #"10FB006 MACKENZIE RIVER AT STRONG POINT
                                      #"10GC001 MACKENZIE RIVER AT FORT SIMPSON


)
)

# clim_calc_daily -----
# Example ----
Inuvik_temp <-clim_calc_daily( site = "Inuvik",
                                 parameter = "temp",
                                 start_year = 1950,
                                 end_year = 2025,
                                 select_year = 2026,
                                 water_year_start = 1)

Inuvik_temp%>%
  dplyr::filter(Date > "2026-05-16")

Inuvik_precip <-clim_calc_daily( site = "Inuvik",
                           parameter = "precip",
                           start_year = 1950,
                           end_year = 2025,
                           select_year = 2026,
                           water_year_start = 1)

Inuvik_precip%>%
  dplyr::filter(Date > "2026-05-16")



for(i in Hydrometric_List) {
  tryCatch({
    # if(i == "07NB001") {
    #   hydro_plot_dayofyear(
    #     parameter = "Flow",
    #     select_years = c(2025, 2026),
    #     station_number = i,
    #     after_bennett = T,
    #     save = T,
    #     line_colours = c("dodgerblue", "blue4","green4", "red4", "purple4", "yellow4"),
    #     file_name = paste0(i, " Flow"))
    # } else {
    #   hydro_plot_dayofyear(
    # parameter = "Flow",
    # select_years = c(2025, 2026),
    # station_number = i,
    # save = T,
    # file_name = paste0(i, " Flow"))
    # }
    # if(i == "07SB001") {
    #   hydro_plot_dayofyear(
    #     parameter = "Level",
    #     select_years = c(2025, 2026),
    #     station_number = i,
    #     after_bennett = T,
    #     save = T,
    #     line_colours = c("dodgerblue", "blue4","green4", "red4", "purple4", "yellow4"),
    #     file_name = paste0(i, " Level"))
    # } else {
    #   hydro_plot_dayofyear(
    #     parameter = "Level",
    #     select_years = c(2025, 2026),
    #     station_number = i,
    #     save = T,
    #     line_colours = c("dodgerblue", "blue4","green4", "red4", "purple4", "yellow4"),
    #     file_name = paste0(i, " Level"))
    # }

    Double_Level_Plot(
      station_number = i,
      station_title = FALSE,
      start_month = climate_start_month,
      start_day = climate_start_day,
      end_month = lubridate::month(Sys.Date()),
      end_day = lubridate::day(Sys.Date()))

  }, error=function(e){cat("ERROR :",conditionMessage(e), "\n")})
}
