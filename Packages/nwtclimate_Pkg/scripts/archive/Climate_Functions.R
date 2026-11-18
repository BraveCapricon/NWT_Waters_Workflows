###################################################################################################

# Call all functions from other worksheets into active environment

# Define file paths

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), ".CORP", "/Documents/")
wf_path <- paste0(user, "R_Scripts/Functions/Workflows/")

# Call in source functions

source(paste0(wf_path, "nwtclimate_functions.R"))

###################################################################################################

# Run function to update climate data

source(paste0(wf_path, "update_climate.R"))

# Added by MA : ----------------------------------------------------
clim_plot_timeseries(
  site = c("Peace River"),
  parameter = "rain",
  start_year = "2003",
  end_year = "2010",
  select_year = NA,
  water_year_start = 1,
  zoom_x = c(as.Date("2008-10-01"), as.Date("2008-12-01")), #c(as.Date("yyyy-mm-dd"), as.Date("yyyy-mm-dd")) or NULL
  zoom_y = NULL # c(min y value, max y value) or NULL
)


###################################################################################################


#"06KB003", # DUBAWNT RIVER ABOVE DUBAWNT LAKE
#"07NB001", # SLAVE RIVER AT FITZGERALD
#"07OB001", # HAY RIVER NEAR HAY RIVER
#"07OB008", # Hay River near Alberta/NWT Boundary
#"07OB002", # GREAT SLAVE LAKE AT HAY RIVER
#"07QD007", # TALTSON RIVER BELOW HYDRO DAM
#"07RD001", # LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE
#"07SA002", # SNARE RIVER BELOW GHOST RIVER
#"07SB001", # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
#"07SB010", # CAMERON RIVER BELOW REID LAKE
#"07SB014", #PROSPEROUS LAKE NEAR MCKEEKAN BAY
#"07SB017", # PRELUDE LAKE NEAR YELLOWKNIFE
#"07TA001", # LA MATRE RIVER BELOW OUTLET OF LAC LA MARTRE
#"10EB001", # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
#"10ED001", # LIARD RIVER NEAR THE MOUTH
#"10ED002", # LIARD RIVER NEAR THE MOUTH
#"10FB006", # MACKENZIE RIVER AT STRONG POINT
#"10GC001", # MACKENZIE RIVER AT FORT SIMPSON
#"10JC003", # GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE
#"10JE002", # GREAT BEAR LAKE AT HORNBY BAY
#"10KA001", # MACKENZIE RIVER AT NORMAN WELLS
#"10LA002", # ARCTIC RED RIVER NEAR THE MOUTH
#"10LC002", # MACKENZIE RIVER (EAST CHANNEL) AT INUVIK
#"10LC014", # MACKENZIE RIVER AT ARCTIC RED RIVER
#"10MC002", # PEEL RIVER ABOVE FORT MCPHERSON
#"10MC003", # MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK
#"10PA001"  # COPPERMINE RIVER BELOW DESTEFFANY LAKE



interactive <- hydro_plot_dayofyear_working(
  station_number = "07DA001",
  parameter = "flow",
  select_years = c(2023, 2024, 2025),
  after_bennett = FALSE,
  historic_min = NA,
  historic_max = 2021,
  water_year_start = 1,
  historic = TRUE,
  log_scale = FALSE,
  start_month = 01,
  start_day = 01,
  end_month = 12,
  end_day = 31,
  line_colours = c("dodgerblue",
                   #"blue4",
                   "green4",
                   "red4",
                   "purple4",
                   "yellow4"),
  legend_position = "top",
  line_size = 0.5,
  point_size = 0,
  legend_text_size = 8,
  y_min = NA,
  y_max = NA,
  save = TRUE,
  plot_width = 18,
  plot_height = 11,
  dpi = 900,
  file_name = "Default hydrometric plot",
  extension = "png",
  horizontal_line = F,
  hline_height = NA,
  interactive = T,
  y_axis_title = "Discharge (m3 s-1)", #take this out for non-plotly plots = "Discharge (m3 s-1)",
  title.size = 14)

plot<-plotly::ggplotly(interactive, tooltip = c("y", "x", "colour", "ymin", "ymax", "yintercept"))

plot <- plotly::plotly_build(plot)

plot



###################################################################################################

interactive <- hydro_plot_dayofyear_working(
  station_number = "07NB001", # 07SB001 - GSL at Yellowknife; 07OB002 - GSL at Hay River
  parameter = "level",
  select_years = c(2023, 2024, 2025),
  after_bennett = T, # update
  historic_min = NA,
  historic_max = 2022,
  water_year_start = 1,
  historic = TRUE,
  log_scale = FALSE,
  start_month = 01,
  start_day = 01,
  end_month = 12,
  end_day = 31,
  line_colours = c("dodgerblue",
                   #"blue4",
                   "green4",
                   "red4",
                   "purple4",
                   "yellow4"),
  legend_position = "top",
  line_size = 0.5,
  point_size = 0,
  legend_text_size = 8,
  y_min = NA,
  y_max = NA,
  save = TRUE,
  plot_width = 18,
  plot_height = 11,
  dpi = 900,
  file_name = "Default hydrometric plot",
  extension = "png",
  horizontal_line = F,
  hline_height = NA,
  interactive = T,
  y_axis_title = "Water Level (m)" ,
  title.size = 14)

plot<-plotly::ggplotly(interactive, tooltip = c("y", "x", "colour", "ymin", "ymax", "yintercept"))

plot <- plotly::plotly_build(plot)

plot

###################################################################################################

test<-clim_plot_monthly_working(
  site = "Mackenzie",
  parameter = "precip",
  select_year = 2025,
  water_year_start = 10,
  water_year_end = 3,
  start_year = 1950,
  end_year = 2025,
  max_missing_days = 3,
  y_min = NA,
  y_max = NA,
  select_year_point_size = 2,
  historic_point_size = 1,
  legend_position = c(0.5, 0.95),
  save = TRUE,
  plot_width = 18,
  plot_height = 11,
  dpi = 900,
  file_name = "FS Temp",
  extension = "png",
  water_year = TRUE
)


plotly::ggplotly(test) %>%
  plotly::ggplotly(tooltip = c("y", "x", "Year"))

p <- plotly::plotly_build(test)

p$x$data[1] <- lapply(p$x$data[1], FUN = function(x){
  x$marker = list(opacity = 0)
  return(x)
})

p
###################################################################################################


test<-clim_plot_to_date_working(
  #site = c("Hay River", "Fort St John", "Fort Nelson", "Peace River", "High Level", "Fort Simpson"),
  site = c("Fort Smith", "Hay River",  "Fort Simpson","Yellowknife","Norman Wells", "Inuvik"),
  #site = c("Fort Nelson", "High Level", "Hay River"),
  #site = c("Mackenzie", "Fort St John", "Peace River", "High Level",  "Athabasca", "Fort McMurray", "Fort Chipewyan", "Fort Smith"),
  #site = c("Fort Liard", "Fort Nelson", "Fort Simpson", "Watson Lake"),
  parameter = "total_precip",
  select_year = 2025, 
  water_year_start = 10,
  end_date = "2025-01-16", 
  max_missing_days = 10, 
  y_min = 0,
  y_max = 400,
  legend_position = c(0.5, 0.99),
  save = T,
  file_name = paste0("All Total precip Slave", report_date), 
  extension = "png",
  water_year = T,
  plot_width = 20, #usually 16
  plot_height = 10, #usually 10
)


plotly::ggplotly(test) %>%
  plotly::ggplotly(tooltip = c("y", "x", "Year"))

p <- plotly::plotly_build(test)

p$x$data[1] <- lapply(p$x$data[1], FUN = function(x){
  x$marker = list(opacity = 0)
  return(x)
})

p
###################################################################################################


test<-clim_plot_to_date_working(
  #site = c("Hay River", "Fort St John", "Fort Nelson", "Peace River", "High Level", "Fort Simpson"),
  #site = c("Fort Smith", "Hay River",  "Fort Simpson","Yellowknife","Norman Wells", "Inuvik"),
  #site = c("Fort Nelson", "High Level", "Hay River"),
  site = c("Mackenzie", "Fort St John", "Peace River", "High Level",  "Athabasca", "Fort McMurray", "Fort Chipewyan", "Fort Smith"),
  #site = c("Fort Liard", "Fort Nelson", "Fort Simpson", "Watson Lake"),
  parameter = "total_precip",
  select_year = 2025, 
  water_year_start = 10,
  end_date = "2025-01-20", 
  max_missing_days = 10, 
  y_min = 0,
  y_max = 400,
  legend_position = c(0.5, 0.99),
  save = T,
  file_name = paste0("All Total precip Slave", report_date), 
  extension = "png",
  water_year = T,
  plot_width = 20, #usually 16
  plot_height = 10, #usually 10
)


plotly::ggplotly(test) %>%
  plotly::ggplotly(tooltip = c("y", "x", "Year"))

p <- plotly::plotly_build(test)

p$x$data[1] <- lapply(p$x$data[1], FUN = function(x){
  x$marker = list(opacity = 0)
  return(x)
})

p
###################################################################################################

test <- clim_plot_annual(
  site = c("Hay River", "Fort Smith", "Yellowknife"),
  parameter = "swe",
  select_year = 2023,
  water_year_start = 10,
  start_year = 2021,
  end_year = 2024,
  max_missing_days = 5,
  y_min = NA,
  y_max = NA,
  select_year_point_size = 2,
  historic_point_size = 1,
  legend_position = c(0.1, 0.95),
  save = FALSE,
  plot_width = 18,
  plot_height = 11,
  dpi = 900,
  file_name = "FC Precip",
  extension = "png"
)

plotly::ggplotly(test) %>%
  plotly::ggplotly(tooltip = c("y", "x", "Year"))

###################################################################################################

clim_plot_to_date(
    site = c("Fort Smith", "Hay River", "Yellowknife", "Norman Wells", "Fort Simpson", "Inuvik"),
    parameter = "SWE",
    select_year = lubridate::year(Sys.Date()),
    water_year_start = 10,
    start_year = 1950,
    end_year = 2024,
    end_date = Sys.Date(),
    max_missing_days = 10,
    y_min = 0,
    y_max = 350,
    select_year_point_size = 2,
    historic_point_size = 1,
    legend_position = c(0.1, 0.95),
    save = T,
    plot_width = 16,
    plot_height = 10,
    dpi = 900,
    file_name = "SWE 2024",
    extension = "png"
)

###################################################################################################

clim_calc_annual(
    site = "Fort Smith",
    parameter = "rain",
    start_year = 1950,
    end_year = 2024,
    #select_year = lubridate::year(Sys.Date()),
    water_year_start = 10
)

clim_calc_monthly(
  site = "Fort Smith",
  parameter = "rain",
  start_year = 1950,
  end_year = 2024,
  #select_year = lubridate::year(Sys.Date()),
  water_year_start = 1
)


###################################################################################################

# Run function to generate plots for Infrastructure

# INF_plots(
#   select_years = c(2023),
#   historic_max = 2022
# )
#
# df <- tidyhydat::hy_daily_flows(station_number = "07OB001") %>%
#   dplyr::group_by(lubridate::year(Date)) %>%
#   dplyr::summarize(Annual = mean(Value))
#
# df <- df %>%
#   dplyr::summarize(Total = mean(Annual, na.rm = T))


###################################################################################################



