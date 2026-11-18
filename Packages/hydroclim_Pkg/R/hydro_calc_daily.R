#' hydro_calc_daily
#'
#' Calculates daily values of hydrometric data, along with summary stats for each day of year
#' This function does 3 things:
#' 1) Loads and prepares daily hydrometric data for a station,
#' 2) formats it by water year and day-of-year,
#' 3) returns it as a tidy tibble ready for analysis or plotting
#'
#' @inheritParams hydro_compile_daily
#' @param water_year_start Integer month (1-12) the water year starts in.
#' @return A tibble of the daily values
#' @export

# Function to plot hydrometric data

hydro_calc_daily <- function(
  station_number,
  parameter,
  water_year_start = 1,
  start_date = "1970-01-01",
  end_date = Sys.Date(),
  timezone = "America/Edmonton",
  realtime_dl = T
  )

{

  data <- hydro_compile_daily(
    station_number = station_number,
    parameter = parameter,
    start_date = start_date,
    end_date = end_date,
    timezone = timezone,
    realtime_dl = realtime_dl
  )

  analysis_data <- analysis_prep(data = data,
                             water_year_start = water_year_start)

  # Remove Feb. 29 data
  analysis_data <- analysis_data[!(format(analysis_data$Date,"%m") == "02" & format(analysis_data$Date, "%d") == "29"), , drop = FALSE]

  # Change DayofYear column to account for no Feb. 29 data
  analysis_data <- dplyr::mutate(dplyr::group_by(analysis_data, WaterYear),
                             DayofYear = c(1:365))

  # Stop if all data is NA
  no_values_error(analysis_data$Value)

  dplyr::as_tibble(analysis_data)

}

# Example ----
# Fort_Liard_River <- hydro_calc_daily(
#   station_number = "10QC002",
#   parameter = "Flow",
#   #water_year_start = 1,
#   start_date = "2010-01-01",
#   #end_date =  "2022-12-30",
#   end_date = Sys.Date(),
#   timezone = "America/Edmonton",
#   realtime_dl = TRUE               # disable realtime; use HYDAT only
# )

