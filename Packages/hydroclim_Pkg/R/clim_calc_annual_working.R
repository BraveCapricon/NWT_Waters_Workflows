#' clim_calc_annual_working
#'
#' Working version of [clim_calc_annual()] with a `months` filter (uses
#' [clim_calc_daily_working()]).
#'
#' @inheritParams clim_calc_daily_working
#' @return A tibble of annual climate data
#' @export

# Function to export monthly climate data

clim_calc_annual_working <- function(
    site = "Fort Smith",
    parameter = "precip",
    start_year = 1950,
    end_year = 2024,
    select_year = lubridate::year(Sys.Date()),
    water_year_start = 1,
    months = c(1:12)
)
  
{
  # Define variables
  parameter <- clim_parameter(parameter = parameter)[[1]]
  param_operator <- clim_parameter(parameter = parameter)[[5]]
  
  # Gather data 
  data <- clim_calc_daily_working(
    site = site,
    parameter = parameter,
    start_year = start_year,
    end_year = end_year,
    select_year = select_year,
    water_year_start = water_year_start,
    months = months
  )
  
  # Summarize data
  summary_data <- dplyr::reframe(dplyr::group_by(data, Site, Parameter, WaterYear),
                                 Value = param_operator(Value, na.rm = T),
                                 lat = mean(lat, na.rm=T),
                                 lon = mean(lon, na.rm=T),
                                 MissingDays = sum(Count))
  summary_data <- dplyr::rename(summary_data, Year = WaterYear)
  
  dplyr::as_tibble(summary_data)
  
}

