#' clim_compile_daily_working
#'
#' Working version of [clim_compile_daily()] with a `months` filter.
#'
#' @inheritParams clim_compile_daily
#' @param months Integer vector of months to keep.
#' @return A tibble of daily climate data
#' @export


clim_compile_daily_working <- function(
    site,
    parameter,
    start_year = 1950,
    end_year = 2020,
    select_year = NA,
    months = c(1:12)
)

{

  # Import data locally
  data <- read_climate_data() # (was: readRDS(paste0(data_path, merged_data, ".rds")))

  # Define variables
  parameter <- clim_parameter(parameter = parameter)[[1]]

  # Create vector of years
  if(!is.na(select_year) & !select_year %in% c(start_year:end_year)) {
    years <- as.numeric(c(start_year:end_year, select_year))
  } else {
    years <- c(start_year:end_year)
  }

  # Add SWE or rain column if necessary
  if(parameter == "SWE") {
    data <- dplyr::mutate(data, SWE = ifelse(mean_temp >= 0, 0, total_precip))
  } else if(parameter == "rain") {
    data <- dplyr::mutate(data, rain = ifelse(mean_temp < 0, 0, total_precip))
  }

  # Filter to parameter and site
  data <- dplyr::select(data, date, year, month, merged_name, lat, lon, dplyr::all_of(parameter[[1]]))
  data <- dplyr::filter(data, year %in% years, merged_name %in% site, month %in% months) #ER - added month in months

  # Change column names
  data <- dplyr::rename(data, Date = date, Site = merged_name, Value = parameter[[1]])

  dplyr::as_tibble(data)


}

# #testing above
# test <- clim_compile_daily_working(
#     site = "Yellowknife",
#     parameter = "temp", #"SWE"
#     start_year = 1950,
#     end_year = 2024,
#     select_year = 2024,
#     months = c(1:12)
# )
#
# test
