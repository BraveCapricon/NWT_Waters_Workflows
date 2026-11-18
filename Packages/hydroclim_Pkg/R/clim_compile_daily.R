#' clim_compile_daily
#'
#' Returns daily values of selected climate data from the merged climate file
#' (see [hydroclim_set_climate_data()]).
#'
#' @param site Character. Community name(s) (`merged_name` in the climate data).
#' @param parameter Character. Climate parameter (see [clim_parameter()]).
#' @param start_year,end_year First / last year of the historic period.
#' @param select_year Optional extra year to include (e.g. the current year).
#' @return A tibble of daily climate data
#' @export


clim_compile_daily <- function(
    site,
    parameter,
    start_year = 1950,
    end_year = 2020,
    select_year = NA
)

{

  # Import data locally
  # (was: readRDS(paste0(data_path, merged_data, ".rds")) - now set once with
  # hydroclim_set_climate_data() and cached in memory)
  data <- read_climate_data()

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
  data <- dplyr::select(data, date, year, merged_name, lat, lon, dplyr::all_of(parameter[[1]]))
  data <- dplyr::filter(data, year %in% years, merged_name %in% site)

  # Change column names
  data <- dplyr::rename(data, Date = date, Site = merged_name, Value = parameter[[1]])

  dplyr::as_tibble(data)


}

# Example
# a <- clim_compile_daily(site = "Fort Simpson",
#     parameter ="precip",
#     start_year = 1950,
#     end_year = 2020,
#     select_year = NA)
