#' clim_calc_monthly
#'
#' Returns monthly values of selected climate data
#'
#' @inheritParams clim_calc_daily
#' @param water_year Logical. Group by water year (`TRUE`) or calendar year.
#' @return A tibble of monthly climate data
#' @export

# Function to export monthly climate data

clim_calc_monthly <- function(
    site,
    parameter,
    start_year,
    end_year,
    select_year,
    water_year_start,
    water_year
)

{

  # Define variables
  parameter <- clim_parameter(parameter = parameter)[[1]]
  param_operator <- clim_parameter(parameter = parameter)[[5]]

  # Gather data
  summary_data <- clim_calc_daily(
    site = site,
    parameter = parameter,
    start_year = start_year,
    end_year = end_year,
    select_year = select_year,
    water_year_start = water_year_start
  )

  # ADDED by Jad so no data from future months years are displayed

  current_year  <- as.numeric(format(Sys.Date(), "%Y"))
  current_month <- as.numeric(format(Sys.Date(), "%m"))

  summary_data <- summary_data %>%
    dplyr::filter(CalendarYear < current_year |
                    (CalendarYear == current_year & Month <= current_month))


  # Summarize data
  if(water_year == F){

    # Groups rows that share the combination of month/site/parameter/CalendarYear/WaterYear/Month/MonthName
    # reframe() creates 1 summarized row per group
    # parameter_operator() in dependencies_functions script in nwtclimate package applies the math (sum for precip, mean for temp)
    # number of missing days is also counted for every month


    summary_data <- dplyr::reframe(dplyr::group_by(summary_data, Site, Parameter, CalendarYear, WaterYear, Month, MonthName),
                                 Value = param_operator(Value, na.rm = T), # ignore missing days and sum what’s available.
                                 MissingDays = sum(Count))
    summary_data <- dplyr::rename(summary_data, Year = CalendarYear) # rename for simplicity

    dplyr::as_tibble(summary_data)}

  # if water_year = TRUE, same logic as above, but
  # instead of grouping by CalendarYear, it groups by WaterYear

  else {summary_data <- dplyr::reframe(dplyr::group_by(summary_data, Site, Parameter, WaterYear, Month, MonthName),
                                       Value = param_operator(Value, na.rm = T),
                                       MissingDays = sum(Count))
  summary_data <- dplyr::rename(summary_data, Year = WaterYear)

  dplyr::as_tibble(summary_data)}

}
#
# check<-clim_calc_monthly(
#   site = "Hay River",
#   parameter = "precip",
#   start_year = 1900,
#   select_year = 2026,
#   end_year = 2026,
#   water_year_start = 10, # changed was 10 (October)
#   water_year = F
#   #water_year_end = 3 # changed, was 3 (March)
#   )

