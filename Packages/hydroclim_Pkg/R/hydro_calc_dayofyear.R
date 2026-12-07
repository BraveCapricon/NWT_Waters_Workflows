#' hydro_calc_dayofyear
#'
#' This function does the following:
#' 1) Retrieves daily streamflow data from hydro_calc_daily() for the select_years() specified
#'  i.e., filters the daily time series from hydro_calc_daily() to the years specified in hydro_calc_dayofyear()
#' 2) Filters the period of record (optionally after the Bennett Dam).
#' 3) Calculates long-term daily statistics (min, max, percentiles, etc.) for each day of year across all historic years.
#' 4) Joins those long-term stats with the selected analysis years (e.g., the current water year).
#' 5) Returns a tidy table ready for plotting or comparison.
#'
#' @param station_number Character. WSC station number.
#' @param parameter Character. `"flow"` or `"level"`.
#' @param select_years Numeric vector of years to return.
#' @param water_year_start Integer month (1-12) the water year starts in.
#' @param after_bennett Logical. If `TRUE`, statistics use 1972 onwards only
#'   (post-Bennett Dam regulation).
#' @param historic_min,historic_max First / last year used for the historic
#'   statistics (`NA` = whole record).
#' @param start_date First date of daily data read (passed to
#'   [hydro_calc_daily()]); default `"1970-01-01"` as before. Use
#'   `"1900-01-01"` for the full period of record.
#' @return A tibble of the daily values
#' @export


hydro_calc_dayofyear <- function(
  station_number = "07OB001",
  parameter = "flow",
  select_years = lubridate::year(Sys.Date()),
  water_year_start = 1, # define water year to start in January (Jan 1)
  after_bennett = FALSE,
  historic_min = NA,
  historic_max = NA,
  start_date = "1970-01-01"
)

{

  if(lubridate::year(Sys.Date() - 548) > max(select_years)) {
    realtime_dl = F
  } else {
    realtime_dl = T
  }

  data <- hydro_calc_daily(
    station_number = station_number,
    parameter = parameter,
    start_date = start_date,
    realtime_dl = realtime_dl
  )

  # Filter for known outliers
  data <- hydro_filter(station_number = station_number,
                       x = data) #ER added - line to filter hydrometric records

  # Filter for selected years if gauge is impacted by Bennett Dam (e.g., GSL gauges or Slave/Peace/Athabasca)

  if(after_bennett == T) {
    # Force the historic_min to 1972
    # Bennett Dam construction was completed in 1967,
    # but it took a few years for regulated flow to stabilize,
    # so skip transition years 1968-1971 (unstable flow due to reservoir filling)
    historic_min = 1972
  }

  # Filter the daily dataset down to the specified min/max years
  # NOTE - : If you call the function with default settings (historic_min = NA, historic_max = NA), the filter simply keeps 100% of your historical record
  stat_data <- dplyr::filter(data,
                             # lower limit for stats range
                             WaterYear >= ifelse(is.na(historic_min), #If historic_min is missing (NA): It uses min(WaterYear) (the very first/earliest year available in your dataset)
                                                 min(WaterYear),
                                                 historic_min) &
                               # upper limit for stats range
                               WaterYear <= ifelse(is.na(historic_max),
                                                   max(WaterYear),
                                                   historic_max))



  # Calculate annual statistics
  stat_data <- dplyr::reframe(dplyr::group_by(stat_data, STATION_NUMBER, DayofYear),
                              Max = max(Value, na.rm = T),
                              Min = min(Value, na.rm = T),
                              Median = median(Value, na.rm = T),
                              Mean = mean(Value, na.rm = T),
                              P95 = quantile(Value, 0.95, na.rm = T),
                              P90 = quantile(Value, 0.90, na.rm = T),
                              P75 = quantile(Value, 0.75, na.rm = T),
                              P50 = quantile(Value, 0.50, na.rm = T),
                              P25 = quantile(Value, 0.25, na.rm = T),
                              P10 = quantile(Value, 0.10, na.rm = T),
                              P05 = quantile(Value, 0.05, na.rm = T))

  # Filter analysis_data to select_years argument

  select_analysis_data <- dplyr::filter(data, WaterYear %in% select_years)

  daily_stats <- base::merge(select_analysis_data, stat_data, by = c("DayofYear", "STATION_NUMBER"))
  daily_stats <- dplyr::arrange(daily_stats, Date, STATION_NUMBER, DayofYear)
  daily_stats <- dplyr::rename(daily_stats, Year = WaterYear)
  daily_stats <- dplyr::select(daily_stats, -c("CalendarYear", "Month", "MonthName"))

  dplyr::as_tibble(daily_stats)

}

# Example Run

#
# Hay_2023<- hydro_calc_dayofyear(
#   station_number   = "07OB001",
#   parameter        = "flow",      # Daily discharge (m³/s)
#   water_year_start = 1,           # Start in January
#   after_bennett    = FALSE,       # Use full record
#   #select_years = 2023,
#   historic_min     = NA,
#   historic_max     = 2022         # Use data up to 2022 for the historic baseline
# )
# #
# Hay_2023

#
# write.csv(Hay_2023, "Hay_2023.csv", row.names = FALSE)
