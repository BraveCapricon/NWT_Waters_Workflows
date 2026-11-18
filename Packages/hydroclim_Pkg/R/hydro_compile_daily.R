#' hydro_compile_daily
#'
#' Returns daily values of selected hydrometric data. Combines final (HYDAT,
#' via `tidyhydat::hy_daily()`) data with provisional real-time data
#' (`tidyhydat::realtime_ws()`, aggregated to daily means) after the end of
#' the HYDAT record.
#'
#' @param station_number Character. WSC station number, e.g. `"07OB001"`.
#' @param parameter Character. `"flow"` or `"level"` (see [hydro_parameter()]).
#' @param start_date Start date (`"YYYY-MM-DD"`).
#' @param end_date End date (default today).
#' @param timezone Time zone used to aggregate real-time data to days.
#' @param realtime_dl Logical. Download real-time data after the HYDAT record?
#' @return A tibble of the daily values
#' @export

# Function to export daily hydrometric data
# This function will create two dataframes:
# 1) a historic dataframe (accessed from tidyhydat)
# 2) a realtime dataframe (accessed from tidyhydat.ws)

hydro_compile_daily <- function(
    station_number,
    parameter,
    start_date = "1900-01-01",
    end_date = Sys.Date(),
    timezone = "America/Edmonton",
    realtime_dl = T
    )

{

  # Define variables

  parameter <- hydro_parameter(parameter = parameter)[[1]]
  parameter.num <- hydro_parameter(parameter = parameter)[[2]]

 # 1. Get historic data

  end.data.final <- tidyhydat::hy_daily(station_number = station_number)
  end.data.final <- dplyr::filter(end.data.final, Parameter == parameter)
  end.data.final <- as.Date(max(end.data.final$Date))

  if(start_date <= end.data.final) {
    data.final <- tidyhydat::hy_daily(station_number = station_number,
                                      start_date = start_date,
                                      end_date = end_date)
    data.final <- dplyr::filter(data.final, Parameter == parameter)
    data.final <- dplyr::mutate(data.final, Data_Type = "Final")
  } else {
    data.final <- data.frame()
  }

  # 2. Download real time data if needed

  if(end_date > max(data.final$Date) & realtime_dl == T) {

    suppressWarnings(
      data.realtime <- tidyhydat::realtime_ws(
        station_number = station_number,
        parameters = as.numeric(parameter.num),
        start_date = max(data.final$Date) + 1,
        end_date = end_date)
    )

    # Convert UTC to timezone (default is system timezone)
    data.realtime <- lubridate::with_tz(data.realtime, tzone = paste(timezone))
    data.realtime <- dplyr::rename(data.realtime, "Date_Time" = "Date")

    # Aggregate data as daily means and identify that data are provisional
    data.realtime <- dplyr::mutate(data.realtime, Date = as.Date(Date_Time))
    data.realtime <- dplyr::reframe(dplyr::group_by(data.realtime, Date),
                                    Value = mean(Value))
    data.realtime <- dplyr::mutate(data.realtime,
                                   STATION_NUMBER = station_number,
                                   Parameter = parameter,
                                   Symbol = NA,
                                   Data_Type = "Provisional")

    data <- dplyr::bind_rows(data.final, data.realtime)

  } else {
    data <- data.final
  }

}


# a <- hydro_compile_daily(
#     station_number = "10QC002",
#     parameter = "level",
#     start_date = "1900-01-01",
#     end_date = Sys.Date(),
#     timezone = "America/Edmonton",
#     realtime_dl = T
# )

# for historic data
#tail(tidyhydat::hy_daily(station_number = "07QC002"))

# for "realtime" data stored in ECCC web service (can reach up to 18 months before today's date)
# tail(tidyhydat::realtime_ws(
#   station_number = "07QC002",
#   parameters = c(3,6), # 3 is for daily mean (level), 6 is for daily discharge (flow)
#   start_date = Sys.Date() - lubridate::days(90),
#   end_date = Sys.Date()
# ))

#parameters <- tidyhydat::param_id

## Download from multiple provinces for last 30 days (stored in MSC data mart)
# realtime_dd(station_number = c("01CD005", "08MF005"))

