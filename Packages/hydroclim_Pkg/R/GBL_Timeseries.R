# Great Bear Lake time series (was a stand-alone script added by JS:
# "Create GBL daily timeseries"). Uses hydro_plot_timeseries() in GSL_Timeseries.R.

#' Great Bear Lake level time series
#'
#' Daily water level of Great Bear Lake at Hornby Bay (10JE002) since 1983.
#' Saves `GBL_Timeseries_since1983_<today>.png`.
#'
#' @inheritParams hydro_plot_timeseries
#' @param ... Other arguments passed to [hydro_plot_timeseries()].
#' @return A ggplot object.
#' @export
GBL_Timeseries <- function(
    station_number = "10JE002",
    start_date = "1983-01-01",
    file_name = paste0("GBL_Timeseries_since1983_", Sys.Date()),
    ...
)
{
  hydro_plot_timeseries(station_number = station_number,
                        start_date = start_date,
                        parameter = "level",
                        file_name = file_name,
                        ...)
}
