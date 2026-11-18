# Lake level time series (was a stand-alone script: "Create GSL daily timeseries")
#
# The original script logic now lives in hydro_plot_timeseries(); GSL_Timeseries()
# reproduces the old script exactly (07SB001, since 1934, 22 x 10 cm, 900 dpi,
# file "GSL_Timeseries_since1934_<date>.png").

#' Plot a full-record daily time series for a hydrometric station
#'
#' Combines HYDAT daily data with provisional real-time data (daily means)
#' after the end of the HYDAT record, and plots the full record with the
#' record-wide 25-75th and 10-90th percentile bands.
#'
#' @param station_number Character. WSC station number.
#' @param start_date Only data after this date are plotted.
#' @param parameter Character. `"level"` (default) or `"flow"`.
#' @param save Logical. Save the plot?
#' @param save_path Folder to save to. Default: the `save_path` variable if
#'   it exists (e.g. set by the bulletin workflow), otherwise the working
#'   directory.
#' @param file_name File name without extension. Default
#'   `"<station_number>_Timeseries_since<year>_<today>"`.
#' @param plot_width,plot_height Plot size in cm.
#' @param dpi Resolution.
#' @return A ggplot object.
#' @export
hydro_plot_timeseries <- function(
    station_number,
    start_date,
    parameter = "level",
    save = TRUE,
    save_path = NULL,
    file_name = NULL,
    plot_width = 22,
    plot_height = 10,
    dpi = 900
)
{
  parameter     <- hydro_parameter(parameter = parameter)[[1]]
  parameter_num <- as.numeric(hydro_parameter(parameter = parameter)[[2]])
  y_axis_title  <- hydro_parameter(parameter = parameter)[[3]]

  if (is.null(save_path)) {
    save_path <- if (exists("save_path", envir = globalenv())) {
      get("save_path", envir = globalenv())
    } else {
      getwd()
    }
  }

  # Final (HYDAT) daily data
  df1 <- tidyhydat::hy_daily(station_number = station_number)
  # Keep only the requested parameter (the old script relied on the lake
  # stations only having level data)
  df1 <- dplyr::filter(df1, Parameter == parameter)

  # Provisional real-time data since the end of HYDAT, as daily means
  df2 <- tidyhydat::realtime_ws(station_number = station_number,
                                start_date = max(df1$Date) + 1)

  df3 <- df2 %>%
    dplyr::filter(Parameter == parameter_num) %>%
    dplyr::group_by(Date = as.Date(Date)) %>%
    dplyr::summarize(Value = mean(Value))

  df <- dplyr::bind_rows(df1, df3) %>%
    dplyr::filter(Date > as.Date(start_date)) %>%
    dplyr::mutate(prctile = (ecdf(Value)(Value)) * 100,
                  Max = max(Value, na.rm = TRUE),
                  Min = min(Value, na.rm = TRUE),
                  QP90 = quantile(Value, 0.90, na.rm = TRUE),
                  QP75 = quantile(Value, 0.75, na.rm = TRUE),
                  QP50 = quantile(Value, 0.50, na.rm = TRUE),
                  QP25 = quantile(Value, 0.25, na.rm = TRUE),
                  QP10 = quantile(Value, 0.10, na.rm = TRUE))

  plot <- ggplot2::ggplot(data = df, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = QP25, ymax = QP75, fill = "IQR"), alpha = 0.5) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = QP10, ymax = QP90, fill = "10-90"), alpha = 0.3) +
    ggplot2::geom_line() +
    ggplot2::scale_fill_manual(name = "",
                               values = c("IQR" = "gray50",
                                          "10-90" = "gray75")) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "none") +
    ggplot2::labs(x = "Year",
                  y = y_axis_title)

  if (is.null(file_name)) {
    file_name <- paste0(station_number, "_Timeseries_since",
                        format(as.Date(start_date), "%Y"), "_", Sys.Date())
  }

  if (save) {
    ggplot2::ggsave(paste0(file_name, ".png"), plot = plot, device = "png",
                    path = save_path,
                    scale = 1, width = plot_width, height = plot_height,
                    units = c("cm"), dpi = dpi)
  }

  plot
}

#' Great Slave Lake level time series
#'
#' Daily water level of Great Slave Lake at Yellowknife Bay (07SB001) since
#' 1934. Saves `GSL_Timeseries_since1934_<today>.png`.
#'
#' @inheritParams hydro_plot_timeseries
#' @param ... Other arguments passed to [hydro_plot_timeseries()].
#' @return A ggplot object.
#' @export
GSL_Timeseries <- function(
    station_number = "07SB001",
    start_date = "1934-01-01",
    file_name = paste0("GSL_Timeseries_since1934_", Sys.Date()),
    ...
)
{
  hydro_plot_timeseries(station_number = station_number,
                        start_date = start_date,
                        parameter = "level",
                        file_name = file_name,
                        ...)
}
