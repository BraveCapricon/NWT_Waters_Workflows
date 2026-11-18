#' freshet: NWT spring break-up monitoring reports
#'
#' Plots, tables and Word bulletins for spring break-up water level monitoring
#' in the Northwest Territories.
#'
#' @section Options:
#' Set these once at the top of your run script with `options()`:
#' * `freshet.save_path` - folder where plot functions write PNGs
#'   (default: a temporary folder).
#' * `freshet.climate_data_dir` - folder holding
#'   `ECCC_Climate_Data_Merged.rds` (used by [Temps()]).
#' * `freshet.image_dir` - folder where WSC field camera images are downloaded
#'   (default: a temporary folder).
#'
#' @section Environment variables:
#' `WSC_USERNAME` and `WSC_PASSWORD` - login for the WSC field camera site.
#' Store them in `.Renviron` (`usethis::edit_r_environ()`), never in code.
#'
#' @section Dependencies:
#' `hydro_plot_dayofyear()`, `hydro_calc_daily()` and `hydro_calc_dayofyear()`
#' are imported from the `hydroclim` package (which in turn imports
#' `nwtclimate`). Installing freshet installs both; nothing needs to be
#' sourced before calling [generate_spring_breakup_report()] or
#' [WL_change_table()].
#'
#' @keywords internal
#' @import officer
#' @import flextable
#' @importFrom dplyr across case_when first last pull all_of
#' @importFrom tidyselect where
#' @importFrom lubridate hours years
#' @importFrom xml2 read_html xml_find_all xml_text
#' @importFrom grDevices rainbow hcl colorRampPalette
#' @importFrom utils tail
#' @importFrom stats ecdf quantile
#' @importFrom hydroclim hydro_plot_dayofyear hydro_calc_daily hydro_calc_dayofyear
"_PACKAGE"

#' Pipe operator
#'
#' See \code{magrittr::\link[magrittr:pipe]{\%>\%}} for details.
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @export
#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL

# column names used with non-standard evaluation (dplyr/ggplot2).
utils::globalVariables(c(
  ".", "Date", "Date_2", "Day", "dayofyear", "DayofYear", "Level", "Month",
  "n", "Value", "Year", "Year_Real", "YearNew", "STATION_NUMBER", "STATION_NAME",
  "Station", "Max", "Min", "Mean", "Median", "prctile", "QP25", "QP75",
  "cum_level", "day", "month", "year", "merged_name", "parameter",
  "P05", "P10", "P25", "P50", "P75", "P90", "P95",
  "hist_max", "hist_mean", "hist_median", "hist_min", "hist_p05", "hist_p10",
  "hist_p25", "hist_p50", "hist_p75", "hist_p90", "hist_p95",
  "Change_24hr", "Change_72hr", "Change_since_last_report", "Current_Level",
  "Historical_Context", "Last_Reading_Time", "Level_24hr_ago",
  "Level_72hr_ago", "Level_last_report", "Level_prev_year",
  "Percentile_Range", "peak_date", "peak_value", "valid_years", "WaterYear"
))
