#' hydroclim: Calculate and Plot Hydroclimate Data for the Northwest Territories
#'
#' Functions are grouped by prefix:
#'
#' * `hydro_*` - hydrometric (flow / level) data from HYDAT and the ECCC
#'   real-time web service: [hydro_compile_daily()], [hydro_calc_daily()],
#'   [hydro_calc_dayofyear()], [hydro_plot_dayofyear()],
#'   [hydro_plot_timeseries()] (plus [GSL_Timeseries()] and [GBL_Timeseries()]).
#' * `clim_*` - climate data from the merged ECCC dataset built by the
#'   `nwtclimate` package: [clim_compile_daily()], [clim_calc_daily()],
#'   [clim_calc_monthly()], [clim_calc_annual()], [clim_plot_monthly()],
#'   [clim_plot_annual()], [clim_plot_to_date()], [clim_plot_timeseries()],
#'   [clim_plot_dayofyear()].
#' * `*_map_*` - leaflet maps (require the suggested packages `leaflet`, `sf`,
#'   `sp`, `htmlwidgets`, ...).
#'
#' Before using any `clim_*` function, tell hydroclim where the merged climate
#' file is with [hydroclim_set_climate_data()].
#'
#' The full monthly bulletin workflow is described in
#' `vignette("monthly-bulletin", package = "hydroclim")`.
#'
#' @keywords internal
#' @importFrom stats median quantile ecdf na.omit
#' @importFrom grDevices rainbow colorRampPalette
#' @importFrom utils tail read.csv
#' @importFrom methods getFunction
#' @importFrom nwtclimate wtr_yr appendvar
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
#' @param lhs A value or the magrittr placeholder.
#' @param rhs A function call using the magrittr semantics.
#' @return The result of calling `rhs(lhs)`.
NULL
