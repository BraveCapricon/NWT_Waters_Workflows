#' Date settings for the monthly bulletin
#'
#' Works out, for any report date, the years and water-year windows used by
#' the bulletin workflows (`2_Bulletin_Climate.R`, `3_Bulletin_Hydro.R`), so
#' nothing has to be edited by hand from month to month.
#'
#' Everything is based on the **last complete day of data** (`report_date - 1`),
#' because today's climate data are not complete yet. On the first day of a
#' new window (e.g. 1 April) the bulletin therefore still shows the window
#' that just finished (October-March), instead of an empty one-day window.
#'
#' | Last data day in | Monthly boxplots | Cumulative precipitation |
#' |---|---|---|
#' | Oct-Dec | water year, Oct-Mar | Oct 1 to date |
#' | Jan-Mar | water year, Oct-Mar | water year (from Oct 1) to date |
#' | Apr-Sep | calendar year, Apr-Sep | Apr 1 to date |
#'
#' fasstr (and so hydroclim) names a water year by the year it **ends** in:
#' water year 2027 = 2026-10-01 to 2027-09-30.
#'
#' @param report_date Date of the bulletin run (default today).
#' @return A list (class `bulletin_settings`) with:
#'   * `report_date`, `data_end_date` (last complete day of data)
#'   * `current_water_year`
#'   * `hydro_years` - years drawn on the hydrographs (previous + current)
#'   * `historic_max` - last year of the hydrograph historic statistics
#'     (final HYDAT data, ~2 years behind)
#'   * `monthly_water_year`, `monthly_start_month`, `monthly_end_month`,
#'     `monthly_select_year`, `monthly_end_year` - for [clim_plot_monthly()]
#'   * `cum_water_year`, `cum_start_month`, `cum_select_year`,
#'     `cum_end_year` - for [clim_plot_to_date()]
#'   * `fts_start_date` - start of the FTS360 download (Oct 1 of the
#'     current water year)
#' @examples
#' bulletin_settings("2026-11-17")
#' bulletin_settings("2027-04-01") # still the Oct-Mar winter window
#' @export
bulletin_settings <- function(report_date = Sys.Date()) {
  report_date   <- as.Date(report_date)
  data_end_date <- report_date - 1
  y <- as.integer(format(data_end_date, "%Y"))
  m <- as.integer(format(data_end_date, "%m"))

  current_water_year <- if (m >= 10) y + 1L else y
  winter <- m %in% c(10:12, 1:3)

  # Monthly boxplots
  if (winter) {
    monthly_water_year  <- TRUE
    monthly_start_month <- 10L
    monthly_end_month   <- 3L
    monthly_select_year <- current_water_year
  } else {
    monthly_water_year  <- FALSE
    monthly_start_month <- 4L
    monthly_end_month   <- 9L
    monthly_select_year <- y
  }

  # Cumulative precipitation to date
  if (m %in% 10:12) {
    cum_water_year  <- FALSE
    cum_start_month <- 10L
  } else if (m %in% 1:3) {
    cum_water_year  <- TRUE
    cum_start_month <- 10L
  } else {
    cum_water_year  <- FALSE
    cum_start_month <- 4L
  }
  cum_select_year <- if (cum_water_year) current_water_year else y

  structure(list(
    report_date         = report_date,
    data_end_date       = data_end_date,
    current_water_year  = current_water_year,
    hydro_years         = c(y - 1L, y),
    historic_max        = as.integer(format(report_date, "%Y")) - 2L,
    monthly_water_year  = monthly_water_year,
    monthly_start_month = monthly_start_month,
    monthly_end_month   = monthly_end_month,
    monthly_select_year = monthly_select_year,
    monthly_end_year    = monthly_select_year - 1L,
    cum_water_year      = cum_water_year,
    cum_start_month     = cum_start_month,
    cum_select_year     = cum_select_year,
    cum_end_year        = y - 1L,
    fts_start_date      = as.Date(sprintf("%d-10-01", current_water_year - 1L))
  ), class = "bulletin_settings")
}

#' @export
print.bulletin_settings <- function(x, ...) {
  cat("Bulletin settings for", format(x$report_date),
      "(data to", format(x$data_end_date), ")\n")
  cat("  Hydrographs:      years", paste(x$hydro_years, collapse = ", "),
      "| historic stats to", x$historic_max, "\n")
  cat("  Monthly boxplots:",
      if (x$monthly_water_year) "water year" else "calendar year",
      x$monthly_select_year, "| months", month.abb[x$monthly_start_month],
      "-", month.abb[x$monthly_end_month], "\n")
  cat("  Cumulative precip:", month.abb[x$cum_start_month], "1 to",
      format(x$data_end_date),
      if (x$cum_water_year) paste("(water year", x$cum_select_year, ")") else "", "\n")
  cat("  FTS download from:", format(x$fts_start_date), "\n")
  invisible(x)
}
