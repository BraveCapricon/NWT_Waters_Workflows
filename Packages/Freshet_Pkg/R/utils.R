# Small date helpers -----------------------------------------------------

#' Is a year a leap year?
#'
#' @export
is.leapyear=function(year){
  return(((year %% 4 == 0) & (year %% 100 != 0)) | (year %% 400 == 0))
}

#' Water year of a date
#'
#' Returns the water year each date falls in. A water year starts on the 1st
#' of `start.month` and is named by the calendar year it **ends** in, e.g.
#' with `start.month = 10`, water year 2027 runs 2026-10-01 to 2027-09-30.
#' This matches `fasstr`, `hydroclim` and `nwtclimate::wtr_yr()`.
#'
#' @param dates A vector of dates (anything [as.POSIXlt()] accepts).
#' @param start.month Integer month (1-12) the water year starts in, usually
#'   `10` (October) for hydrology.
#' @return A numeric vector of water years.
#' @seealso [wtr_yr_rv()] for the year named by its start instead.
#' @examples
#' wtr_yr(as.Date(c("2026-09-30", "2026-10-01")), start.month = 10) # 2026 2027
#' @export
wtr_yr <- function(dates,
                   start.month)
{
  dates.posix = as.POSIXlt(dates)
  offset = ifelse(dates.posix$mon >= start.month - 1, 1, 0)
  adj.year = dates.posix$year + 1900 + offset
  adj.year
}

#' Reverse water year of a date
#'
#' The opposite shift to [wtr_yr()]: dates on or after the 1st of
#' `start.month` get the calendar year **minus 1**, and earlier dates keep
#' their calendar year. Note that this is *not* "the year the water year
#' starts in": with `start.month = 10`, 2026-09-30 gives 2026 but 2026-10-01
#' gives 2025.
#'
#' @inheritParams wtr_yr
#' @return A numeric vector of years.
#' @examples
#' wtr_yr_rv(as.Date(c("2026-09-30", "2026-10-01")), start.month = 10) # 2026 2025
#' @export
wtr_yr_rv <- function(dates,
                      start.month)
{
  dates.posix = as.POSIXlt(dates)
  offset = ifelse(dates.posix$mon >= start.month - 1, 1, 0)
  adj.year = dates.posix$year + 1900 - offset
  adj.year
}

