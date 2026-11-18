# Small date helpers -----------------------------------------------------

#' Is a year a leap year?
#'
#' @export
is.leapyear=function(year){
  return(((year %% 4 == 0) & (year %% 100 != 0)) | (year %% 400 == 0))
}

#' Water year of a date
#'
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
#' @export
wtr_yr_rv <- function(dates,
                      start.month)
{
  dates.posix = as.POSIXlt(dates)
  offset = ifelse(dates.posix$mon >= start.month - 1, 1, 0)
  adj.year = dates.posix$year + 1900 - offset
  adj.year
}

