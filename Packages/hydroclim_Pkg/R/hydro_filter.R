#' Station-specific hydrometric filter
#'
#' Depending on the `station_number`, removes known bad data or applies
#' datum conversions.
#'
#' @param x Data frame from [hydro_calc_daily()].
#' @param station_number Character. WSC station number.
#' @return A tibble.
#' @keywords internal
#' @export

hydro_filter = function(x, station_number)

{ `%!in%` = Negate(`%in%`)

# Filter dates of bad values -----

# "07QD002" NONACHO LAKE NEAR LUTSELK'E (SNOWDRIFT)
if(station_number == "07QD002"){
  x <- dplyr::filter(x,
                               CalendarYear %!in% c(1962:1968))
}

# "07SB017" PRELUDE LAKE NEAR YELLOWKNIFE
else if(station_number == "07SB017"){
  x <- dplyr::filter(x,
                     Date %!in% c("2024-05-10", "2026-06-09"))
}


# "07OB008" HAY RIVER NEAR ATLA/NWT BOUNDARY
else if(station_number == "07OB008"){
  x <- dplyr::filter(x,
                     Date != "2013-04-16")
}

# "10MC003" MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK
else if(station_number == "10MC003"){ # added by JS on 04/27/2026
  x <- dplyr::filter(x,
                     !Date %in% c("2025-02-20", "2005-04-18")) # take out spikes
  # "2005-04-18"# spike in 2005 data shows 1 outlier point for level of 13.996
  # "2025-02-20"# spike
}

# Filter Datum conversions -----
# "07QC002" TAZIN LAKE NEAR OUTLET
else if (station_number == "07QC002") {
  x <- dplyr::filter(x, CalendarYear %!in% c(1939, 1952)) # legacy - check why these years are taken out, in 39 SK had the dam
  x <- dplyr::mutate(x, Value = dplyr::if_else(CalendarYear < 2011,
                                               Value + 340.459,  # Datum conversion (pre-2011 to post-2011 datum)
                                               Value))
}

# "07SB015" BLUEFISH LAKE NEAR YELLOWKNIFE
else if (station_number == "07SB015") {
  x <- dplyr::mutate(x, Value = Value + 5.245)  # Datum conversion all dates
}


else if(station_number == "07SB015"){
  x <- dplyr::mutate(x[x$CalendarYear<2025, ], Value = Value + 5.245) # Datum conversion
}


# # "07MD001" LAKE ATHABASCA AT FORT CHIPEWYAN
# else if(station_number == "07MD001"){ # added by JS on 04/14/2026
#   x <- dplyr::mutate(x[x$CalendarYear<2014, ], Value = Value + 340.459) # Datum conversion
# FIND Datum by subtracting before and after that particular day change (assumption is the water depth on both days is the same didnt change much so water level is only their difference)
#
# }

# # "10MC023" Mackenzie RIver (Napoiak Channel) Above Shallow Bay
# else if(station_number == "10MC023"){ # added by JS on 04/14/2026
#   x <- dplyr::mutate(x[x$CalendarYear<2011-11-06, ], Value = Value + 340.459) # Datum conversion
# FIND Datum by subtracting before and after that particular day change (assumption is the water depth on both days is the same didnt change much so water level is only their difference)
#
# }



else{x <- x}

dplyr::as_tibble(x)

}
