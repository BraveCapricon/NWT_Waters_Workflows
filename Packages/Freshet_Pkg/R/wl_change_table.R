# Water level status / change summary tables -------------------------------
#
#   WL_status_data()      - fetch + compute (one row per station, a data frame)
#   WL_status_flextable() - format for Word (officer / flextable)
#   WL_status_html()      - format for email (gt, inline CSS)
#   WL_change_table()     - WL_status_data() + WL_status_flextable() in one call
#                           (kept for the spring break-up report)

# Colour scales shared by the Word and HTML tables
wl_percentile_colours <- c(
  "Below Min" = "#FF6666", "Min-5th"   = "#FFB3B3", "5th-10th"  = "#FFD699",
  "10th-25th" = "#FFE6B3", "25th-50th" = "#E6E6E6", "50th-75th" = "#E6E6E6",
  "75th-90th" = "#B3D9FF", "90th-95th" = "#99CCFF", "95th-Max"  = "#66B2FF",
  "Above Max" = "#3399FF"
)
wl_context_colours <- c(
  "Record Low"    = "#FF6666", "Very Low" = "#FFB3B3", "Low"  = "#FFD699",
  "Below Average" = "#FFE6B3", "Average"  = "#E6E6E6",
  "Above Average" = "#B3D9FF", "High"     = "#99CCFF", "Very High" = "#66B2FF",
  "Record High"   = "#3399FF"
)
# Level cells in layout = "levels": red below average, blue above
wl_level_colours <- c(
  "Record Low"    = "#FF6666", "Very Low" = "#FF9999", "Low"  = "#FFB3B3",
  "Below Average" = "#FFD9D9", "Average"  = "#E6E6E6",
  "Above Average" = "#B3D9FF", "High"     = "#99CCFF", "Very High" = "#66B2FF",
  "Record High"   = "#3399FF"
)
# "62nd", "1st", "100th", ...
wl_ordinal <- function(x) {
  x <- as.integer(round(x))
  suf <- ifelse(x %% 100 %in% 11:13, "th",
                c("th", "st", "nd", "rd", rep("th", 6))[x %% 10 + 1])
  paste0(x, suf)
}

# Current level with its percentile and historical context, e.g.
# "3.40 (62nd percentile, Average)". Falls back to the plain level when
# there is no percentile (seasonal gauge, < 6 years of record).
wl_level_with_percentile <- function(level, pct, context, sep = " ") {
  ctx <- ifelse(is.na(context) | context == "NA", "", paste0(", ", context))
  ifelse(is.na(level), NA_character_,
         ifelse(is.na(pct), sprintf("%.2f", level),
                paste0(sprintf("%.2f", level), sep, "(", wl_ordinal(pct), " percentile", ctx, ")")))
}
wl_current_label <- function(hist_years, hist_end = NULL) {
  paste0("Current Level, m (percentile for today's date, ",
         wl_hist_span(hist_years, hist_end), ", and historical context)")
}

# Label for the years behind the percentiles: "1999-2023" for a fixed set of
# years, "record to 2024" when each station's full record is used
wl_hist_span <- function(hist_years, hist_end = NULL) {
  if (length(hist_years)) paste0(min(hist_years), "-", max(hist_years))
  else paste0("record to ", hist_end)
}

# Years behind the percentiles of a WL_status_data() table: list(years, end).
# years = NULL means each station's full record up to `end`.
wl_hist_attr <- function(level_summary) {
  yrs <- attr(level_summary, "hist_years")
  end <- attr(level_summary, "hist_end")
  if (is.null(yrs) && is.null(end)) yrs <- 1999:2023 # tables made before hist_end existed
  list(years = yrs, end = end)
}

# Period of record from a vector of years with data, as in
# hydroclim::hydro_plot_dayofyear(), e.g. "1920-1967; 1982-2024"
wl_record_period <- function(yrs) {
  yrs <- sort(unique(yrs))
  if (!length(yrs)) return(NA_character_)
  runs <- split(yrs, cumsum(c(1, diff(yrs) != 1)))
  paste(vapply(runs, function(x) if (length(x) == 1) as.character(x)
               else paste0(min(x), "-", max(x)), character(1)), collapse = "; ")
}

# Historical context of a level against the day-of-year statistics `s` (one
# row of hydro_calc_dayofyear(): Min, Max, P05 ... P95), same thresholds as
# Historical_Context in WL_status_data()
wl_context_from_stats <- function(level, s) {
  dplyr::case_when(
    is.na(level) ~ NA_character_,
    level > s$Max ~ "Record High",
    level > s$P95 ~ "Very High",
    level > s$P90 ~ "High",
    level > s$P75 ~ "Above Average",
    level >= s$P25 ~ "Average",
    level >= s$P10 ~ "Below Average",
    level >= s$P05 ~ "Low",
    level >= s$Min ~ "Very Low",
    level < s$Min ~ "Record Low",
    TRUE ~ NA_character_
  )
}

# Value nearest to `target`, NA if the nearest reading is more than `tol_h`
# hours away (gap in the real-time record)
wl_value_near <- function(value, date, target, tol_h = 6) {
  ok <- !is.na(value)
  if (!any(ok)) return(NA_real_)
  value <- value[ok]; date <- date[ok]
  dt <- abs(as.numeric(difftime(date, target, units = "hours")))
  if (min(dt) > tol_h) NA_real_ else value[which.min(dt)]
}

wl_datum_note <- paste(
  "Note: Water levels are presented relative to an arbitrary datum. This means",
  "that the values on each gauge can be compared to different years but should",
  "not be used to compare water levels from one location to the next."
)

#' Water level status data
#'
#' Downloads real-time water levels for each station and compares the current
#' level with the last 24 h / 72 h / last report, the historical percentiles
#' for today's day of year, the historic peak and last year's level.
#'
#' @param Hydrometric_List Character vector of station numbers.
#' @param Last_Report Date-time of the previous report (used for the
#'   "change since last report" column). Defaults to 24 hours ago.
#' @param peak_data Historic peaks table, see [read_historic_peaks()].
#' @param hist_years Years used for the historical percentiles. `NULL` uses
#'   each station's full period of record up to `hist_end`.
#' @param hist_end Last year of the historical record when `hist_years` is
#'   `NULL`. Default: current year - 2 (final HYDAT data are about two years
#'   behind), as in [hydroclim::hydro_plot_dayofyear()].
#' @return A data frame with one row per station that returned data
#'   (`STATION_NUMBER`, `Station`, `Current_Level`, `Current_Percentile`
#'   (0-100, percentile of the current level among `hist_years` for today's
#'   day of year; NA with fewer than 6 years), `Change_24hr`,
#'   `Change_72hr`, `Change_since_last_report`, `Percentile_Range`,
#'   `Historical_Context`, `peak_value`, `peak_date`, `Level_prev_year`,
#'   `Last_Reading_Time`, and for 1, 3 and 7 days ago `Level_1d_ago`,
#'   `Percentile_1d_ago`, `Context_1d_ago`, `Level_3d_ago`, ... `Context_7d_ago`,
#'   each compared with the historical values for its own day of year,
#'   `Record_Period` (e.g. "1920-1967; 1982-2024") and `Record_Length`
#'   (years) of the historical record behind the percentiles). Attributes
#'   `prev_year`, `hist_years`, `hist_end` and `missing_stations` (stations
#'   with no data) are attached.
#' @export
WL_status_data <- function(Hydrometric_List,
                           Last_Report = Sys.time() - lubridate::hours(24),
                           peak_data = read_historic_peaks(),
                           hist_years = 1999:2023,
                           hist_end = lubridate::year(Sys.Date()) - 2) {
  # Get current time and times for comparison
  current_time <- Sys.time()
  current_date <- as.Date(current_time)
  current_day <- as.numeric(format(current_date, "%j"))  # Day of year

  current_year <- as.numeric(format(Sys.time(), "%Y"))
  prev_year <- current_year - 1

  Last_Report <- as.POSIXct(Last_Report, tz = "America/Edmonton")

  # 7 days back for the "level 7 days ago" column
  start_dt <- min(Sys.time() - lubridate::hours(7 * 24 + 6), Last_Report)

  # Day of year 1, 3 and 7 days ago (historical comparison of past levels)
  lag_days <- c("1d" = 1, "3d" = 3, "7d" = 7)
  lag_doy  <- as.numeric(format(current_date - lag_days, "%j"))
  names(lag_doy) <- names(lag_days)

  # Create empty list to store data for each station
  all_data <- list()
  prev_year_level_list <- list()
  hist_values_list <- list()
  hist_lag_list <- list()
  record_list <- list()

  # Years for hydro_calc_dayofyear(): a fixed set, or the full record to hist_end
  if (length(hist_years)) {
    doy_years <- hist_years; doy_min <- min(hist_years); doy_max <- max(hist_years)
  } else {
    doy_years <- 1800:hist_end; doy_min <- NA; doy_max <- hist_end
  }

  print("Processing stations:")

  # Loop through each station
  for(station in Hydrometric_List) {
    print(paste("Getting data for station:", station))

    # Try to get data for each station
    tryCatch({
      # Get realtime data
      station_data <- tidyhydat::realtime_ws(
        station_number = station,
        parameters = 46,
        start_date = start_dt,
        end_date = Sys.time()
      )

      # Get historical statistics using hydroclim::hydro_calc_dayofyear
      doy_full <- hydro_calc_dayofyear(
        station_number = station,
        parameter = "Levels",
        select_years = doy_years,
        historic_min = doy_min,
        historic_max = doy_max,
        start_date = "1900-01-01" # full record (hydro_calc_daily() default starts 1970)
      )
      # Period and length of the record behind the percentiles
      rec_yrs <- unique(doy_full$Year[!is.na(doy_full$Value)])
      record_list[[station]] <- data.frame(STATION_NUMBER = station,
                                           Record_Period = wl_record_period(rec_yrs),
                                           Record_Length = length(rec_yrs),
                                           stringsAsFactors = FALSE)
      doy_all <- dplyr::filter(doy_full, DayofYear %in% c(current_day, lag_doy))
      doy_data <- dplyr::filter(doy_all, DayofYear == current_day)
      # Historical values/statistics for 1, 3 and 7 days ago
      hist_lag_list[[station]] <- doy_all

      # One value per year for today's day of year - used for the exact
      # percentile of the current level
      hist_values_list[[station]] <- doy_data$Value[!is.na(doy_data$Value)]

      historical_stats <- doy_data %>%
        dplyr::reframe(
          STATION_NUMBER = first(STATION_NUMBER),  # Keep station identifier
          hist_min = first(Min),
          hist_max = first(Max),
          hist_median = first(Median),
          hist_mean = first(Mean),
          hist_p95 = first(P95),
          hist_p90 = first(P90),
          hist_p75 = first(P75),
          hist_p50 = first(P50),
          hist_p25 = first(P25),
          hist_p10 = first(P10),
          hist_p05 = first(P05),
          #Added by MA 2025-04-28 - count n of years with data for current day
          valid_years = sum(!is.na(Value)) # non-NA values in 'Value' col
        ) %>%
        dplyr::distinct()

      # Check for -Inf values in historical stats (occurs when seasonal stations
      # have no data for the current day of year, e.g. winter months for seasonal gauges).
      # These produce warnings from max()/min() but are handled by the valid_years check.
      if(any(historical_stats$hist_max == -Inf | historical_stats$hist_min == Inf, na.rm = TRUE)) {
        print(paste("Note:", station, "has no historical data for day", current_day,
                    "- this is expected for seasonal stations. Historical context will show as NA."))
      }
      if(isTRUE(historical_stats$valid_years[1] < 6)) {
        print(paste("Note:", station, "has fewer than 6 years of data for day", current_day,
                    "(n =", historical_stats$valid_years[1], "). Historical context will show as NA."))
      }

      # Check if we have both realtime and historical data
      if(nrow(station_data) > 0 && nrow(historical_stats) > 0) {
        print(paste("Number of records:", nrow(station_data)))

        # Join historical stats with station data using STATION_NUMBER
        station_data <- station_data %>%
          dplyr::left_join(historical_stats, by = "STATION_NUMBER")

        all_data[[station]] <- station_data
      } else {
        print(paste("No data available for station:", station))
      }
    }, error = function(e) {
      print(paste("Error getting data for station", station, ":", e$message))
      return(NULL)
    })

    # Try to get last year's data for each station
    # First attempt: realtime_ws. Fallback: hydro_calc_daily (historical daily data).
    prev_val <- tryCatch({
      prev_year_station_data <- tidyhydat::realtime_ws(
        station_number = station,
        parameters = 46,
        start_date = Sys.time() - years(1) - hours(24),
        end_date = Sys.time() - years(1)
      )
      if(nrow(prev_year_station_data) > 0) {
        vals <- prev_year_station_data$Value[!is.na(prev_year_station_data$Value)]
        if(length(vals) > 0) tail(vals, 1) else NA_real_
      } else {
        NA_real_
      }
    }, error = function(e) {
      print(paste("Note: No realtime data available for", station, "for previous year. Trying historical daily data..."))
      NA_real_
    })

    # Fallback to hydro_calc_daily if realtime_ws returned no data
    if(is.na(prev_val)) {
      prev_val <- tryCatch({
        daily_data <- hydro_calc_daily(
          station_number = station,
          parameter = "Level",
          realtime_dl = FALSE
        )
        prev_yr_daily <- daily_data %>%
          dplyr::filter(WaterYear == prev_year, DayofYear == current_day)
        if(nrow(prev_yr_daily) > 0 && !is.na(prev_yr_daily$Value[1])) {
          print(paste("  -> Retrieved", prev_year, "level for", station, "from historical daily data."))
          prev_yr_daily$Value[1]
        } else {
          print(paste("  -> No historical daily data for", station, "on day", current_day, "of", prev_year))
          NA_real_
        }
      }, error = function(e) {
        print(paste("  -> Could not retrieve historical daily data for", station, ":", e$message))
        NA_real_
      })
    }

    prev_year_level_list[[station]] <- data.frame(
      STATION_NUMBER = station,
      Level_prev_year = prev_val,
      stringsAsFactors = FALSE
    )
  }

  # Check if we got any data
  if(length(all_data) == 0) {
    stop("No data available for any stations")
  }

  # Combine all station data that was successfully retrieved
  realtime_data <- dplyr::bind_rows(all_data)
  prev_year_level <- dplyr::bind_rows(prev_year_level_list)

  # Get station information only for stations with data
  available_stations <- names(all_data)
  station_info <- tidyhydat::hy_stations(station_number = available_stations)

  # Process the data
  level_summary <- realtime_data %>%
    dplyr::group_by(STATION_NUMBER) %>%
    dplyr::summarise(
      Current_Level = last(Value),
      Last_Reading_Time = max(Date),
      Level_24hr_ago = Value[which.min(abs(Date - (current_time - hours(24))))],
      Level_72hr_ago = Value[which.min(abs(Date - (current_time - hours(72))))],
      Level_last_report = Value[which.min(abs(Date - Last_Report))],
      Level_1d_ago = wl_value_near(Value, Date, current_time - hours(24)),
      Level_3d_ago = wl_value_near(Value, Date, current_time - hours(72)),
      Level_7d_ago = wl_value_near(Value, Date, current_time - hours(168)),
      hist_min = first(hist_min),
      hist_max = first(hist_max),
      hist_median = first(hist_median),
      hist_mean = first(hist_mean),
      hist_p95 = first(hist_p95),
      hist_p90 = first(hist_p90),
      hist_p75 = first(hist_p75),
      hist_p50 = first(hist_p50),
      hist_p25 = first(hist_p25),
      hist_p10 = first(hist_p10),
      hist_p05 = first(hist_p05),
      # Added by MA 2025-04-28: count for non-NA values - using p50 as proxy year for data completeness
      valid_years = first(valid_years),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      # If no reading within the last 24 hours, set Current_Level to NA
      Current_Level = ifelse(as.numeric(difftime(current_time, Last_Reading_Time, units = "hours")) > 24, NA_real_, Current_Level),
      Change_24hr = Current_Level - Level_24hr_ago,
      Change_72hr = Current_Level - Level_72hr_ago,
      Change_since_last_report = Current_Level - Level_last_report,
      Percentile_Range = case_when(
        is.na(Current_Level) ~ "NA", # No recent data available
        valid_years < 6 ~ "NA", # MA added 2025-04-28 - hist context NA if min yrs of data on doy doesn't exist
        Current_Level > hist_max ~ "Above Max",
        Current_Level > hist_p95 & Current_Level <= hist_max ~ "95th-Max", # high
        Current_Level > hist_p90 & Current_Level <= hist_p95 ~ "90th-95th", # high
        Current_Level > hist_p75 & Current_Level <= hist_p90 ~ "75th-90th", # above average
        Current_Level >= hist_p50 & Current_Level <= hist_p75 ~ "50th-75th", # average
        Current_Level >= hist_p25 & Current_Level <= hist_p50 ~ "25th-50th", # average
        Current_Level >= hist_p10 & Current_Level < hist_p25 ~ "10th-25th", # below average
        Current_Level >= hist_p05 & Current_Level < hist_p10 ~ "5th-10th", # low
        Current_Level >= hist_min & Current_Level < hist_p05 ~ "Min-5th", # low
        Current_Level < hist_min ~ "Below Min"
      ),
      Historical_Context = case_when(
        is.na(Current_Level) ~ "NA", # No recent data available
        valid_years < 6 ~ "NA", # MA added 2025-04-28 - hist context NA if min yrs of data on doy doesn't exist
        Current_Level > hist_max ~ "Record High",
        Current_Level > hist_p95 & Current_Level <= hist_max ~ "Very High", # high
        Current_Level > hist_p90 & Current_Level <= hist_p95 ~ "High", # high
        Current_Level > hist_p75 & Current_Level <= hist_p90 ~ "Above Average", # above average
        Current_Level >= hist_p25 & Current_Level <= hist_p75 ~ "Average", # average
        Current_Level >= hist_p10 & Current_Level < hist_p25 ~ "Below Average", # below average
        Current_Level >= hist_p05 & Current_Level < hist_p10 ~ "Low", # low
        Current_Level >= hist_min & Current_Level < hist_p05 ~ "Very Low", # low
        Current_Level < hist_min ~ "Record Low"
      )
    )

  # Exact percentile of the current level among the historical values for
  # today's day of year (share of years at or below the current level)
  level_summary$Current_Percentile <- mapply(function(stn, lvl, n_yrs) {
    vals <- hist_values_list[[stn]]
    if (is.na(lvl) || is.na(n_yrs) || n_yrs < 6 || length(vals) == 0) return(NA_real_)
    100 * mean(vals <= lvl)
  }, level_summary$STATION_NUMBER, level_summary$Current_Level, level_summary$valid_years,
  USE.NAMES = FALSE)

  # Percentile and historical context of the level 1, 3 and 7 days ago, each
  # against the historical values for its own day of year
  for (k in names(lag_doy)) {
    lvl_col <- paste0("Level_", k, "_ago")
    pct <- rep(NA_real_, nrow(level_summary))
    ctx <- rep(NA_character_, nrow(level_summary))
    for (i in seq_len(nrow(level_summary))) {
      lvl <- level_summary[[lvl_col]][i]
      d <- hist_lag_list[[level_summary$STATION_NUMBER[i]]]
      if (is.na(lvl) || is.null(d)) next
      d <- d[d$DayofYear == lag_doy[[k]], ]
      vals <- d$Value[!is.na(d$Value)]
      if (length(vals) < 6) next # same minimum as the current level
      pct[i] <- 100 * mean(vals <= lvl)
      ctx[i] <- wl_context_from_stats(lvl, d[1, ])
    }
    level_summary[[paste0("Percentile_", k, "_ago")]] <- pct
    level_summary[[paste0("Context_", k, "_ago")]] <- ctx
  }

  # format peak date
  peak_data <- peak_data %>%
    dplyr::mutate(
      peak_date = format(as.Date(peak_date), "%b %d, %Y")
    )

  level_summary <- level_summary %>%
    dplyr::left_join(peak_data %>% dplyr::select(STATION_NUMBER, peak_value, peak_date), by = "STATION_NUMBER") %>%
    dplyr::left_join(prev_year_level, by = "STATION_NUMBER") %>%
    dplyr::left_join(dplyr::bind_rows(record_list), by = "STATION_NUMBER") %>%
    dplyr::left_join(station_info %>% dplyr::select(STATION_NUMBER, STATION_NAME),
              by = "STATION_NUMBER") %>%
    dplyr::mutate(
      # Convert station names to title case
      STATION_NAME = title_case_name(STATION_NAME),
      Station = paste0(STATION_NAME, " (", STATION_NUMBER, ")")
    ) %>%
    dplyr::select(STATION_NUMBER, Station, Current_Level, Current_Percentile, Change_24hr, Change_72hr,
                  Change_since_last_report, Percentile_Range, Historical_Context,
                  peak_value, peak_date, Level_prev_year, Last_Reading_Time,
                  Level_1d_ago, Percentile_1d_ago, Context_1d_ago,
                  Level_3d_ago, Percentile_3d_ago, Context_3d_ago,
                  Level_7d_ago, Percentile_7d_ago, Context_7d_ago,
                  dplyr::any_of(c("Record_Period", "Record_Length"))) %>%
    dplyr::mutate(across(where(is.numeric), \(x) round(x, 2)),
                  dplyr::across(c(Current_Percentile, Percentile_1d_ago, Percentile_3d_ago,
                                  Percentile_7d_ago), round))

  # Keep the requested station order
  level_summary <- level_summary[order(match(level_summary$STATION_NUMBER, Hydrometric_List)), ]
  level_summary <- as.data.frame(level_summary)

  attr(level_summary, "prev_year") <- prev_year
  attr(level_summary, "hist_years") <- if (length(hist_years)) hist_years else NULL
  attr(level_summary, "hist_end") <- if (length(hist_years)) max(hist_years) else hist_end
  attr(level_summary, "missing_stations") <- setdiff(Hydrometric_List, available_stations)
  level_summary
}

# Display table for layout = "levels": station, current level and the level
# 1, 3 and 7 days ago (each "3.45 (82nd percentile, Above Average)", coloured
# by historical context), historical peak with its date, last year's level.
# Returns list(labels, text = data.frame of strings, bg = data.frame of
# colours, NA = no colour).
wl_levels_display <- function(df, prev_year, sep = " ") {
  df <- as.data.frame(df)
  n <- nrow(df)
  get <- function(col) if (is.null(df[[col]])) rep(NA, n) else df[[col]]

  level_sets <- list(
    Current = c("Current_Level", "Current_Percentile", "Historical_Context"),
    Lag1    = c("Level_1d_ago", "Percentile_1d_ago", "Context_1d_ago"),
    Lag3    = c("Level_3d_ago", "Percentile_3d_ago", "Context_3d_ago"),
    Lag7    = c("Level_7d_ago", "Percentile_7d_ago", "Context_7d_ago")
  )
  sub <- "(percentile, range)"
  labels <- c(
    Station = "Station (ID)",
    Current = paste("Current Level (m)", sub),
    Lag1    = paste("Level 1 Day Ago (m)", sub),
    Lag3    = paste("Level 3 Days Ago (m)", sub),
    Lag7    = paste("Level 7 Days Ago (m)", sub),
    Peak    = "Historical Peak (m) (date)",
    Prev    = paste0(prev_year, " Level on the Same Date (m)")
  )

  text <- data.frame(Station = as.character(df$Station), stringsAsFactors = FALSE)
  # Record period under the station name, e.g. "Record: 1920-1967; 1982-2024 (52 yrs)"
  rp <- as.character(get("Record_Period")); rl <- get("Record_Length")
  record <- ifelse(is.na(rp) | rp == "", NA_character_,
                   paste0("Record: ", rp, " (", rl, " yrs)"))
  bg   <- data.frame(Station = rep(NA_character_, n), stringsAsFactors = FALSE)
  for (k in names(level_sets)) {
    cs  <- level_sets[[k]]
    ctx <- as.character(get(cs[3]))
    ctx[ctx %in% "NA"] <- NA
    text[[k]] <- wl_level_with_percentile(as.numeric(get(cs[1])), as.numeric(get(cs[2])), ctx, sep = sep)
    bg[[k]] <- unname(ifelse(ctx %in% names(wl_level_colours),
                             wl_level_colours[match(ctx, names(wl_level_colours))], NA_character_))
  }
  pk <- as.numeric(get("peak_value")); pd <- as.character(get("peak_date"))
  text$Peak <- ifelse(is.na(pk), NA_character_,
                      ifelse(is.na(pd) | pd %in% c("", "NA"), sprintf("%.2f", pk),
                             paste0(sprintf("%.2f", pk), sep, "(", pd, ")")))
  pv <- as.numeric(get("Level_prev_year"))
  text$Prev <- ifelse(is.na(pv), NA_character_, sprintf("%.2f", pv))
  bg$Peak <- NA_character_; bg$Prev <- NA_character_

  list(labels = labels, text = text, bg = bg, record = record)
}

wl_levels_note <- function(hist_years, hist_end = NULL) {
  paste0("Percentile and range compare each level with the same calendar date ",
         if (length(hist_years)) paste0("in ", min(hist_years), "-", max(hist_years))
         else paste0("over each station's period of record up to ", hist_end,
                     " (shown under the station name)"),
         " (blue = above average, red = below average, grey = average;",
         " not shown with fewer than 6 years of record).")
}

#' Water level status table for Word
#'
#' Formats the output of [WL_status_data()] as a flextable (as used in the
#' spring break-up report).
#'
#' @param level_summary Output of [WL_status_data()] (or a subset of its rows).
#' @param layout `"changes"` (default, as in the spring break-up report:
#'   current level, 24 h / 72 h / last-report changes, percentile range,
#'   historical context, peak, last year's level) or `"levels"` (current level
#'   and the level 1, 3 and 7 days ago, each with its percentile and range and
#'   coloured blue/red, historical peak with its date, last year's level on
#'   the same date).
#' @return A flextable.
#' @export
WL_status_flextable <- function(level_summary, layout = c("changes", "levels")) {
  layout <- match.arg(layout)
  prev_year  <- attr(level_summary, "prev_year") %||% (as.numeric(format(Sys.Date(), "%Y")) - 1)
  h <- wl_hist_attr(level_summary)
  hist_years <- h$years; hist_end <- h$end

  if (layout == "levels") {
    d <- wl_levels_display(level_summary, prev_year, sep = "\n")
    ft <- flextable(d$text) %>%
      set_header_labels(values = as.list(stringr::str_wrap(d$labels, width = 14)) |>
                          stats::setNames(names(d$labels))) %>%
      theme_vanilla() %>%
      set_table_properties(layout = "fixed", width = 0.95) %>%
      width(j = "Station", width = 1.3) %>%
      width(j = c("Current", "Lag1", "Lag3", "Lag7"), width = 1.05) %>%
      width(j = "Peak", width = 0.9) %>%
      width(j = "Prev", width = 0.7) %>%
      set_formatter(Station = function(x) stringr::str_wrap(x, width = 22)) %>%
      align(j = "Station", align = "left", part = "all") %>%
      align(j = 2:7, align = "center", part = "all") %>%
      padding(padding.top = 0.2, padding.bottom = 0.2,
              padding.left = 0.1, padding.right = 0.1) %>%
      fontsize(size = 9, part = "all")
    # Record period in small grey text under the station name
    has_rec <- which(!is.na(d$record))
    if (length(has_rec)) {
      ft <- compose(ft, i = has_rec, j = "Station", part = "body",
                    value = as_paragraph(
                      as_chunk(stringr::str_wrap(d$text$Station[has_rec], width = 22)), "\n",
                      as_chunk(d$record[has_rec],
                               props = fp_text_default(font.size = 7, color = "#666666"))))
    }
    for (k in c("Current", "Lag1", "Lag3", "Lag7")) {
      for (colr in unique(stats::na.omit(d$bg[[k]]))) {
        ft <- bg(ft, i = which(d$bg[[k]] == colr), j = k, bg = colr)
      }
    }
    return(ft %>%
      add_footer_lines(values = c(wl_levels_note(hist_years, hist_end), wl_datum_note)) %>%
      fontsize(size = 8, part = "footer") %>%
      italic(part = "footer") %>%
      align(align = "left", part = "footer"))
  }

  if (is.null(level_summary$Current_Percentile)) level_summary$Current_Percentile <- NA_real_
  level_summary <- level_summary %>%
    dplyr::mutate(Current_Level = wl_level_with_percentile(Current_Level, Current_Percentile,
                                                           Historical_Context, sep = "\n")) %>%
    dplyr::select(Station, Current_Level, Change_24hr, Change_72hr, Change_since_last_report,
                  Percentile_Range, Historical_Context, peak_value, peak_date, Level_prev_year)

  ft <- flextable(level_summary) %>%
    # for col headings
    set_header_labels(
      Station = stringr::str_wrap("Station Name (ID)", width = 17),
      Current_Level = stringr::str_wrap(wl_current_label(hist_years, hist_end), width = 14),
      Change_24hr = stringr::str_wrap("24hr change (m)", width = 6),
      Change_72hr = stringr::str_wrap("72hr change (m)", width = 6),
      Change_since_last_report = stringr::str_wrap("Δ Last Report (m)", width = 6),
      Percentile_Range = stringr::str_wrap("Percentile Range", width = 9),
      Historical_Context = stringr::str_wrap(
        paste0("Historical Context (", wl_hist_span(hist_years, hist_end), ")"), width = 8),
      peak_value = stringr::str_wrap("Historical Peak (m)", width = 6),
      peak_date = stringr::str_wrap("Historical Peak Date", width = 8),
      Level_prev_year = stringr::str_wrap(paste0(prev_year, " Level (m)"), width = 5)
    ) %>%
    theme_vanilla() %>%
    # set col widths
    set_table_properties(layout = "fixed", width = 0.95) %>%
    # Reduce column widths
    width(j = "Station", width = 1.0) %>%
    width(j = c("Change_24hr", "Change_72hr", "Change_since_last_report"),
          width = 0.4) %>%
    width(j = "Current_Level", width = 1.0) %>%
    width(j = c("Percentile_Range", "Historical_Context"),
          width = 0.6) %>%
    width(j = c("peak_value", "Level_prev_year"),
          width = 0.4) %>%
    width(j = "peak_date",
          width = 0.5) %>%
    set_formatter(
      Station = function(x) stringr::str_wrap(x, width = 20),
      peak_date = function(x) stringr::str_wrap(x, width = 7)
    ) %>%
    align(j = "Station", align = "left", part = "all") %>%
    align(j = c("Current_Level", "Change_24hr", "Change_72hr", "Change_since_last_report",
                "Percentile_Range", "Historical_Context", "peak_value","peak_date","Level_prev_year"),
          align = "center", part = "all") %>%
    padding(padding.top = 0.2,
            padding.bottom = 0.2,
            padding.left = 0.1,
            padding.right = 0.1) %>%
    fontsize(size = 9, part = "all") %>%
    # Conditional formatting for WL changes > 1 m
    bold(i = ~ Change_24hr > 1.0, j = "Change_24hr", bold = TRUE, part = "body") %>%
    bold(i = ~ Change_72hr > 1.0, j = "Change_72hr", bold = TRUE, part = "body") %>%
    bold(i = ~ Change_since_last_report > 1.0, j = "Change_since_last_report", bold = TRUE, part = "body")

  # Conditional formatting for Percentile Range and Historical Context
  for (lvl in names(wl_percentile_colours)) {
    rows <- which(level_summary$Percentile_Range == lvl)
    if (length(rows)) ft <- bg(ft, i = rows, j = "Percentile_Range", bg = wl_percentile_colours[[lvl]])
  }
  for (lvl in names(wl_context_colours)) {
    rows <- which(level_summary$Historical_Context == lvl)
    if (length(rows)) ft <- bg(ft, i = rows, j = "Historical_Context", bg = wl_context_colours[[lvl]])
  }

  ft %>%
    autofit() %>%
    add_footer_lines(values = wl_datum_note) %>%
    fontsize(i = 1, j = 1, size = 9, part = "footer") %>%
    bold(i = 1, j = 1, part = "footer") %>%
    italic(i = 1, j = 1, part = "footer") %>%
    align(i = 1, j = 1, align = "left", part = "footer")
}

#' Water level status table for email (HTML)
#'
#' Formats the output of [WL_status_data()] as a compact HTML table with short
#' inline styles, so the colours survive in Outlook, Gmail and on phones and
#' the message stays well under Gmail's ~100 KB clipping limit.
#'
#' @param level_summary Output of [WL_status_data()] (or a subset of its rows).
#' @param group_col Optional column name in `level_summary` used to split the
#'   table into labelled row groups (e.g. `"Subbasin"`).
#' @param title,subtitle Optional table title and subtitle.
#' @param footnote Show the arbitrary-datum note under the table.
#' @param layout `"changes"` (default) or `"levels"`, see [WL_status_flextable()].
#' @return A character string of HTML, ready to paste into an email body or
#'   an HTML page.
#' @export
WL_status_html <- function(level_summary, group_col = NULL, title = NULL,
                           subtitle = NULL, footnote = TRUE,
                           layout = c("changes", "levels")) {
  layout <- match.arg(layout)
  prev_year  <- attr(level_summary, "prev_year") %||% (as.numeric(format(Sys.Date(), "%Y")) - 1)
  h <- wl_hist_attr(level_summary)
  hist_years <- h$years; hist_end <- h$end
  df <- as.data.frame(level_summary)
  esc <- htmltools::htmlEscape

  if (layout == "levels") {
    d <- wl_levels_display(df, prev_year)
    cols <- names(d$labels)
    td  <- "padding:3px 6px;border-top:1px solid #D3D3D3;text-align:center;"
    tdl <- "padding:3px 6px;border-top:1px solid #D3D3D3;text-align:left;"
    th  <- "padding:4px 6px;background:#F2F2F2;border-bottom:2px solid #A6A6A6;font-weight:bold;text-align:center;vertical-align:bottom;"
    header <- paste0("<tr>", paste0("<th style='", th, "'>", esc(d$labels), "</th>", collapse = ""), "</tr>")
    groups <- if (is.null(group_col)) rep("", nrow(df)) else as.character(df[[group_col]])
    body <- character(0)
    for (r in seq_len(nrow(df))) {
      if (!is.null(group_col) && (r == 1 || groups[r] != groups[r - 1])) {
        body <- c(body, paste0("<tr><td colspan='", length(cols),
                               "' style='padding:4px 6px;background:#DCE6F1;font-weight:bold;border-top:1px solid #A6A6A6;'>",
                               esc(groups[r]), "</td></tr>"))
      }
      cells <- vapply(cols, function(col) {
        v <- d$text[r, col]; b <- d$bg[r, col]
        style <- if (col == "Station") tdl else td
        if (!is.na(b)) style <- paste0(style, "background:", b, ";")
        txt <- if (is.na(v) || v == "") "&ndash;" else esc(v)
        # record period in small grey text under the station name
        if (col == "Station" && !is.na(d$record[r]))
          txt <- paste0(txt, "<br><span style='font-size:10px;color:#666;'>", esc(d$record[r]), "</span>")
        paste0("<td style='", style, "'>", txt, "</td>")
      }, character(1))
      body <- c(body, paste0("<tr>", paste(cells, collapse = ""), "</tr>"))
    }
    note <- function(x) paste0("<div style='font-size:11px;font-style:italic;color:#555;margin-top:4px;max-width:900px;'>",
                               esc(x), "</div>")
    return(paste0(
      if (!is.null(title)) paste0("<div style='font-size:16px;font-weight:bold;margin:12px 0 2px 0;'>", esc(title), "</div>"),
      if (!is.null(subtitle)) paste0("<div style='font-size:12px;color:#555;margin:0 0 6px 0;'>", esc(subtitle), "</div>"),
      "<table cellspacing='0' cellpadding='0' style='border-collapse:collapse;font-family:Segoe UI,Arial,sans-serif;font-size:12px;'>",
      "<thead>", header, "</thead><tbody>", paste(body, collapse = ""), "</tbody></table>",
      if (isTRUE(footnote)) paste0(note(wl_levels_note(hist_years, hist_end)), note(wl_datum_note))
    ))
  }
  if (is.null(df$Current_Percentile)) df$Current_Percentile <- NA_real_
  df$Current_Level <- wl_level_with_percentile(df$Current_Level, df$Current_Percentile,
                                               df$Historical_Context)

  labels <- c(
    Station = "Station (ID)",
    Current_Level = esc(wl_current_label(hist_years, hist_end)),
    Change_24hr = "24 h change (m)",
    Change_72hr = "72 h change (m)",
    Change_since_last_report = "&Delta; Last Report (m)",
    Percentile_Range = "Percentile Range",
    Historical_Context = paste0("Historical Context (", wl_hist_span(hist_years, hist_end), ")"),
    peak_value = "Historical Peak (m)",
    peak_date = "Historical Peak Date",
    Level_prev_year = paste0(prev_year, " Level (m)")
  )
  cols <- names(labels)
  change_cols <- c("Change_24hr", "Change_72hr", "Change_since_last_report")

  fmt <- function(x, col) {
    if (col %in% change_cols) {
      ifelse(is.na(x), "&ndash;", sprintf("%+.2f", x))
    } else if (is.numeric(x)) {
      ifelse(is.na(x), "&ndash;", sprintf("%.2f", x))
    } else {
      ifelse(is.na(x) | x == "NA" | x == "", "&ndash;", esc(as.character(x)))
    }
  }

  td  <- "padding:3px 6px;border-top:1px solid #D3D3D3;text-align:center;"
  tdl <- "padding:3px 6px;border-top:1px solid #D3D3D3;text-align:left;"
  th  <- "padding:4px 6px;background:#F2F2F2;border-bottom:2px solid #A6A6A6;font-weight:bold;text-align:center;vertical-align:bottom;"

  header <- paste0("<tr>", paste0("<th style='", th, "'>", labels, "</th>", collapse = ""), "</tr>")

  row_html <- function(r) {
    cells <- vapply(cols, function(col) {
      v <- df[r, col]
      style <- if (col == "Station") tdl else td
      if (col %in% change_cols && isTRUE(v > 1.0)) style <- paste0(style, "font-weight:bold;")
      if (col == "Percentile_Range" && !is.na(v) && v %in% names(wl_percentile_colours))
        style <- paste0(style, "background:", wl_percentile_colours[[v]], ";")
      if (col == "Historical_Context" && !is.na(v) && v %in% names(wl_context_colours))
        style <- paste0(style, "background:", wl_context_colours[[v]], ";")
      paste0("<td style='", style, "'>", fmt(v, col), "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }

  body <- character(0)
  groups <- if (is.null(group_col)) rep("", nrow(df)) else as.character(df[[group_col]])
  for (r in seq_len(nrow(df))) {
    if (!is.null(group_col) && (r == 1 || groups[r] != groups[r - 1])) {
      body <- c(body, paste0("<tr><td colspan='", length(cols),
                             "' style='padding:4px 6px;background:#DCE6F1;font-weight:bold;border-top:1px solid #A6A6A6;'>",
                             esc(groups[r]), "</td></tr>"))
    }
    body <- c(body, row_html(r))
  }

  paste0(
    if (!is.null(title)) paste0("<div style='font-size:16px;font-weight:bold;margin:12px 0 2px 0;'>", esc(title), "</div>"),
    if (!is.null(subtitle)) paste0("<div style='font-size:12px;color:#555;margin:0 0 6px 0;'>", esc(subtitle), "</div>"),
    "<table cellspacing='0' cellpadding='0' style='border-collapse:collapse;font-family:Segoe UI,Arial,sans-serif;font-size:12px;'>",
    "<thead>", header, "</thead><tbody>", paste(body, collapse = ""), "</tbody></table>",
    if (isTRUE(footnote)) paste0("<div style='font-size:11px;font-style:italic;color:#555;margin-top:4px;max-width:900px;'>",
                                 esc(wl_datum_note), "</div>")
  )
}

#' Water level change summary table
#'
#' Downloads the data with [WL_status_data()] and returns the Word table from
#' [WL_status_flextable()]. Used by [generate_spring_breakup_report()].
#'
#' @inheritParams WL_status_data
#' @return A flextable.
#' @export
WL_change_table <- function(Hydrometric_List, Last_Report, peak_data = read_historic_peaks()) {
  WL_status_flextable(WL_status_data(Hydrometric_List, Last_Report, peak_data = peak_data))
}

`%||%` <- function(x, y) if (is.null(x)) y else x
