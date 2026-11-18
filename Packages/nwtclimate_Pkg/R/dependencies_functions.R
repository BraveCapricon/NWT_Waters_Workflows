# Climate dependency (helper) functions

###################################################################################################

#' Calculate the water year of a date
#'
#' A water year is a 12-month period used by hydrologists for tracking water
#' data. The USGS water year runs from October 1 to September 30 (so set
#' `start.month = 10`). The year is named after the calendar year in which it
#' ends, e.g. Water Year 2026 starts October 1, 2025 and ends September 30, 2026.
#' Regions with significant snowmelt may instead use a "snow year" starting in
#' April (`start.month = 4`).
#'
#' @param dates A vector of dates (anything coercible with [as.POSIXlt()]).
#' @param start.month Integer. Month in which the water year starts (1-12).
#'
#' @return A numeric vector of water years.
#' @examples
#' wtr_yr(as.Date(c("2025-09-30", "2025-10-01")), start.month = 10)
#' @export
wtr_yr <- function(dates,
                   start.month) {
  dates.posix <- as.POSIXlt(dates)
  # POSIXlt months are 0-based (January = 0), hence start.month - 1
  offset <- ifelse(dates.posix$mon >= start.month - 1, 1, 0)
  adj.year <- dates.posix$year + 1900 + offset
  adj.year
}

###################################################################################################

#' Amend coordinates of a selected site
#'
#' @param df A data frame with `merged_name`, `lat` and `lon` columns.
#' @param site Character. Name of the site whose coordinates should change
#'   (the site name, not the station name).
#' @param lat New latitude value of the site.
#' @param lon New longitude value of the site.
#'
#' @return The data frame with updated coordinates for the input site.
#' @examples
#' \dontrun{
#' df <- replace_coordinates(df, "Fort McPherson", 67.45, -134.88)
#' }
#' @export
replace_coordinates <- function(df, site, lat, lon) {
  # Check if the site exists in the merged_name column
  if (site %in% df$merged_name) {
    # Find rows where merged_name matches the specified site
    site_rows <- df$merged_name == site
    # Replace lat and lon values for the specified site
    df$lat[site_rows] <- lat
    df$lon[site_rows] <- lon
  } else {
    warning(paste(site, " not found in the data frame. Check spelling, and use the name of the site instead of the station name"))
  }
  return(df)
}

###################################################################################################

#' Import data for selected sites
#'
#' Reads one `<site>.rds` file per site from `data_path` and binds them together.
#'
#' @param site A character vector of site names.
#' @param data_path Character. Path to the directory holding the site files
#'   (must end with a `/`).
#'
#' @return A data frame containing the imported data.
#' @examples
#' \dontrun{
#' data_path <- "C:/Users/path/to/your/data/"
#' site <- c("Yellowknife", "Scotty Creek", "Deline", "Blueberry")
#' data <- import_site_data(site, data_path)
#' }
#' @export
import_site_data <- function(site, data_path = "./") {
  data_list <- list()
  for (i in site) {

    filename <- paste0(data_path, i, ".rds")

    data <- readRDS(filename)

    data_list[[i]] <- data

    data <- dplyr::bind_rows(data_list)
  }
  return(data)
}

###################################################################################################

#' Append a variable by matching a common key
#'
#' Aligns `var1` (from data frame 1) with `var2` (from data frame 2) and returns
#' the matching values of `var3` (from data frame 2).
#'
#' @param var1 Key variable from df1 to align with df2.
#' @param var2 Key variable from df2 to align with df1.
#' @param var3 Value column from df2 to append to df1.
#'
#' @return A vector the same length as `var1` with the matched values of `var3`.
#' @examples
#' sites <- data.frame(site = c("A", "B"), latitude = c(60.1, 61.2))
#' df <- data.frame(site = c("B", "A", "B"))
#' appendvar(df$site, sites$site, sites$latitude)
#' @export
appendvar <- function(var1, var2, var3) {
  mtch <- match(var1, var2)
  var4 <- var3[match(var1, var2)]
  return(var4)
}

###################################################################################################

#' Flag hourly climate data
#'
#' Adds quality-control flag columns (`"QC"`) for rain, wind speed, wind
#' direction, relative humidity, air temperature and incoming shortwave
#' radiation, plus a `Rain_check_flag` for suspicious rain near the spring
#' thaw.
#'
#' @param df Raw hourly climate data frame to be flagged. Requires columns
#'   `station_name`, `year`, `JD`, `t_air`, `total_precip`, `wind_sp`,
#'   `wind_dir`, `RH` and `sw_in`.
#'
#' @return The flagged climate data frame.
#' @examples
#' \dontrun{
#' df <- flag_data(df)
#' }
#' @export
flag_data <- function(df) {

  df$rain_flag <- dplyr::if_else((df$t_air < (-0.1) & df$total_precip > 0 | df$total_precip < 0), "QC", NA)
  df$wind_sp_flag <- dplyr::if_else((df$wind_sp < 0 | (zoo::rollapply(df$wind_sp, width = 5, FUN = stats::sd, fill = NA) < 0.001)), "QC", NA)
  df$wind_dir_flag <- dplyr::if_else((df$wind_dir < 0 | df$wind_dir > 360 | df$wind_sp <= 0 | (zoo::rollapply(df$wind_dir, width = 5, FUN = stats::sd, fill = NA) < 0.1)), "QC", NA)
  df$RH_flag <- dplyr::if_else((df$RH < 0 | df$RH > 100), "QC", NA)
  df$t_air_flag <- dplyr::if_else((df$t_air < (-60) | df$t_air > 50), "QC", NA)
  df$sw_in_flag <- dplyr::if_else((df$sw_in < 0), "QC", NA)

  df <- dplyr::arrange(df, station_name, year, JD)
  df <- dplyr::group_by(df, station_name, year)
  df <- dplyr::mutate(df, year.start.JD = min(JD, na.rm = TRUE))
  df <- dplyr::mutate(df, first.above.zero = utils::head(c(JD[c(t_air[-length(t_air)] > 0, TRUE)]), 1))
  df$first.above.zero[df$first.above.zero == df$year.start.JD] <- NA

  df <- dplyr::arrange(.data = df, station_name, year, JD)
  df <- dplyr::group_by(.data = df, station_name, year)
  df <- dplyr::mutate(.data = df, rollmeanAT = zoo::rollmean(t_air, k = 720, fill = NA))
  df$Rain_check_flag <- dplyr::if_else((df$total_precip > 0 & df$first.above.zero == df$JD) | (df$total_precip > 0 & df$first.above.zero + 1 == df$JD) | (df$t_air > 0 & df$rollmeanAT < 0 & df$total_precip > 0), "QC", NA)

  drops <- c("rollmeanAT", "first.above.zero", "year.start.JD")
  df <- df[, !(names(df) %in% drops)]

  return(df)
}

###################################################################################################

#' Clean flagged climate data
#'
#' Assigns `NA` to values flagged `"QC"` by [flag_data()] and drops all flag
#' columns except `rain_flag` and `Rain_check_flag`.
#'
#' @param df Flagged climate data frame to be cleaned.
#'
#' @return The cleaned climate data frame.
#' @examples
#' \dontrun{
#' df <- clean_data(df)
#' }
#' @export
clean_data <- function(df) {
  df$t_air[df$t_air_flag == "QC"] <- NA
  df$RH[df$RH_flag == "QC"] <- NA
  df$total_precip[df$rain_flag == "QC"] <- NA
  df$wind_sp[df$wind_sp_flag == "QC"] <- NA
  df$wind_dir[df$wind_dir_flag == "QC"] <- NA
  df$sw_in[df$sw_in_flag == "QC"] <- NA

  flag_columns <- grep("_flag$", names(df))
  keepflags <- c("rain_flag", "Rain_check_flag")
  remove_columns <- flag_columns[!(names(df)[flag_columns] %in% keepflags)]

  df <- df[, -remove_columns, drop = FALSE]

  return(df)
}

###################################################################################################

#' Summarize hourly data into daily values
#'
#' Takes hourly or half-hourly data and summarizes it into daily means (and a
#' daily precipitation total). A daily value is only returned when at least 19
#' hourly values are available; Wrigley only requires one, because it does not
#' report hourly data.
#'
#' @param df Data frame to be summarized.
#'
#' @return A data frame of daily data.
#' @note Requires the columns `station_name`, `merged_name`, `lat`, `lon`,
#'   `elev`, `year`, `JD`, `month`, `day` and `date`.
#' @examples
#' \dontrun{
#' df <- summarize_data(df)
#' }
#' @export
summarize_data <- function(df) {
  grouped_data <- dplyr::group_by(df, station_name, merged_name, lat, lon, elev,
                                  year, JD, month, day, date)

  summarized_data <- dplyr::summarize(
    grouped_data,
    dplyr::across(
      c(t_air, RH, wind_sp, wind_dir, net_SW, net_LW, rn, sw_in, sr50,
        t_soil_1, t_soil_2, t_soil_3, t_soil_4, t_soil_5, t_soil_6,
        t_air_2, RH_2, t_water, t_water_2, water_depth, water_depth_corr),
      ~ if ("Wrigley" %in% merged_name) {
        if (sum(!is.na(.)) >= 1) mean(., na.rm = TRUE) else NA
      } else {
        if (sum(!is.na(.)) >= 19) mean(., na.rm = TRUE) else NA
      }
    ),
    total_precip = ifelse(sum(!is.na(total_precip)) >= 19, sum(total_precip, na.rm = TRUE), NA)
  )

  return(summarized_data)
}

###################################################################################################

#' Convert column classes of daily data
#'
#' Converts the columns of daily data to the appropriate class (numeric or
#' character) so that data sets can be bound together when merging.
#'
#' @param df Data frame.
#'
#' @return The data frame with appropriate column classes.
#' @note Meant to be applied to flagged and/or cleaned data.
#' @examples
#' \dontrun{
#' df <- convert_classes_daily(df)
#' }
#' @export
convert_classes_daily <- function(df) {

  char_cols <- c("station_name", "dataflag_AT", "dataflag_RH", "dataflag_Rn", "dataflag_WS", "dataflag_WD",
                 "dataflag_ISW", "dataflag_SD", "dataflag_NR", "dataflag_NSW", "dataflag_NLW", "merged_name")

  num_cols <- c("year", "JD", "month", "day", "t_air", "RH", "wind_sp", "wind_dir", "new_SW", "net_LW", "rn", "sw_in",
                "sr50", "t_soil_1", "t_soil_2", "t_soil_3", "t_soil_4", "t_soil_5", "t_soil_6", "t_air_2", "RH_2", "t_water",
                "t_water_2", "water_depth", "water_depth_corr", "total_precip")

  char_cols <- intersect(char_cols, names(df))
  num_cols <- intersect(num_cols, names(df))

  df[char_cols] <- lapply(df[char_cols], as.character)
  df[num_cols] <- lapply(df[num_cols], as.numeric)

  return(df)
}

###################################################################################################

#' Remove duplicate rows of data
#'
#' Creates a temporary datetime column from `date` and `hour`, removes all rows
#' with a duplicated datetime, then drops the temporary column.
#'
#' @param data Data frame with `date` and `hour` columns.
#'
#' @return The data frame without duplicated rows.
#' @note Use when each site is its own data frame, after binding new data to
#'   existing data.
#' @examples
#' \dontrun{
#' df <- remove_duplicates(df)
#' }
#' @export
remove_duplicates <- function(data) {
  data$DateTime <- as.POSIXct(paste(data$date, data$hour), format = "%Y-%m-%d %H")
  data <- data[!duplicated(data$DateTime), ]
  data <- subset(data, select = -DateTime)
}

###################################################################################################

#' Create or format date, year, month, day, JD and hour columns
#'
#' @param data Data frame with a `date` column.
#'
#' @return The data frame with year, month, day, JD and hour columns.
#' @examples
#' \dontrun{
#' df <- ymd_cols(df)
#' }
#' @export
ymd_cols <- function(data) {
  data$date <- as.Date(data$date, format = "%Y-%m-%d")
  data$year <- format(data$date, "%Y")
  data$month <- format(data$date, "%m")
  data$day <- format(data$date, "%d")
  data$JD <- as.numeric(format(data$date, "%j"))
  data$hour <- as.numeric(format(data$date, "%H"))
  return(data)
}

###################################################################################################

#' Convert column classes of a climate data frame
#'
#' @param x Data frame.
#'
#' @return The data frame with converted column classes.
#' @note Columns and classes are pre-assigned within the function. Used in
#'   FTS_bind and climate_bindfiles.
#' @examples
#' \dontrun{
#' df <- convert_classes(df)
#' }
#' @export
convert_classes <- function(x) {
  char_cols <- c("station_name",
                 "station_notes",
                 "t_air_flag",
                 "RH_flag",
                 "rain_flag",
                 "wind_sp_flag",
                 "wind_dir_flag",
                 "sw_in_flag",
                 "sr50_flag",
                 "rn_flag",
                 "net_SW_flag",
                 "net_LW_flag",
                 "station_notes",
                 "water_depth_corr",
                 "water_depth_corr_flag")

  num_cols <- c("year", "JD", "month", "day", "hour", "t_air",
                "RH",
                "total_precip",
                "wind_sp",
                "wind_dir",
                "net_SW",
                "net_LW",
                "rn",
                "sw_in",
                "sr50",
                "t_soil_1",
                "t_soil_2",
                "t_soil_3",
                "t_soil_4",
                "t_soil_5",
                "t_soil_6",
                "t_air_2",
                "RH_2",
                "t_water",
                "t_water_2",
                "water_depth",
                "water_depth_corr",
                "lat", "lon", "elev")

  char_cols <- intersect(char_cols, names(x))
  num_cols <- intersect(num_cols, names(x))

  x[char_cols] <- lapply(x[char_cols], as.character)
  x[num_cols] <- lapply(x[num_cols], as.numeric)

  return(x)
}

###################################################################################################

#' Convert column classes of raw waters (GNWT) climate files
#'
#' Used when binding the raw waters climate files and FTS files together.
#'
#' @param x Data frame read from a raw waters climate file.
#'
#' @return The data frame with converted column classes.
#' @note "NAs introduced by coercion" warnings can be ignored - they come from
#'   `"NA"` strings that are not recognized as missing values.
#' @examples
#' \dontrun{
#' Daring_FTS <- convert_classes_waters(Daring_FTS)
#' }
#' @export
convert_classes_waters <- function(x) {

  char_cols <- c("Station", "dataflag_AT", "dataflag_RH", "dataflag_Rn", "dataflag_WS", "dataflag_WD",
                 "dataflag_ISW", "dataflag_SD", "dataflag_NR", "dataflag_NSW", "dataflag_NLW", "notes")

  num_cols <- c("Year", "JD", "Month", "Day", "Hour", "Air Temperature", "Relative Humidity", "Rainfall",
                "Wind Speed", "Wind direction", "Net SW Radiation", "Net LW Radiation", "Net Radiation",
                "Incoming SW Radiation", "Snow depth", "TS_1", "TS_2", "TS_3", "TS_4", "TS_5", "TS_6",
                "Air Temperature_2", "Relative Humidity_2", "Twater", "Twater_2", "DepthTW", "WDep_corr")

  char_cols <- intersect(char_cols, names(x))
  num_cols <- intersect(num_cols, names(x))

  x[char_cols] <- lapply(x[char_cols], as.character)
  x[num_cols] <- lapply(x[num_cols], as.numeric)

  return(x)
}

###################################################################################################

#' Standardize a parameter name
#'
#' Matches a user-supplied parameter (case-insensitive, partial) to the
#' standardized column name used in the climate data.
#'
#' @param parameter Character. The input parameter, e.g. `"precip"`, `"swe"`,
#'   `"mean temperature"`.
#'
#' @return The standardized parameter name.
#' @examples
#' parameter_name("precip")
#' parameter_name("swe")
#' @export
parameter_name <- function(parameter) {

  if (grepl(paste0("(?i)", parameter), "precipitation") == T |
      grepl(paste0("(?i)", parameter), "total_precip") == T) {
    parameter <- "total_precip"
  } else if (grepl(paste0("(?i)", parameter), "rainfall") == T |
             grepl(paste0("(?i)", parameter), "total_rain") == T) {
    parameter <- "rain"
  } else if (grepl(paste0("(?i)", parameter), "snowfall") == T |
             grepl(paste0("(?i)", parameter), "snow depth") == T |
             grepl(paste0("(?i)", parameter), "total_snow") == T) {
    parameter <- "total_snow"
  } else if (grepl(paste0("(?i)", parameter), "swe") == T |
             grepl(paste0("(?i)", parameter), "snow water equivalent") == T) {
    parameter <- "SWE"
  } else if (grepl(paste0("(?i)", parameter), "mean temperature") == T |
             grepl(paste0("(?i)", parameter), "mean_temp") == T) {
    parameter <- "mean_temp"
  } else if (grepl(paste0("(?i)", parameter), "minimum temperature") == T |
             grepl(paste0("(?i)", parameter), "min_temp") == T) {
    parameter <- "min_temp"
  } else if (grepl(paste0("(?i)", parameter), "maximum temperature") == T |
             grepl(paste0("(?i)", parameter), "max_temp") == T) {
    parameter <- "max_temp"
  } else if (grepl(paste0("(?i)", parameter), "RH") == T |
             grepl(paste0("(?i)", parameter), "relative humidity") == T) {
    parameter <- "RH"
  } else if (grepl(paste0("(?i)", parameter), "wind speed") == T |
             grepl(paste0("(?i)", parameter), "wind_speed") == T) {
    parameter <- "wind_speed"
  } else if (grepl(paste0("(?i)", parameter), "wind direction") == T |
             grepl(paste0("(?i)", parameter), "wind_dir") == T) {
    parameter <- "wind_dir"
  } else if (grepl(paste0("(?i)", parameter), "net shortwave radiation") == T |
             grepl(paste0("(?i)", parameter), "net_sw") == T) {
    parameter <- "net_SW"
  } else if (grepl(paste0("(?i)", parameter), "net longwave radiation") == T |
             grepl(paste0("(?i)", parameter), "net_lw") == T) {
    parameter <- "net_LW"
  } else if (grepl(paste0("(?i)", parameter), "net radiation") == T |
             grepl(paste0("(?i)", parameter), "nr") == T |
             grepl(paste0("(?i)", parameter), "rn") == T) {
    parameter <- "net_rad"
  } else if (grepl(paste0("(?i)", parameter), "incoming shortwave radiation") == T |
             grepl(paste0("(?i)", parameter), "sw_in") == T) {
    parameter <- "sw_in"
  } else {
    stop("Invalid parameter entered")
  }

  parameter
}

###################################################################################################

#' Split a climate data frame into one data frame per variable
#'
#' Creates a data frame for each variable containing the variable, its flag
#' column and the additional (station/date/time) columns. Used to prepare data
#' for the climate database (see `scripts/cd_prep.R`).
#'
#' @param df Climate data frame.
#' @param additional_columns Character. Station name, date, time and other
#'   columns to keep in every split data frame.
#' @param main_columns Character. Variable columns.
#' @param flag_columns Character. Flag columns corresponding to each variable
#'   (same order as `main_columns`).
#'
#' @return A named list of data frames, one per variable (named after the
#'   variable column).
#' @examples
#' \dontrun{
#' climatedf_list <- split_df(
#'   df = climatedf,
#'   additional_columns = additional_columns,
#'   main_columns = main_columns,
#'   flag_columns = flag_col
#' )
#' }
#' @export
split_df <- function(df, additional_columns, main_columns, flag_columns) {
  dfs <- list()

  for (i in seq_along(main_columns)) {
    main_col <- main_columns[i]
    flag_col <- flag_columns[i]

    if (main_col %in% names(df) & flag_col %in% names(df)) {
      # df name will be same as main_columns name - important for removing NAs
      new_df <- df[c(additional_columns, main_col, flag_col)]
      dfs[[paste(main_col)]] <- new_df
    } else {
      warning("Main column or flag column missing in dataframe.")
    }
  }

  return(dfs)
}

###################################################################################################

#' Remove rows where the variable is NA
#'
#' For each data frame in a list created by [split_df()], removes the rows
#' where the variable (the column with the same name as the list element) is
#' `NA`. Used in preparation for loading into the climate database.
#'
#' @param climatedf_list Named list of data frames, one per variable.
#'
#' @return The list of data frames with NA rows removed.
#' @examples
#' \dontrun{
#' climatedf_list <- remove_na_rows(climatedf_list)
#' # To extract a data frame from the list:
#' rain <- climatedf_list[["rain_mm"]]
#' }
#' @export
remove_na_rows <- function(climatedf_list) {
  for (df_name in names(climatedf_list)) {
    df <- climatedf_list[[df_name]]
    col_name <- df_name

    df <- df[!is.na(df[[col_name]]), ] # remove NAs where colname = dfname

    climatedf_list[[df_name]] <- df # update list
  }
  return(climatedf_list)
}
