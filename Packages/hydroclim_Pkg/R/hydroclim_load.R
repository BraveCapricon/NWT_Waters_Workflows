# Function: This script is for defining parameter based on multiple potential user inputs
# handles error

# 1) hydro_parameter() ----

# This function is designed to take a human-friendly input
# like "Flow", "Discharge", "Level", etc.,
# and convert it into a standardized parameter name, numeric HYDAT code,
# and y-axis label for plots.

#' Standardize a hydrometric parameter name
#'
#' Converts a human-friendly input ("Flow", "Discharge", "Q", "Level", ...)
#' into a standardized parameter name, HYDAT parameter code and y-axis label.
#'
#' @param parameter Character. E.g. `"flow"`, `"discharge"`, `"level"`.
#' @return A list: parameter name, HYDAT parameter code, y-axis title.
#' @keywords internal
#' @export
hydro_parameter <- function(parameter)

{
# 1st if condition (Flow detection)
if(grepl(paste0("(?i)", parameter), "Flows") == T |
   grepl(paste0("(?i)", parameter), "Discharge") == T |
   grepl(paste0("(?i)", parameter), "Q") == T) {

  parameter <- "Flow"
  parameter_num <- 47 # give a code of 47 as the parameter number for flow (same code as HYDAT)
  y_axis_title <- expression(paste("Discharge (m"^3, " s"^-1,")"))

} else if(grepl(paste0("(?i)", parameter), "Water _ Levels") == T) {

  parameter <- "Level"
  parameter_num <- 46 # give a code of 48 as the parameter number for level (same code as HYDAT)
  y_axis_title <- "Water Level (m)"

} else {

  stop("Parameter selection is invalid. Input must be 'Flows' or 'Levels'")

}
  as.list(c(parameter, parameter_num, y_axis_title))

}


# Jad_Suggested Change to hydro_parameter() -----
# hydro_parameter <- function(parameter) {
#   # Convert to lowercase for simple matching
#   p <- tolower(parameter)
#
#   # Detect FLOW parameters
#   if (grepl("flow|discharge|\\bq\\b", p)) {
#     parameter <- "Flow"
#     parameter_num <- 47    # HYDAT parameter code for discharge
#     y_axis_title <- expression(paste("Discharge (m"^3, " s"^-1,")"))
#
#     # Detect LEVEL parameters
#   } else if (grepl("level|stage|water", p)) {
#     parameter <- "Level"
#     parameter_num <- 46    # HYDAT parameter code for water level
#     y_axis_title <- "Water Level (m)"
#
#     # Anything else: stop
#   } else {
#     stop("Parameter selection is invalid. Use 'Flow' or 'Level'.")
#   }
#
#   # Return as list
#   as.list(c(parameter, parameter_num, y_axis_title))
# }



# 2) clim_parameter() ----
# uses grepl() which is case-insensitive and ignoring spaces/underscores

# You give it a string like "precip", "rainfall", "snow", "T_air", etc.,
# and it returns a list of 5 elements containing everything the rest of your workflow needs to as example below:

# 1) parameter <- "total_precip"
# 2) plot_title <- "Total Precipitation"
# 3) y_axis_title <- "Precipitation (mm)"
# 4) point_colour <- "blue4"
# 5) parameter_operator <- getFunction("sum")


#' Standardize a climate parameter name
#'
#' Case-insensitive matching that ignores spaces/underscores.
#'
#' @param parameter Character. E.g. `"precip"`, `"rain"`, `"snow"`, `"SWE"`,
#'   `"mean_temp"`, `"min_temp"`, `"max_temp"`.
#' @return A list of 5: parameter column name, plot title, y-axis title,
#'   point colour, and the summary function (`sum` or `mean`).
#' @keywords internal
#' @export
clim_parameter <- function(parameter) {

  #### 🔹Precip (mm) -----
  if(grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "precipitation")) == T |
     grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "total_precip")) == T) {
    parameter <- "total_precip"
    plot_title <- "Total Precipitation"
    y_axis_title <- "Precipitation (mm)"
    point_colour <- "blue4"
    parameter_operator <- getFunction("sum")

    #### 🔹Rain (mm) -----
    } else if (grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "rainfall")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "total_rain")) == T) {
    parameter <- "rain"
    plot_title <- "Total Rain"
    y_axis_title <- "Rain (mm)"
    point_colour <- "blue4"
    parameter_operator <- getFunction("sum")

    #### 🔹Snow (cm) -----
    } else if (grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "snowfall")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "snow depth")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "total_snow")) == T) {
    parameter <- "total_snow"
    plot_title <- "Total Snowfall"
    y_axis_title <- "Snowfall (cm)"
    point_colour <- "blue4"
    parameter_operator <- getFunction("sum")

    #### 🔹SWE (mm) -----
    } else if (grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "swe")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "snow water equivalent")) == T) {
    parameter <- "SWE"
    plot_title <- "Total Snow Water Equivalent (SWE)"
    y_axis_title <- "SWE (mm)"
    point_colour <- "blue4"
    parameter_operator <- getFunction("sum")

    #### 🔹Mean Temp -----
    } else if (grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "mean temperature")) == T |
             grepl(paste0("(?i)", parameter), "T_air") == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "mean air temperature")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "mean_temp")) == T) {
    parameter <- "mean_temp"
    plot_title <- "Air Temperatures"
    y_axis_title <- "Daily Mean Temperature (\u00B0C)"
    point_colour <- "red"
    parameter_operator <- getFunction("mean")

    #### 🔹Min Temp -----
    } else if (grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "minimum temperature")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "min_temp")) == T){
    parameter <- "min_temp"
    plot_title <- "Air Temperatures"
    y_axis_title <- "Mean Minimum Temperature (\u00B0C)"
    point_colour <- "red"
    parameter_operator <- getFunction("mean")

    #### 🔹Max Temp -----
    } else if (grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "maximum temperature")) == T |
             grepl(paste0("(?i)", gsub("[ _]", "", parameter)), gsub("[ _]", "", "max_temp")) == T) {
    parameter <- "max_temp"
    plot_title <- "Air Temperatures"
    y_axis_title <- "Mean Maximum Temperature (\u00B0C)"
    point_colour <- "red"
    parameter_operator <- getFunction("mean")

  } else {

    stop("Parameter selection is invalid. Input must be 'Precipitation', 'Rain',
         'Snow', 'SWE', 'Mean Temp', 'Max Temp', or 'Min Temp'")

  }

  as.list(c(parameter, plot_title, y_axis_title, point_colour, parameter_operator))

}

# 3) Ensure station_number ----
# Ensure that a variable called "station_number" exists before proceeding

#' Check that a station_number exists
#'
#' @param parameter Unused.
#' @keywords internal
#' @export
data_check <- function(parameter) {
  if (is.null(station_number))
    stop("Must select one of station_number arguments to supply data.",
         call. = FALSE)
}

# 4) analysis_prep() ----
# This function does the following:
# 1) Fills in missing daily dates (so there are no gaps)
# 2) Adds columns like WaterYear, Month, DayofYear, etc.
# 3) Optionally creates a synthetic “AnalysisDate” column — a pseudo-date for plotting seasonal data aligned to a custom water year.

#if your water year starts in April, DayofYear = 1 becomes April 1, and DayofYear = 100 becomes July 9

#' Prepare a daily time series for analysis
#'
#' Fills missing dates and adds date variables (WaterYear, Month, DayofYear,
#' ...) using `fasstr`. Optionally adds an `AnalysisDate` column for plotting
#' seasonal data aligned to a custom water year.
#'
#' @param data Data frame with `Date` and `Value` columns.
#' @param water_year_start Integer month (1-12) the water year starts in.
#' @param date Logical. Add an `AnalysisDate` column?
#' @return The prepared data frame.
#' @keywords internal
#' @export
analysis_prep <- function (data, water_year_start, date = FALSE)
{
  data <- fasstr::fill_missing_dates(data = data, water_year_start = water_year_start)
  data <- fasstr::add_date_variables(data = data, water_year_start = water_year_start)
  if (date) { # if date = True, create a new column called AnalysisDate t help plotting time series
    if (water_year_start == 1) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-12-31")
    }
    else if (water_year_start == 2) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-01-31")
    }
    else if (water_year_start == 3) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-02-28")
    }
    else if (water_year_start == 4) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-03-31")
    }
    else if (water_year_start == 5) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-04-30")
    }
    else if (water_year_start == 6) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-05-31")
    }
    else if (water_year_start == 7) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-06-30")
    }
    else if (water_year_start == 8) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-07-31")
    }
    else if (water_year_start == 9) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-08-31")
    }
    else if (water_year_start == 10) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-09-30")
    }
    else if (water_year_start == 11) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-10-31")
    }
    else if (water_year_start == 12) {
      data$AnalysisDate <- as.Date(data$DayofYear, origin = "1899-11-30")
    }
  }
  data
}

# 5) novalues_error() ----
#Stops execution if all values are NA, to prevent plotting empty graphs.

#' Stop if all values are NA
#'
#' @param values Numeric vector.
#' @keywords internal
#' @export
no_values_error <- function (values)
{
  if (all(is.na(values)))
    stop("All daily values are NA, select or filter data for years with data.",
         call. = FALSE)
}


# 6) exclude_bennett() -----
#Returns 1972 as the cutoff year if the Post-Bennett Dam flag is true.

#' Post-Bennett Dam cutoff year
#'
#' @param after_bennett Logical. If `TRUE`, returns 1972.
#' @return 1972 when `after_bennett` is `TRUE`.
#' @keywords internal
#' @export
exclude_bennett <- function (after_bennett)
{
  if(after_bennett == T) {
    historic_min = 1972
  }
  historic_min
}

# 7) roundUp() ----
# Function to round a value up to the nearest number

#' Round a value up to the nearest multiple
#'
#' @param x Numeric.
#' @param to Multiple to round up to (default 10).
#' @keywords internal
#' @export
roundUp <- function(
    x,
    to = 10)
{
  to*(x%/%to + as.logical(x%%to))
}


# 8) `%>%` operator ----
# Now imported from magrittr and re-exported in R/hydroclim-package.R
# (was: `%>%` <- magrittr::`%>%`)

# 9) tidyhydat ----
# Packages must not call library(); tidyhydat is listed in Imports and all
# calls use tidyhydat:: explicitly (was: library(tidyhydat))




