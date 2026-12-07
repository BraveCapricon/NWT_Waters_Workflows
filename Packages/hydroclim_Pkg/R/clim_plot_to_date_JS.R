# clim_plot_to_date (JS version) - see roxygen docs above the function below

# Function to plot climate data to the current date as a boxplot

# NOTE:
# the start date is always the most recent 1st of the water_year_start month
# before end_date (e.g. Oct 1 or Apr 1). There is no start date argument.
# use water_year = TRUE when that window crosses Jan 1 (Jan-Mar bulletins) -
# see ?clim_plot_to_date

# ---------------------------------------------------------------------------
# Helper 1: returns "st"/"nd"/"rd"/"th" for a given day number (1, 2, 3, 11, 21...)
# ---------------------------------------------------------------------------
#' Ordinal suffix for a day number
#'
#' @param n Integer day number.
#' @return `"st"`, `"nd"`, `"rd"` or `"th"`.
#' @keywords internal
#' @export
ordinal_suffix <- function(n) {
  if (n %in% 11:13) return("th")
  switch(as.character(n %% 10),
         "1" = "st",
         "2" = "nd",
         "3" = "rd",
         "th")
}

# ---------------------------------------------------------------------------
# Helper 2: builds the plotmath subtitle expression, e.g.
#   April 1^st 2026 to July 8^th 2026
# from two Date objects, so it always matches whatever start_date/end_date
# the function actually used (no manual editing needed).
# ---------------------------------------------------------------------------
#' Build an ordinal date-range subtitle
#'
#' @param start_date,end_date Dates. If `end_date` is today (or later),
#'   yesterday is shown, since today's climate data are not complete yet.
#' @return A plotmath expression.
#' @keywords internal
#' @export
make_ordinal_subtitle <- function(start_date, end_date) {

  # start date in subtitle
  start_date <- as.Date(start_date)
  # end date in subtitle
  # FIX: was `if (end_date <- Sys.Date())`, which *assigned* today's date, so
  # the subtitle always showed yesterday whatever end_date was passed
  if (as.Date(end_date) >= Sys.Date()){
    end_date <- Sys.Date()-1
  } else {
    end_date <- as.Date(end_date)
    }

  build_part <- function(d) {
    day   <- as.integer(format(d, "%d"))
    month <- format(d, "%B")
    year  <- format(d, "%Y")
    list(month = month, day = day, suffix = ordinal_suffix(day), year = year)
  }

  s <- build_part(start_date)
  e <- build_part(end_date)

  bquote(
    paste(.(s$month) ~ .(s$day)^.(as.name(s$suffix)), ", ", .(s$year),
          " to ", .(e$month) ~ .(e$day)^.(as.name(e$suffix)), ", ", .(e$year))
  )
}

# Example (must not run at top level inside a package):
# make_ordinal_subtitle(start_date = "2026-07-01", end_date = Sys.Date())

#' clim_plot_to_date
#'
#' Returns a boxplot of cumulative climate data from the start of the (water)
#' year up to `end_date`, for one or more communities, highlighting
#' `select_year`.
#'
#' The total always starts on the most recent 1st of the `water_year_start`
#' month before `end_date`, and runs to `end_date`. Every earlier year is
#' summed over the same days, so all years are compared to the same date.
#'
#' **Which `water_year` to use.** It only matters for how the days are
#' grouped into years, and what `select_year` means:
#'
#' | Bulletin month | `water_year_start` | Window | `water_year` | `select_year` |
#' |---|---|---|---|---|
#' | Oct-Dec | `10` | Oct 1 to date | `FALSE` | calendar year, e.g. `2026` |
#' | Jan-Mar | `10` | Oct 1 (last year) to date | `TRUE` | water year, e.g. `2027` |
#' | Apr-Sep | `4` | Apr 1 to date | `FALSE` | calendar year, e.g. `2026` |
#'
#' The rule: use `TRUE` whenever the window crosses 1 January. With `FALSE`,
#' a window from 1 October to 15 February would be split in two at
#' 1 January, and each half summed separately. For windows inside one
#' calendar year both settings give the same totals, and `FALSE` simply lets
#' `select_year` be the calendar year. [bulletin_settings()] picks these
#' values for any date.
#'
#' @param site Character vector of community names.
#' @param parameter Character. Climate parameter (see [clim_parameter()]).
#' @param select_year Year (or water year) to highlight.
#' @param water_year_start Integer month (1-12) the accumulation starts in.
#' @param start_year,end_year Historic period.
#' @param end_date Last date included (default today).
#' @param max_missing_days Currently unused (manual-edit block is commented out).
#' @param y_min,y_max Optional y-axis limits (set both).
#' @param plot_break Currently unused.
#' @param select_year_point_size,historic_point_size Point sizes.
#' @param legend_position Legend position.
#' @param save Logical. Save the plot? Saved to `save_path` if that variable
#'   exists (e.g. in the global environment), otherwise the working directory.
#' @param plot_width,plot_height Plot size in cm.
#' @param dpi Resolution.
#' @param file_name File name without extension.
#' @param extension File extension / device, e.g. `"png"`.
#' @param water_year Logical. `TRUE` sums each year's window by water year,
#'   so `select_year` is a water year. `FALSE` sums by calendar year, so
#'   `select_year` is a calendar year. Must be `TRUE` when the window crosses
#'   1 January (Jan-Mar bulletins with `water_year_start = 10`). See Details.
#'   A water year is named by the calendar year it **ends** in: with
#'   `water_year_start = 10`, water year 2027 runs 2026-10-01 to 2027-09-30.
#' @param title Plot title (default: parameter title).
#' @param subtitle Plot subtitle (default: auto "Month Day, Year to Month Day, Year").
#' @return A ggplot2 object of climate data
#' @export

clim_plot_to_date <- function(
  site = c("Mackenzie"),
  parameter = "precip",
  select_year = lubridate::year(Sys.Date()),
  water_year_start = 4,
  start_year = 1950,
  end_year = 2025,
  end_date = Sys.Date(),
  max_missing_days = 10,
  y_min = NA,
  y_max = NA,
  plot_break = FALSE,
  select_year_point_size = 2,
  historic_point_size = 1,
  legend_position = c(0.1, 0.95),
  save = FALSE,
  plot_width = 16, #usually 18
  plot_height = 10, #usually 11
  dpi = 900,
  file_name = "adjusted climate plot",
  extension = "png",
  water_year = T,
  title = NULL,     # NEW: pass your own plot title, e.g. "Cumulative precipitation for select NWT communities"
  subtitle = NULL   # NEW: pass your own subtitle, OR leave NULL and it auto-builds "Month Day^st, Year to Month Day^th, Year"
  )

{

  # Define variables
  parameter <- clim_parameter(parameter = parameter)[[1]]
  plot_title <- clim_parameter(parameter = parameter)[[2]]
  y_axis_title <- clim_parameter(parameter = parameter)[[3]]
  point_colour <- clim_parameter(parameter = parameter)[[4]]

  # Manually adjust 'today' to the end_date
  end_date <- as.Date(end_date)
  today <- end_date

  plot_data <- clim_calc_daily(
    site = site,
    parameter = parameter,
    start_year = start_year,
    end_year = end_year,
    select_year = select_year, # SUGGESTION: JS changed was "select_years = select_year"
    water_year_start = water_year_start
    )

  #plot_data <- dplyr::select(plot_data, -CalendarYear)

  # Remove NA values at end of year for each site
  plot_data <- dplyr::filter(plot_data, Date <= today)

  # Find current julian day of the water year (i.e. 1 = first day of water year)
  today <- as.Date(end_date) # SUGGESTION - already done above, maybe can be removed

  # Safety check: stops script if today is missing
  stopifnot(!is.na(today))

  # compute start date of current water year
  wy_start_date <- as.Date(sprintf(
    "%d-%02d-01",
    ifelse(lubridate::month(today) >= water_year_start,
           lubridate::year(today),
           lubridate::year(today) - 1L),
    water_year_start
    ))

  # Logic:
  #
  #   If current month >= water year start (e.g., Oct = 10):
  #   -> WY started this year
  # Else:
  #   -> WY started last year
  #
  # Example:
  #
  #   today = 2026-03-15, water_year_start = 10
  # -> WY start = 2025-10-01


  # Computes day number within water year
  # Example: Oct 1 = day 1; Mar 15 ~ day ~166
  today_JD <- as.integer(today - wy_start_date) + 1L

  # Filter out:
  # Filter 1) all data after current julian day (only keep up to Julian day)
  # Filters all historical years to that same day so you can compare "apples to apples" (e.g., comparing mid-winter 2025 to mid-winter of every year since 1950).
  # Filter 2) Drop the earliest water year entirely

  plot_data <- dplyr::filter(plot_data, DayofYear <= today_JD,
                             WaterYear > min(plot_data$WaterYear, na.rm = T))

  # Filter summary_data to max_missing_days argument

  # water year definition -----
  if(water_year== TRUE){

    plot_data <- dplyr::reframe(dplyr::group_by(plot_data, Site, WaterYear),
                                Value = sum(Value, na.rm = T),
                                MissingDays = sum(Count))
  }else{
    plot_data <- dplyr::reframe(dplyr::group_by(plot_data, Site, CalendarYear),
                                Value = sum(Value, na.rm = T),
                                MissingDays = sum(Count))
  }

  #use the line below to manually edit values

  # if (water_year == TRUE) {
  #   plot_data$MissingDays[plot_data$Site=="Fort Liard"   & plot_data$WaterYear==2025] <- 0
  #   } else {
  #   plot_data$MissingDays[plot_data$Site=="Fort Liard"   & plot_data$CalendarYear==2025] <- 0
  #   plot_data$MissingDays[plot_data$Site=="Fort Simpson" & plot_data$CalendarYear==2026] <- 0
  # }
  #
  # plot_data <- dplyr::filter(plot_data, MissingDays <= max_missing_days)
  #
  # if (water_year == TRUE) {
  #   plot_data$Value[plot_data$Site=="Fort Liard"   & plot_data$WaterYear==2025] <- 0 # NEED TO CHECK THIS AGAIN
  #   } else {
  #   plot_data$Value[plot_data$Site=="Fort Liard"   & plot_data$CalendarYear==2025] <- 212
  #   plot_data$Value[plot_data$Site=="Fort Simpson" & plot_data$CalendarYear==2026] <- 126.6
  # }

  # plot_data$MissingDays[plot_data$Site=="Fort Liard"&plot_data$WaterYear==2025] <- 0
  # plot_data$MissingDays[plot_data$Site=="Fort Simpson"&plot_data$WaterYear==2026] <- 0
  #
  # plot_data <- dplyr::filter(plot_data, MissingDays <= max_missing_days)
  #
  # plot_data$Value[plot_data$Site=="Fort Liard"&plot_data$WaterYear==2025] <- 212 #ER - updated using ECCC and FTS values
  # plot_data$Value[plot_data$Site=="Fort Simpson"&plot_data$WaterYear==2026] <- 126.6 #JS - updated using FTS values (ECCC data missing for 10+ days in July)

  # water year definition -----
  # Choose a year to highlight on the plot

  if(water_year== TRUE){
    plot_year <- plot_data$WaterYear == select_year
  } else{
    plot_year <- plot_data$CalendarYear == select_year
  }

  plot_data$Site <- ordered(plot_data$Site, site)

  # ---------------------------------------------------------------------
  # NEW: resolve title / subtitle
  # ---------------------------------------------------------------------

  # If the user didn't supply a title, fall back to the parameter's default title
  if (is.null(title)) {
    title <- plot_title
  }

  # If the user didn't supply a subtitle, auto-build it from the actual
  # start date (water year start OR Jan 1st of select_year) and end_date
  if (is.null(subtitle)) {
    # FIX: the water-year branch was hard-coded to paste0(select_year, "-10-01"),
    # i.e. the wrong month when water_year_start != 10 and the wrong year
    # (fasstr names a water year by the year it ENDS in, e.g. WY 2027 starts
    # 2026-10-01).
    subtitle_start_date <- if (water_year == FALSE) {
      wy_start_date
    } else {
      as.Date(sprintf("%d-%02d-01",
                      if (water_year_start == 1) select_year else select_year - 1L,
                      water_year_start))
    }
    subtitle <- make_ordinal_subtitle(subtitle_start_date, end_date)
  }

  # Although the script doesn't explicitly calculate percentiles,
  # they are automatically inferred by geom_boxplot() from the grouped plot_data$Value for each Site.
  # The IQR (25th-75th percentile), median (50th), and whiskers (min/max or ~2.5th/97.5th)

  plot <-  ggplot2::ggplot(plot_data, ggplot2::aes(x = Site, y = Value, group = Site)) +
    ggplot2::geom_boxplot(notch = F, outlier.shape = NA) +
    ggplot2::geom_jitter(data = plot_data[!plot_year, ], colour = "grey", alpha = 0.75, size = historic_point_size) +
    ggplot2::geom_point(data = plot_data[plot_year, ], ggplot2::aes(colour = "red"), alpha = 1, size = select_year_point_size) +
    ggplot2::theme_classic() +
    ggplot2::scale_colour_manual(name = "", labels = paste(select_year), values = point_colour) +
    ggplot2::theme(legend.position = legend_position, axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = "Location",
      y = y_axis_title)

  # Define y-axis - the below makes it in a way so that BOTH y_min and y_max should be defined
  if(!is.na(y_min) == TRUE) {
    plot <- plot +
      ggplot2::ylim(y_min, y_max)
  }

  if (!is.na(y_max)) {
    sel_vals <- plot_data$Value[plot_year]
    if (length(sel_vals) > 0 && any(sel_vals > y_max, na.rm = TRUE)) {
      warning("Selected-year value exceeds y_max; points may be clipped.")
    }
  }

  if(save == TRUE) {
    ggplot2::ggsave(paste0(file_name, ".", extension), plot = plot, device = extension,
                    path = ifelse(exists("save_path"), save_path, getwd()),
                    scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)
  }

  plot

}


############################################################################

# This is used to handle outliers in precipitation (or similar) so they don't squash the rest of the distribution.

# if(plot_break = T) {
#
#   max_value <- roundUp(max(plot_data$Value), 10)
#   n <- length(plot_data$Value)
#   next_value <- sort(plot_data$Value, partial = n-1)[n-1]
#
#   plot <- plot +
#     ggbreak::scale_y_break(c(next_value + 5, max_value - 30), ticklabels = max_value) +
#     ggplot2::theme(legend.position = "top")
#
# }



### Example automatic subtitle-----
# clim_plot_to_date(
#   site = c("Fort Smith", "Hay River", "Fort Simpson", "Yellowknife", "Norman Wells", "Inuvik"),
#   parameter = "precip",
#   select_year = 2026,
#   water_year_start = 4,
#   end_date = Sys.Date(),
#   max_missing_days = 10,
#   y_min = 0,
#   legend_position = c(0.5, 0.99),
#   save = TRUE,
#   title = "Cumulative precipitation for select NWT communities", # <- just set it here now
#   # subtitle left out on purpose -> auto-generated as "April 1st, 2026 to July 8th, 2026"
#   file_name = paste0("Total Precip for Select NWT communities", "_", Sys.Date()),
#   extension = "png",
#   plot_width = 20,
#   plot_height = 10,
#   water_year = FALSE
# )

### Example with a fully custom subtitle -----
# clim_plot_to_date(
#   site = c("Fort Liard", "Fort Nelson", "Fort Simpson", "Watson Lake"),
#   parameter = "precip",
#   select_year = 2026,
#   water_year_start = 10,
#   end_date = Sys.Date(),
#   max_missing_days = 10,
#   y_min = 0,
#   legend_position = c(0.5, 0.99),
#   save = TRUE,
#   title = "Cumulative precipitation for BC/NWT communities in the Liard River basin",
#   subtitle = "Water year 2025/2026 to date", # <- overrides the auto-generated one
#   file_name = paste0("Total Precip for Liard River Basin", "_", Sys.Date()),
#   extension = "png",
#   plot_width = 20,
#   plot_height = 10,
#   water_year = TRUE
# )
