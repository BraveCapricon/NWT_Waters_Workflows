#' clim_plot_monthly
#'
#' Returns a boxplot of monthly climate data
#'
#' One box per month for `start_year`-`end_year`, with `select_year` drawn on
#' top as points. The months shown run from `water_year_start` to
#' `water_year_end`.
#'
#' **Which `water_year` to use.** The bulletin uses two windows, and
#' [bulletin_settings()] picks the right one for any date:
#'
#' | Window | `water_year_start`, `water_year_end` | `water_year` | `select_year` |
#' |---|---|---|---|
#' | Winter: Oct-Mar (bulletins Oct-Mar) | `10`, `3` | `TRUE` | the water year, e.g. `2027` for Oct 2026-Mar 2027 |
#' | Summer: Apr-Sep (bulletins Apr-Sep) | `4`, `9` | `FALSE` | the calendar year, e.g. `2026` |
#'
#' The winter window crosses 1 January, so it needs `water_year = TRUE` to
#' keep October-December and January-March of the same winter together.
#' With `FALSE`, `select_year = 2026` would highlight January-March 2026
#' (last winter) next to October-December 2026 (this winter).
#'
#' @param site Character. One community name.
#' @param parameter Character. Climate parameter (see [clim_parameter()]).
#' @param select_year Year to highlight.
#' @param water_year_start,water_year_end First / last month shown.
#' @param water_year Logical. `TRUE` groups months by water year, so
#'   `select_year` is a water year. `FALSE` groups them by calendar year.
#'   Use `TRUE` for windows that cross 1 January (Oct-Mar) and `FALSE` for
#'   windows inside one calendar year (Apr-Sep). See Details.
#'   A water year is named by the calendar year it **ends** in: with
#'   `water_year_start = 10`, water year 2027 runs 2026-10-01 to 2027-09-30.
#' @param start_year,end_year Historic period.
#' @param max_missing_days Months with more missing days are dropped.
#' @param y_min,y_max Optional y-axis limits.
#' @param select_year_point_size,historic_point_size Point sizes.
#' @param legend_position Legend position.
#' @param save Logical. Save the plot? Saved to `save_path` if that variable
#'   exists (e.g. in the global environment), otherwise the working directory.
#' @param plot_width,plot_height Plot size in cm.
#' @param dpi Resolution.
#' @param file_name File name without extension.
#' @param extension File extension / device, e.g. `"png"`.
#' @return A ggplot2 object of monthly climate data
#' @export

# Function to plot monthly climate data as a boxplot

# VERY IMPORTANT
# 1) water_year = TRUE for the Oct-Mar winter window (bulletins from October
# to March, select_year = the water year), water_year = FALSE for the Apr-Sep
# summer window (select_year = the calendar year). bulletin_settings() works
# this out for any date - see the help page (?clim_plot_monthly).


# 2)to be able to control y_min and y_max in this plot, you should
# specify the values of both in your arguments; i.e., if you only
# specify the value of y_max, it will take the default value, but
# if you specify y_max and y_min it will take what you specified


clim_plot_monthly <- function(
    site,
    parameter,
    select_year,
    water_year_start = 10,
    water_year_end = 3,
    water_year = TRUE, # TRUE for the Oct-Mar window, FALSE for Apr-Sep
    start_year = 1950,
    end_year = 2025,
    max_missing_days = 3,
    y_min = NA,
    y_max = NA,
    select_year_point_size = 2,
    historic_point_size = 1,
    legend_position = c(0.1, 0.95),
    save = FALSE,
    plot_width = 16,
    plot_height = 10,
    dpi = 900,
    file_name = "Default climate plot",
    extension = "png"
)

{

  if(length(site) > 1) {
    stop("Only one site can be included for monthly plots. Try using annual plots instead")
  }

  # Define Variables  ----
  parameter <- clim_parameter(parameter = parameter)[[1]]
  plot_title <- clim_parameter(parameter = parameter)[[2]]
  y_axis_title <- clim_parameter(parameter = parameter)[[3]]
  point_colour <- clim_parameter(parameter = parameter)[[4]]

  # Data Prep -----
  summary_data <- clim_calc_monthly(
    site = site,
    parameter = parameter,
    start_year = start_year,
    end_year = end_year,
    select_year = select_year,
    water_year_start = water_year_start,
    water_year = water_year
  )

  # Recorded period  ------
  # BELOW BLOCK on Recorded period added by JS on Nov 3
  # Extract actual available years (ignoring gaps)

  # time_series_data <- clim_calc_daily(
  #   site = site,
  #   parameter = parameter,
  #   start_year = "1900",
  #   end_year = as.numeric(format(Sys.Date(), "%Y"))
  # )
  #
  # # get vector of years where you actually have data
  # years_available <- time_series_data %>%
  #   dplyr::filter(!is.na(Value))%>%
  #   dplyr::pull(CalendarYear) %>%
  #   unique()%>%
  #   sort()
  #
  # # Compute start/end years
  # first_year <- min(years_available, na.rm = TRUE)
  # last_year  <- max(years_available, na.rm = TRUE)
  #
  # # Detect gaps (Give me all years between first_year and last_year that are missing from years_available)
  # all_years_full <- seq(first_year, last_year) # get sequence from start to end
  # missing_years  <- setdiff(all_years_full, years_available) # returns elements in all_years_full that are not in years_available
  #
  # # Build a subtitle based on completeness (show record length)
  # record_length <- length(years_available)
  #
  # # Find continuous runs
  # runs <- split(years_available, cumsum(c(1, diff(years_available) != 1)))
  #
  # periods <- sapply(runs, function(x){
  #   if(length(x) == 1) x
  #   else paste0(min(x), "-", max(x))
  # })
  #
  # period_string <- paste(periods, collapse = "; ")
  #
  # subtitle_text <- paste0(
  #   "Record Length: ", record_length,
  #   " years | Period of Record: ", period_string
  # )

  # Plot Data ----

  plot_data <- summary_data

  #The line below is for manually editing station data (when weathercan precip stations arent good)
  if ("total_precip" %in% plot_data$Parameter) {
  #if(unique(plot_data$Parameter) == "total_precip"){
    plot_data$MissingDays[plot_data$Site=="Fort Simpson"&plot_data$Year==2024&plot_data$MonthName =="Jun"] <- 0
    plot_data$MissingDays[plot_data$Site=="Fort Simpson"&plot_data$Year==2024&plot_data$MonthName =="Jul"] <- 0
    plot_data$MissingDays[plot_data$Site=="Peace River"&plot_data$Year==2024&plot_data$MonthName =="Jul"] <- 0
    plot_data$MissingDays[plot_data$Site=="Inuvik"&plot_data$Year==2024&plot_data$MonthName =="Jul"] <- 0
    plot_data$MissingDays[plot_data$Site=="Inuvik"&plot_data$Year==2025&plot_data$MonthName =="May"] <- 0
    plot_data$MissingDays[plot_data$Site=="Inuvik"&plot_data$Year==2025&plot_data$MonthName =="Jun"] <- 0
    plot_data$MissingDays[plot_data$Site=="Fort McPherson"&plot_data$Year==2026&plot_data$MonthName =="Jun"] <- 0
    plot_data$MissingDays[plot_data$Site=="Fort McPherson"&plot_data$Year==2026&plot_data$MonthName =="Jul"] <- 0
    plot_data$MissingDays[plot_data$Site=="Fort Simpson"&plot_data$Year==2026&plot_data$MonthName =="Jul"] <- 0
  }

  # Filter summary_data to max_missing_days argument
  plot_data <- dplyr::filter(plot_data, MissingDays <= max_missing_days)

  if(unique(plot_data$Parameter) == "total_precip"){
    #The line below is for manually editing Fort Simpson June precip
    plot_data$Value[plot_data$Site=="Fort Simpson"&plot_data$Year==2024&plot_data$MonthName == "Jun"] <- 32.1 #pulled from FTS stn
    plot_data$Value[plot_data$Site=="Fort Simpson"&plot_data$Year==2024&plot_data$MonthName == "Jul"] <- 59.6 #pulled from FTS stn
    plot_data$Value[plot_data$Site=="Peace River"&plot_data$Year==2024&plot_data$MonthName == "Jul"] <- 49.8 #pulled from ROMA
    plot_data$Value[plot_data$Site=="Inuvik"&plot_data$Year==2024&plot_data$MonthName == "Jul"] <- 50.6 #pulled from FTS stn
    plot_data$Value[plot_data$Site=="Inuvik"&plot_data$Year==2025&plot_data$MonthName =="May"] <- 10.7 #pulled from FTS stn
    plot_data$Value[plot_data$Site=="Inuvik"&plot_data$Year==2025&plot_data$MonthName =="Jun"] <- 18.3 #pulled from FTS stn
    plot_data$Value[plot_data$Site=="Fort McPherson"&plot_data$Year==2026&plot_data$MonthName =="Jun"] <- 33.8 #JS pulled from FTS stn Peel stn
    plot_data$Value[plot_data$Site=="Fort McPherson"&plot_data$Year==2026&plot_data$MonthName =="Jul"] <- 58.4 #JS pulled from Peel FTS stn on 7 July 2026
    plot_data$Value[plot_data$Site=="Fort Simpson"&plot_data$Year==2026&plot_data$MonthName =="Jul"] <- 43.3 #JS pulled from Ft Simpson FTS stn for period NA 3-13 July 2026, this sums to 37.3 + what's already in remaining days in July (from ECCC station) is 6 mm
  }


  # Trim data to specific months -----
  if(!is.na(water_year_end)) {
    if(water_year_start > water_year_end) {
      months <- c(water_year_start:12, 1:water_year_end)
    } else if(water_year_start < water_year_end) {
      months <- (water_year_start:water_year_end)
    } else if (water_year_start == water_year_end) {
      months <- water_year_start
    }
    plot_data <- dplyr::filter(plot_data, Month %in% months)
  }

  # Choose a year to highlight on the plot ----
  plot_year <- plot_data$Year == select_year

  plot <-  ggplot2::ggplot(plot_data, ggplot2::aes(x = MonthName, y = Value)) +
    ggplot2::geom_boxplot(notch = F, outlier.shape = NA) +
    ggplot2::geom_jitter(data = plot_data[!plot_year, ], colour = "grey", alpha = 0.75, size = historic_point_size) +
    ggplot2::geom_point(data = plot_data[plot_year, ], ggplot2::aes(colour = point_colour), alpha = 1, size = select_year_point_size) +
    ggplot2::theme_classic() +
    #ggplot2::scale_colour_manual("", labels = paste0("2026"), values = point_colour) +
    #ggplot2::scale_colour_manual("", labels = paste0("2025/2026"), values = point_colour) + # use this 2025/2026 #style for water year = T plots
    ggplot2::scale_colour_manual(
      "",
      labels = if (water_year) paste0(select_year - 1, "/", select_year) else as.character(select_year),
      values = point_colour
    ) +
    ggplot2::theme(legend.position = legend_position) +
    ggplot2::labs(title = paste0(site, " ", plot_title),
                  #subtitle = subtitle_text,
                  x = "Month",
                  y = y_axis_title)

  if (!is.na(y_min) || !is.na(y_max)) {

    ymin_use <- if (is.na(y_min)) min(plot_data$Value, na.rm = TRUE) else as.numeric(y_min)
    ymax_use <- if (is.na(y_max)) max(plot_data$Value, na.rm = TRUE) else as.numeric(y_max)

    plot <- plot +
      ggplot2::coord_cartesian(
        ylim = c(ymin_use, ymax_use)
      ) +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0.03, 0.05))
      )
  }

  if(save == TRUE) {
    ggplot2::ggsave(paste0(file_name, ".", extension), plot = plot, device = extension,
                    #path = getwd(),
                    path = ifelse(exists("save_path"), save_path, getwd()),
                    scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)
  }

  plot

  print(plot)

}

# # Example
# clim_plot_monthly(
#   site = "Hay River",
#   parameter = "precip",
#   start_year = 1950,
#   select_year = 2027, # year to highlight in the plot
#   water_year_start = 10, # changed was 10 (October)
#   water_year_end = 3,# changed, was 3 (March)
#   max_missing_days = 3,
#   y_min = 0,
#   y_max = 80,
#   legend_position = c(0.5, 0.99),
#   save = F,
#   #file_name = paste0(site, "_total_precip"),
#   file_name = "Hay River_total_precip",
#   water_year = T # make True ONLY when in Jan/Feb/March
# )

# d <- clim_calc_monthly(site = "Hay River", parameter = "precip",
#                        start_year = 1950, end_year = 2025, select_year = 2027,
#                        water_year_start = 10, water_year = TRUE)
#
# d |> dplyr::filter(Year == 2027)
#
# d2 <- clim_calc_monthly(site = "Hay River", parameter = "precip",
#                         start_year = 1950, end_year = 2026, select_year = 2027,
#                         water_year_start = 10, water_year = TRUE)
# d2 |> dplyr::filter(Year == 2027)
