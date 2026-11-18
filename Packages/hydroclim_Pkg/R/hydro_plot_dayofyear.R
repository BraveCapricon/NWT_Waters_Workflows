#' hydro_plot_dayofyear
#'
#' Plots daily values of hydrometric data relative to historic values for each day of year
#'
#' @inheritParams hydro_calc_dayofyear
#' @param historic_min First year used for the historic statistics (`NA` = start of record).
#' @param historic_max Last year used for the historic statistics. Default:
#'   current year - 2 (final HYDAT data are about two years behind).
#' @param title Logical. Show a plot title of the form
#'   `"STATION NAME (station number)"`? Default `FALSE`.
#' @param historic Logical. Draw the historic ribbons (min-max, 10-90th,
#'   25-75th percentiles)?
#' @param log_scale Logical. Log y-axis (flow only).
#' @param start_month,start_day,end_month,end_day Plotting window.
#' @param line_colours Colours for the selected years.
#' @param legend_position Legend position.
#' @param line_size,point_size Line width / point size.
#' @param legend_text_size Legend text size.
#' @param y_min,y_max Optional y-axis limits.
#' @param save Logical. Save the plot (to the working directory)?
#' @param plot_width,plot_height Plot size in cm.
#' @param dpi Resolution.
#' @param file_name File name without extension (auto-built if `NULL`).
#' @param horizontal_line Logical. Add a dotted horizontal line?
#' @param hline_height Height of the horizontal line.
#' @param extension File extension, e.g. `"png"`.
#' @return A ggplot object of the selected station
#' @export

hydro_plot_dayofyear <- function(
    station_number,
    parameter,
    select_years = 2023,
    after_bennett = FALSE,
    historic_min = NA, # historic min in range of years to calculate between them to statistics (quartiles)
    historic_max = lubridate::year(Sys.Date()) - 2, # last year of the historic statistics (was fixed at 2024; final HYDAT data are ~2 years behind)
    water_year_start = 1,
    title = FALSE, # TRUE adds title "STATION NAME (station number)"
    historic = TRUE,
    log_scale = FALSE,
    start_month = 1,
    start_day = 1,
    end_month = 12,
    end_day = 31,
    line_colours = c("dodgerblue","blue4","green4","red4","purple4","yellow4"),
    legend_position = "top",
    line_size = 0.5,
    point_size = 0,
    legend_text_size = 8,
    y_min = NA,
    y_max = NA,
    save = FALSE,
    plot_width = 18, # we specified below its 18 cm; width pixels = (cm/2.54) x dpi = 18/2.54×900 ≈ 6378 pixels
    plot_height = 11, # we specified below its 11 cm;height pixels = (cm/2.54) x dpi =  11/2.54×900 ≈ 3898 pixels
    dpi = 900, # dots per inch (resolution)
    file_name = NULL,
    #file_name = "Default hydrometric plot",
    horizontal_line = F,
    hline_height,
    extension = "png")

{
  # Metadata
  station <- tidyhydat::hy_stations(station_number)
  parameter <- hydro_parameter(parameter = parameter)[[1]]
  y_axis_title <- hydro_parameter(parameter = parameter)[[3]]

  # --------------------------
  # CALCULATE PERIOD OF RECORD
  # --------------------------
  time_series_data <- hydro_calc_daily(
    station_number = station_number,
    parameter = parameter,
    water_year_start = 1,
    start_date = "1900-01-01",
    end_date = Sys.Date(),
    timezone = "America/Edmonton"
  )

  years_available <- time_series_data %>%
    dplyr::filter(!is.na(Value)) %>%
    dplyr::pull(CalendarYear) %>%
    unique() %>%
    sort()

  record_length <- length(years_available)

  runs <- split(years_available, cumsum(c(1, diff(years_available) != 1)))

  periods <- sapply(runs, function(x){
    if(length(x)==1) x
    else paste0(min(x), "-", max(x))
  })

  period_string <- paste(periods, collapse = "; ")

  title_text <- if (isTRUE(title)) {
    paste0(toupper(station$STATION_NAME), " (", station_number, ")")
  } else {
    NULL # no title
  }

  subtitle_text <- paste0(
    "Record Length: ", record_length,
    " years | Period of Record: ", period_string
  )

  # --------------------------
  # DATA FOR PLOT
  # --------------------------
  daily_stats <- hydro_calc_dayofyear(
    parameter = parameter,
    station_number = station_number,
    select_years = select_years,
    after_bennett = after_bennett,
    historic_min = historic_min,
    historic_max = historic_max,
    water_year_start = water_year_start
  )

  daily_stats$DayofYear <- as.Date(daily_stats$DayofYear, origin = "1899-12-31")

  daily_stats <- dplyr::filter(daily_stats,
                               DayofYear >= as.Date(paste("1900", start_month, start_day, sep="-")) &
                                 DayofYear <= as.Date(paste("1900", end_month, end_day, sep="-"))
  )

  # Colors
  if(length(select_years) > length(line_colours)){
    line_colours <- rainbow(length(select_years))
  } else if(length(select_years) < length(line_colours)){
    line_colours <- line_colours[1:length(select_years)]
  }

  # --------------------------
  # BUILD PLOT
  # --------------------------
  plot <- ggplot2::ggplot(daily_stats,
                          ggplot2::aes(x = DayofYear, y = Value)) +
    ggplot2::theme_classic() +
    ggplot2::labs(title = title_text,
                  subtitle = subtitle_text,
                  x = "Month"
    ) +
    ggplot2::ylab(y_axis_title) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(color = "gray20", size = 12, face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "gray40", # or color = "#6E6E6E"
                                            size = 11),
      legend.position = legend_position,
      legend.text = ggplot2::element_text(size = legend_text_size)
    ) +
    ggplot2::scale_x_date(
      date_breaks = "1 months",
      labels = scales::date_format("%b")
    ) +
    ggplot2::scale_colour_manual(values = line_colours, na.translate = FALSE,
                                 name = "") # removes legend title

  if (historic == TRUE) {
    plot <- plot +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = Min, ymax = Max, fill = "Min - Max")) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = P10, ymax = P90, fill = "10th - 90th Percentile")) + #ER - added this sept 6 2024
      ggplot2::geom_ribbon(ggplot2::aes(ymin = P25, ymax = P75, fill = "Average Range")) +
      ggplot2::geom_point(ggplot2::aes(colour = factor(Year)), shape = 19, size = point_size) +
      ggplot2::geom_line(ggplot2::aes(colour = factor(Year)), linewidth = line_size) +
      ggplot2::scale_fill_manual(name = "",
                                 breaks = c("Average Range", "10th - 90th Percentile", "Min - Max"),
                                 values = c("gray75", "gray85", "gray95"))
  } else {
    plot <- plot +
      ggplot2::geom_point(ggplot2::aes(colour = factor(Year)), shape = 19, size = point_size) +
      ggplot2::geom_line(ggplot2::aes(colour = factor(Year)), linewidth = line_size)
  }

  if(log_scale & parameter=="Flow"){
    plot <- plot + ggplot2::scale_y_log10()
  }

  if(!is.na(y_min) | !is.na(y_max)){
    plot <- plot + ggplot2::coord_cartesian(
      ylim = c(
        if(!is.na(y_min)) y_min else NA,
        if(!is.na(y_max)) y_max else NA
      )
    )
  }

  # Manual edits to axes
  # GSL
  if(station_number == "07OB002") { # GSL at Hay River
    plot <- plot +
      ggplot2::scale_y_continuous(breaks = seq(156, 157.9, by = 0.1), # Creates ticks every 0.1 units
                                  labels = c("156.0", rep("", 4), # This hides most labels and only shows these key labels
                                             "156.5", rep("", 4), # all intermediate ticks are blank ""
                                             "157.0", rep("", 4),
                                             "157.5", rep("", 4)))
  }

  if(station_number == "07SB001") { # GSL at Yellowknife
    plot <- plot +
      ggplot2::scale_y_continuous(breaks = seq(155.5, 158, by = 0.1), # Creates ticks every 0.1 units
                                  labels = c("155.5", rep("", 4),
                                             "156.0", rep("", 4), # This hides most labels and only shows these key labels
                                             "156.5", rep("", 4), # all intermediate ticks are blank ""
                                             "157.0", rep("", 4),
                                             "157.5", rep("", 4),
                                             "158"))
  }

  if((station_number == "10PA001") && (parameter == "Level")) { # Coppermine River
    plot <- plot +
      ggplot2::ylim(5.8, 7.6)
  }

  if((station_number == "07OB008") && (parameter == "Level")) { # Hay River near AB Border
    plot <- plot +
      ggplot2::ylim(284, 291)
  }

  # --------------------------------
  # AUTO FILE NAMING (if not provided)
  # --------------------------------
  if(is.null(file_name)){

    stn_name <- station$STATION_NAME

    # Clean for file system
    stn_name <- gsub("[^A-Za-z0-9 ]", "", stn_name)
    stn_name <- gsub(" +", " ", stn_name)

    param_label <- tools::toTitleCase(parameter)

    file_name <- paste0(
      station_number, "_",
      stn_name, "_",
      param_label
    )
  }

  # if we wish to add horizontal line to plot
  if(horizontal_line == TRUE){
    plot <- plot +
      ggplot2::geom_hline(yintercept = hline_height, linetype = 'dotted')
  }


  if(save){
    ggplot2::ggsave(
      paste0(file_name,".",extension),
      plot,
      width = plot_width,
      height = plot_height,
      units = "cm", # these units can be inch/cm/mm/pixels
      dpi = dpi
    )
  }

  plot
}

# Interactive Plot (with plotly) -----
#
# plot<-hydro_plot_dayofyear(station_number = "07OB002",
#                      parameter = "level",
#                      after_bennett = F,
#                      historic_max = 2024,
#                      #select_year = c(2025, 2026),
#                      select_year = c(2021, 2022,2023, 2024, 2025, 2026),
#                      # start_month = 6,
#                      #  start_day = 01,
#                      #  end_month =7,
#                      #  end_day = 10,
#                      line_colours = c(
#                        "brown",
#                        "purple",
#                        "green",
#                        "red",
#                        "dodgerblue",
#                        "blue4"),
#                      horizontal_line = T,
#                      hline_height = 156.3,
#                      save = F,
#                      file_name = paste0(
#                        "GSL at YKaaaa")
#                      #"10LC014 MACKENZIE RIVER AT ARCTIC RED RIVER")
#                      # "10GC001 MACKENZIE RIVER AT FORT SIMPSON)
# )
# plot
# plotly::ggplotly(plot)

#
# NOTE – the hydrograph for daily gets its data from:
# 1.	HYDAT for Final/Confirmed DAILY data (since inception of gauge till roughly ~2years from today).
# 2.	Realtime Database for provisional data (roughly last 2 years) has 5-min high res data.
# The hydrograph gets its data of the 2025/2026 line graphs from the 5-min high data that is not yet confirmed.
# The daily data is the average of all 5-min data on that day.
# Note – if we are running this hydrograph plot (from hydro_plot_dayOfyear) for today at 08:00,
# the daily data point for today will be the average of everything until that point.
# If we run the same plot today at 14:20,
# the daily data point for today will be also average of everything until that point so will be different than the value at 08:00.
