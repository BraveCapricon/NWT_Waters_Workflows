# Plotting: daily flows -------------------------------------------------

#' Plot daily flows relative to historic
#'
#' @export
Flows <- function(
  station_number = "07OB001",
  #data = read.csv("07OB001_to_append.csv"),
  select_years = c(2025, 2026),
  GSL_after_1972 = FALSE,
  export_csv = FALSE,
  cumulative = FALSE,
  historic = TRUE,
  log_scale = FALSE,
  percentile_plot = FALSE,
  colour_ramp = rainbow,
  line_colour_1 = "dodgerblue",
  line_colour_2 = "blue4",
  line_colour_3 = "black",
  legend_position = "top",
  line_size = 0.5,
  point_size = 0.5,
  legend_text_size = 8,
  y_min = NA,
  y_max = NA,
  plot_width = 18,
  plot_height = 11,
  dpi = 300,
  file_name = NA,
  save_path = freshet_save_path())

{
  station <- tidyhydat::hy_stations(station_number)
  leap.list <- (seq(1800, 2100, by = 4))  # Create list of all leap years

    level.historic <- (tidyhydat::hy_daily_flows(station_number = station_number)
                       [,-c(3,5)])
    colnames(level.historic) <- c("STATION_NUMBER", "Date", "Level")

    if (max(select_years) >= lubridate::year(Sys.Date() - 730)) {

      level.real.time <- tidyhydat::realtime_ws(station_number = station_number,
                                                   parameters = 47,
                                                   start_date = as.Date(ifelse(max(lubridate::year(level.historic$Date)) == lubridate::year(Sys.Date() - 365), # This 365 may need to change to 730
                                                                       paste(paste(lubridate::year(Sys.Date() - 365)), "01", "01", sep = "-"),
                                                                       paste(paste(lubridate::year(Sys.Date() - 730)), "01", "01", sep = "-"))),
                                                   end_date = as.Date(ifelse(lubridate::year(Sys.Date()) > max(select_years),
                                                                     paste(max(select_years), "12", "31", sep = "-"),
                                                                     paste(Sys.Date()))))

      level.real.time <- level.real.time %>%
        dplyr::group_by(STATION_NUMBER, lubridate::year(Date), lubridate::yday(Date)) %>%
        dplyr::summarize(Date = mean(lubridate::date(Date)),
                         Level = mean(Value))
      level.real.time <- level.real.time[,-c(2,3)]

      # Need to add NaN for blank days first

      level.df <- dplyr::bind_rows(level.historic, level.real.time)

    } else {
      level.df <- level.historic
    }

  if(GSL_after_1972 == T) {
    level.df <- level.df %>%
      dplyr::filter(lubridate::year(Date) >= 1972)
  }

  # Add rows of missing dates
  level.df <- fasstr::fill_missing_dates(data = level.df, dates = "Date", value = "Level", pad_ends = F)

  # Remove Feb. 29 data

  level.df <- level.df[!(format(level.df$Date,"%m") == "02" & format(level.df$Date, "%d") == "29"), , drop = FALSE]

  if(export_csv == TRUE) {
    level.df
  } else {

    # Create dayofyear column with seq(1:365) so that leap years and non leap years are equal
    # Calculate percentiles (IQR, max/min)

    level.df <- level.df %>%
      dplyr::mutate(dayofyear = ifelse(lubridate::year(Date) %in% leap.list,
                                       ifelse(lubridate::month(Date) <= 2,
                                              lubridate::yday(Date),
                                              lubridate::yday(Date) - 1),
                                       lubridate::yday(Date))) %>%
      dplyr::group_by(dayofyear) %>%
      dplyr::mutate(prctile = (ecdf(Level)(Level)) * 100,
                    Max = max(Level, na.rm = TRUE),
                    Min = min(Level, na.rm = TRUE),
                    QP90 = quantile(Level, 0.90, na.rm = TRUE),
                    QP75 = quantile(Level, 0.75, na.rm = TRUE),
                    QP50 = quantile(Level, 0.50, na.rm = TRUE),
                    QP25 = quantile(Level, 0.25, na.rm = TRUE),
                    QP10 = quantile(Level, 0.10, na.rm = TRUE)) %>%
      dplyr::ungroup()

    # Create a cumulative runoff column

    newcolumn <- level.df[,3] * 60 * 60 * 24
    cumlevel.df <- level.df
    cumlevel.df[,3] <- newcolumn

    # Run for loops to only remove NA's from data in years within select_years

    new.df <- data.frame()

    for(i in select_years) {
      cumlevel.new <- dplyr::filter(cumlevel.df, lubridate::year(cumlevel.df$Date) == i)
      cumlevel.new$Level[is.na(cumlevel.new$Level)] <- 0.0 # Replace NAs with 0s (helps with cumulative function)
      cumlevel.new$Level <- replace(cumlevel.new$Level, cumlevel.new$Date >= Sys.Date(), NA) # Replace 0s with NAs for all dates in the future
      new.df <- dplyr::bind_rows(new.df, cumlevel.new)
    }

    for(i in select_years){
      cumlevel.df <- cumlevel.df %>%
        dplyr::filter(lubridate::year(Date) != i)
    }

    cumlevel.df <- dplyr::bind_rows(cumlevel.df, new.df)


    cumlevel.df <- cumlevel.df %>%
      dplyr::mutate(Year = lubridate::year(Date)) %>%
      dplyr::group_by(Year) %>%
      dplyr::mutate(cum_level = cumsum(Level)) %>%
      dplyr::group_by(dayofyear) %>%
      dplyr::mutate(Max = max(cum_level, na.rm = TRUE),
                    Min = min(cum_level, na.rm = TRUE),
                    QP90 = quantile(cum_level, 0.90, na.rm = TRUE),
                    QP75 = quantile(cum_level, 0.75, na.rm = TRUE),
                    QP50 = quantile(cum_level, 0.50, na.rm = TRUE),
                    QP25 = quantile(cum_level, 0.25, na.rm = TRUE),
                    QP10 = quantile(cum_level, 0.10, na.rm = TRUE)) %>%
      subset(Year == select_years)

    # Find most recent complete year on dataset to use as IQR and max/min year

    complete.year <- level.df %>%
      dplyr::group_by(lubridate::year(Date)) %>%
      dplyr::summarize(n = length(Level))
    colnames(complete.year)[1] <- "Year"
    length.complete.year <- max(complete.year$n)
    complete.year <- complete.year %>%
      subset(n == length.complete.year)
    complete.year <- max(complete.year$Year)

    # Creata a 'dummy_year' data frame that will contain IQR, max/min for the most recent complete year

    dummy_year_cum <- cumlevel.df %>%
      subset(lubridate::year(Date) == complete.year) %>%
      dplyr::select(-Level, -cum_level, -Year) %>%
      dplyr::mutate(cum_level = as.numeric(NA ),
                    Year_Real = NA,
                    prctile = NA) %>%
      dplyr::rename(Value = cum_level)

    dummy_year <- level.df %>%
      subset(lubridate::year(Date) == complete.year) %>%
      dplyr::select(-Level) %>%
      dplyr::mutate(Level = as.numeric(NA ),
                    Year_Real = NA,
                    prctile = NA)

    # Create a blank data frame that will be filled with the for loop

    plot_years <- data.frame()
    plot_years_cum <- data.frame()

    # For loop to populate plot_years with data from each year in select_years

    for(i in select_years) {

      single_year <- level.df %>%
        subset(lubridate::year(Date) == i) %>%
        dplyr::mutate(Year = complete.year,
                      Month = lubridate::month(Date),
                      Day = lubridate::day(Date),
                      Year_Real = i) %>%
        dplyr::mutate(Date_2 = as.Date(paste(Year, Month, Day, sep = "-"))) %>%
        dplyr::select(-Date, -Month, -Day, -Year) %>%
        dplyr::rename(Date = Date_2,
                      Value = Level)

      single_year <- single_year[,c(1, 13, 3:11, 2, 12)]
      plot_years <- dplyr::bind_rows(plot_years, single_year)

    }

    for(i in select_years) {

      single_year <- cumlevel.df %>%
        subset(Year == i) %>%
        dplyr::mutate(YearNew = complete.year,
                      Month = lubridate::month(Date),
                      Day = lubridate::day(Date),
                      Year_Real = i) %>%
        dplyr::mutate(Date_2 = as.Date(paste(YearNew, Month, Day, sep = "-"))) %>%
        dplyr::select(-Date, -Month, -Day, -YearNew, -Level, -Year) %>%
        dplyr::rename(Date = Date_2,
                      Value = cum_level)

      single_year <- single_year[,c(1, 13, 2, 3:12)]
      plot_years_cum <- dplyr::bind_rows(plot_years_cum, single_year)

    }

    all.data.cum <- dplyr::bind_rows(plot_years_cum, dummy_year_cum) %>%
      dplyr::select(-dayofyear)

    legend_length_cum <- all.data.cum %>%
      dplyr::group_by(Year_Real) %>%
      dplyr::summarize(Mean = mean(Value))
    legend_length_cum <- length(legend_length_cum$Year_Real) - 1 # The '-1' accounts for the NA column
    all.data.cum$Year_Real <- as.numeric(all.data.cum$Year_Real)

    # Normal Data

    all.data <- dplyr::bind_rows(plot_years, dummy_year) %>%
      dplyr::select(-dayofyear, -Level)
    all.data <- all.data[,c(1, 2, 12, 11, 3, 4, 6:10, 5)]

    # Code for number of factors in the legend

    legend_length <- all.data %>%
      dplyr::group_by(Year_Real) %>%
      dplyr::summarize(Mean = mean(Value))
    legend_length <- length(legend_length$Year_Real) - 1 # The '-1' accounts for the NA column
    all.data$Year_Real <- as.numeric(all.data$Year_Real)

    # Code to bold a specific year. Need to change the year in the first and fourth lines

    #adj_names = sort(setdiff(unique(new.data$Year), "2022"))
    #values = gg_color_hue(length(adj_names))
    #names(values) = adj_names
    #values = c(values, c("2022" = "black"))

    # Plot the graph

    if(cumulative == TRUE) {
      plot <- ggplot2::ggplot(all.data.cum, ggplot2::aes(x = Date, y = Value)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = Min, ymax = Max, fill = "Min - Max")) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = QP25, ymax = QP75, fill = "IQR")) +
        ggplot2::scale_fill_manual(name = "",
                                   values = c("Min - Max" = "gray85",
                                              "IQR" = "gray75")) +
        ggplot2::theme_classic() +
        ggplot2::geom_point(ggplot2::aes(y = QP75), shape = 19, colour = "gray70", size = 0.5) +
        ggplot2::geom_line(ggplot2::aes(y = QP75), colour = "gray70") +
        ggplot2::geom_point(ggplot2::aes(y = QP25), shape = 19, colour = "gray70", size = 0.5) +
        ggplot2::geom_line(ggplot2::aes(y = QP25), colour = "gray70") +
        ggplot2::labs(title = paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                      # subtitle = "Flows",
                      x = "Month", y = expression(paste("Cumulative Discharge (m"^3,")"))) +
        ggplot2::scale_x_date(date_breaks = "1 months",
                              labels = scales::date_format("%b")) +
        tidyquant::coord_x_date(xlim = c(paste(complete.year, "-01-01", sep = ""),
                                         paste(complete.year, "-12-31", sep = ""))) +
        ggplot2::geom_point(colour = line_colour_1, shape = 19, size = point_size) +
        ggplot2::geom_line(colour = line_colour_1, linewidth = line_size) +
        ggplot2::scale_colour_manual(name = "",
                                     values = colour_ramp(legend_length),
                                     na.translate = FALSE) +
        ggplot2::theme(legend.position = legend_position)

      if (log_scale == TRUE) {
        plot <- plot +
          ggplot2::scale_y_continuous(trans = 'log10')
      } else if (log_scale == FALSE) {
        plot <- plot +
          ggplot2::scale_y_continuous()
      }

      if(is.na(file_name)) {

        ggplot2::ggsave(paste(station$STATION_NUMBER, min(select_years), "Flow.png", sep="_"), plot = plot, device = "png",
                        path = save_path,
                        scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)

        plot

      } else {

        ggplot2::ggsave(file_name, plot = plot, device = "png",
                        path = save_path,
                        scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)

        plot

      }

    } else {

      plot <- ggplot2::ggplot(all.data, ggplot2::aes(x = Date, y = Value)) +
        ggplot2::theme_classic() +
        ggplot2::labs(title = paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                      # subtitle = "Flows",
                      x = "Month", y = expression(paste("Discharge (m"^3, " s"^-1,")"))) +
        ggplot2::scale_x_date(date_breaks = "1 months",
                              labels = scales::date_format("%b")) +
        tidyquant::coord_x_date(xlim = c(paste(complete.year, "-01-01", sep = ""),
                                         paste(complete.year, "-12-31", sep = ""))) +
        ggplot2::theme(legend.position = legend_position,
                       legend.text = ggplot2::element_text(size = legend_text_size))

      if (historic == TRUE) {
        plot <- plot +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = Min, ymax = Max, fill = "Min - Max")) +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = QP25, ymax = QP75, fill = "Average Range")) +
          ggplot2::scale_fill_manual(name = "",
                                     values = c("Min - Max" = "gray85",
                                                "Average Range" = "gray75"))
      }

      if (percentile_plot == TRUE && length(select_years) == 1) {
        plot <- plot +
          ggplot2::geom_point(ggplot2::aes(colour = prctile), shape = 19, size = point_size) +
          ggplot2::geom_line(data= all.data, ggplot2::aes(colour = prctile, group = Year_Real), linewidth = line_size) +
          ggplot2::scale_colour_gradientn(name = paste0(select_years,
                                                        "\nPercentiles"),
                                          limits = c(0, 100),
                                          colours = rainbow(3)) +
          ggplot2::theme(legend.position = legend_position,
                         legend.text = ggplot2::element_text(size = 10))

      } else {

        plot <- plot +
          ggplot2::geom_point(ggplot2::aes(colour = factor(Year_Real)), shape = 19, size = point_size) +
          ggplot2::geom_line(ggplot2::aes(colour = factor(Year_Real)), linewidth = line_size) +
          # Turn the following lines on (and turn off the line above) to bold a certain year. Need to change the year as well
          #ggplot2::geom_line(ggplot2::aes(colour = factor(Year_Real)), linewidth = line_size) +
          #ggplot2::geom_line(data = all.data[all.data$Year_Real == 2022,], linewidth = line_size + 1.5) +
          ggplot2::scale_colour_manual(name = "",
                                       values = colour_ramp(legend_length),
                                       na.translate = FALSE) # eliminates 'NA' from legend
      }

      if (percentile_plot == FALSE && legend_length == 1) {
        plot <- plot +
          ggplot2::scale_colour_manual(name = "",
                                       values = line_colour_1,
                                       na.translate = FALSE)
      }

      if (percentile_plot == FALSE && legend_length == 2) {
        plot <- plot +
          ggplot2::scale_colour_manual(name = "",
                                       values = c(line_colour_1, line_colour_2),
                                       na.translate = FALSE)
      }

      if (log_scale == TRUE) {
        plot <- plot +
          ggplot2::scale_y_continuous(trans = 'log10')
      } else if (log_scale == FALSE) {
        plot <- plot +
          ggplot2::scale_y_continuous()
      }

      if ((is.na(y_min) == F) && (is.na(y_max) == F)) {
        plot <- plot +
          ggplot2::ylim(y_min, y_max) +
          ggplot2::geom_hline(yintercept = 6700, linetype = "dashed") +
          ggplot2::geom_hline(yintercept = 1300, linetype = "dashed")
      }

      if(percentile_plot == T && length(select_years) > 1) {
        print("ERROR: percentile_plot is only able to present one year of data. Reduce select_years to one year")
      } else {

        if(is.na(file_name)) {

          ggplot2::ggsave(paste0(station$STATION_NUMBER, "_", Sys.Date(), "_Flow.png"),
                          plot = plot, device = "png",
                          path = save_path,
                          scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)

          plot

        } else {

          ggplot2::ggsave(file_name, plot = plot, device = "png",
                          path = save_path,
                          scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)

          plot

        }
      }

    }

  }

}

#' Plot recent high-resolution flows
#'
#' @export
Flows_HighRes <- function(station_number = "07OB001",
                          previous_days = 15,
                          y_min = NA,
                          y_max = NA,
                          plot_width = 16,
                          plot_height = 10,
                          start_date,
                          end_date,
                          save_path = freshet_save_path())
{
  station <- tidyhydat::allstations %>%
    subset(STATION_NUMBER == station_number)

  flow.real <- tidyhydat::realtime_ws(station_number = station_number,
                                         parameters = 47,
                                         start_date = start_date,
                                         end_date = end_date)

  flow.real[,2] <- flow.real[,2] - (7*60*60) # Removes seven hours to convert to MT

  Flow <- flow.real %>%
    dplyr::filter(Date > (Sys.Date() - (60*60*24*previous_days)))

  plot <- ggplot2::ggplot(Flow, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    ggplot2::theme_classic() +
    ggplot2::labs(title = paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                  subtitle = "High Resolution Flow Data",
                  x = "Date", y = expression(paste("Discharge (m"^3, " s"^-1,")")))

  if ((is.na(y_min) == F) && (is.na(y_max) == F)) {
    plot <- plot +
      ggplot2::ylim(y_min, y_max)
  }

  ggplot2::ggsave(paste0(station$STATION_NUMBER, Sys.Date(), "_Flows_HighRes.png"),
                  plot = plot, device = "png",
                  path = save_path,
                  scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = 300)

  plot

}

