# Plotting: air temperature ---------------------------------------------

#' Plot daily air temperature relative to normal
#'
#' @export
Temps <- function(
  site = "Hay River",
  variable = "Mean", # Can be "Max", "Mean", or "Min"
  select_year = as.numeric(paste(lubridate::year(Sys.Date()))),
  start_month = 04,
  start_day = 01,
  end_month = 05,
  end_day = 31,
  start_year = 1991,
  end_year = (select_year - 1),
  ymin = -25,
  ymax = 30,
  line_colour = "blue",
  percentile_plot = TRUE,
  legend_position = "none",
  line_size = 0.5,
  point_size = 0.5,
  save = TRUE,
  plot_width = 14,
  plot_height = 7,
  dpi = 300,
  save_path = freshet_save_path(),
  climate_data = NULL,
  climate_data_dir = getOption("freshet.climate_data_dir"))

{

  if(variable == "Mean" | variable =="mean"){variable = "mean_temp"}
  if(variable == "Min" | variable =="min"){variable = "min_temp"}
  if(variable == "Max" | variable =="max"){variable = "max_temp"}


  dy <- ifelse((is.leapyear(select_year) == TRUE), 2016, 2015)
  dylength <-ifelse(is.leapyear(select_year) == TRUE, 366, 365)

  # Climate data: use the data frame passed in, otherwise read the merged
  # ECCC rds from climate_data_dir (set once via options(freshet.climate_data_dir = ...)).
  cd_rds <- if (!is.null(climate_data)) climate_data else read_climate_data(climate_data_dir)

  df_raw <- cd_rds %>%
    dplyr::filter(merged_name == site,
                  year %in% c(start_year:end_year, select_year)) %>%
    dplyr::filter(!(month == 2 & day == 29)) %>%
    dplyr::select(date, year, all_of(variable)) %>%
    dplyr::mutate(dayofyear = lubridate::yday(date))

  colnames(df_raw)[3] <- ("parameter")
  df_raw$parameter <- as.numeric(df_raw$parameter)

  # df <- df_raw %>%
  #   dplyr::filter(year != select_year) %>%
  #   dplyr::group_by(dayofyear) %>%
  #   dplyr::mutate(prctile = (ecdf(parameter)(parameter) * 100)  ,
  #                 Max = max(parameter, na.rm = TRUE),
  #                 QP90 = quantile(parameter, 0.90, na.rm = TRUE),
  #                 QP75 = quantile(parameter, 0.75, na.rm = TRUE),
  #                 QP50 = quantile(parameter, 0.50, na.rm = TRUE),
  #                 QP25 = quantile(parameter, 0.25, na.rm = TRUE),
  #                 QP10 = quantile(parameter, 0.10, na.rm = TRUE),
  #                 Min = min(parameter, na.rm = TRUE)) %>%
  #   subset(year == select_year)


  # Need to figure out how to calculate percentile for day of year.


#############

  df_select_prctile <- data.frame()

  for(i in unique(df_raw$dayofyear)) {

    df <- df_raw %>%
      dplyr::filter(dayofyear == i)  %>%
      dplyr::filter(!is.na(parameter))

    df_current <- df_raw %>%
      dplyr::filter(year == select_year) %>%
      dplyr::filter(dayofyear == i)

    df_current <- df_current %>%
      dplyr::mutate(prctile = sum(df$parameter <= df_current$parameter) / length(df$parameter) * 100)

    df_select_prctile <- dplyr::bind_rows(df_select_prctile, df_current)

  }

  df_select <- fasstr::fill_missing_dates(data = df_select_prctile, dates = date)
  df_select <- df_select[!(format(df_select$date,"%m") == "02" & format(df_select$date, "%d") == "29"), , drop = FALSE]

  ##############

  df_select <- df_select %>%
    dplyr::select(-date, -year)

  col_1 <- as.numeric(c(1:365))
  col_2 <- as.numeric(rep(NA, 365))
  #col_3 <- as.numeric(rep(NA, 365))

 #  blank_df <- data.frame(col_1, col_2)
 #  colnames(blank_df) <- c("dayofyear", "parameter")
 #
 # df_select <- dplyr::bind_rows(df_select, blank_df)

 # df_select <- df_select %>%
 #   dplyr::group_by(dayofyear) %>%
 #   dplyr::summarize(parameter = mean(parameter, na.rm = T)) %>%
 #                    #prctile = mean(prctile, na.rm = T)) %>%
 #   dplyr::select(parameter)

 dummy_year <- df_raw %>%
    dplyr::filter(year != select_year) %>%
    dplyr::group_by(dayofyear) %>%
    dplyr::mutate(
      #prctile = (ecdf(parameter)(parameter) * 100),
      Max = max(parameter, na.rm = TRUE),
      QP90 = quantile(parameter, 0.90, na.rm = TRUE),
      QP75 = quantile(parameter, 0.75, na.rm = TRUE),
      QP50 = quantile(parameter, 0.50, na.rm = TRUE),
      QP25 = quantile(parameter, 0.25, na.rm = TRUE),
      QP10 = quantile(parameter, 0.10, na.rm = TRUE),
      Min = min(parameter, na.rm = TRUE))

  complete.year <- dummy_year %>%
    dplyr::group_by(year) %>%
    dplyr::summarize(n = length(parameter)) #%>%
    #subset(n == dylength)
  complete.year <- max(complete.year$year)
  dummy_year <- dummy_year %>%
    subset(year == complete.year) %>%
    dplyr::select(-parameter) #%>%
    #dplyr::mutate(parameter = NA)

  df <- dplyr::bind_cols(dummy_year, df_select)

  df <- df %>%
    #dplyr::select(-year) %>%
    dplyr::mutate(year = select_year,
                  month = lubridate::month(date),
                  day = lubridate::day(date)) %>%
    #dplyr::select(-date) %>%
    dplyr::mutate(date = as.Date(paste(year, month, day, sep = "-"))) %>%
    dplyr::select(-month, -day) #%>%
    # dplyr::group_by(Date) %>%
    # dplyr::summarize(parameter = mean(parameter, na.rm = TRUE),
    #                  prctile = mean(prctile, na.rm = T),
    #                  Max = mean(Max),
    #                  QP90 = mean(QP90),
    #                  QP75 = mean(QP75),
    #                  QP50 = mean(QP50),
    #                  QP25 = mean(QP25),
    #                  QP10 = mean(QP10),
    #                  Min = mean(Min)) %>%
    # dplyr::mutate(dayofyear = lubridate::yday(Date),
    #               Year = lubridate::year(Date))

  if(variable == "mean_temp" | variable =="mean"){title = "Mean"}
  if(variable == "min_temp" | variable =="min"){title = "Minimum"}
  if(variable == "max_temp" | variable =="max"){title = "Maximum"}
  df <- df[,-c(3,12)]

  plot <- ggplot2::ggplot(df, ggplot2::aes(x = date, y = parameter)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = Min, ymax = Max, fill = "Min - Max")) +
    #ggplot2::geom_ribbon(ggplot2::aes(ymin = QP10, ymax = QP90, fill = "10-90 Percentiles")) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = QP25, ymax = QP75, fill = "Average Range")) +
    ggplot2::scale_fill_manual(name = "",
                               values = c("Min - Max" = "gray85",
                                          #"10-90 Percentiles" = "gray80",
                                          "Average Range" = "gray70")) +
    ggplot2::theme_classic() +
    ggplot2::labs(title = paste(select_year, site, "Daily", title, "Air Temperatures", sep = " "),
                  #subtitle = paste0("Reference Period: ", start_year, " to ", end_year),
                  x = "Month", y = "Air Temperature (\u00B0C)") +
    ggplot2::scale_x_date(date_breaks = "1 months",
                          labels = scales::date_format("%d %b")) +
    tidyquant::coord_x_date(xlim = c(paste(select_year, start_month, start_day, sep = "-"),
                                     paste(select_year, end_month, end_day, sep = "-"))) +
    ggplot2::geom_hline(yintercept = 0) +
    ggplot2::ylim(ymin, ymax)

  if (percentile_plot == TRUE) {
    plot <- plot +
      ggplot2::geom_point(ggplot2::aes(colour = prctile), shape = 19, size = point_size) +
      ggplot2::geom_line(ggplot2::aes(colour = prctile), linewidth = line_size) +
      ggplot2::scale_colour_gradientn(name = "Historic Range \n(Percentile)",
                                      colours =  colorRampPalette(c("blue", "green", "red"))(50)) +
      ggplot2::theme(legend.position = legend_position)

  } else if (percentile_plot == FALSE) {
    plot <- plot +
      ggplot2::geom_line(ggplot2::aes(colour = factor(year)), linewidth = line_size) +
      ggplot2::geom_point(ggplot2::aes(colour = factor(year)), shape = 19, size = point_size) +
      ggplot2::scale_colour_manual(name = "",
                                   values = line_colour) +
      ggplot2::theme(legend.position = legend_position)
  }

  if(save == TRUE) {
    ggplot2::ggsave(paste0(site, "_", Sys.Date(), "_Temperature.png"),
                    plot = plot, device = "png",
                    path = save_path,
                    scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)
  }

  plot

}

#' Plot recent high-resolution air temperature
#'
#' @export
AirTemp_HighRes <- function(station_number,
                            previous_days = 10,
                            y_min = NA,
                            y_max = NA,
                            plot_width = 14,
                            plot_height = 7,
                            save_path = freshet_save_path())
{
  station <- tidyhydat::allstations %>%
    subset(STATION_NUMBER == station_number)

  flow.real <- tidyhydat::realtime_ws(station_number = station_number,
                                         parameters = 1,
                                         start_date = lubridate::date(Sys.time() - 60*60*24*previous_days),
                                         end_date = Sys.Date())

  flow.real[,2] <- flow.real[,2] - (7*60*60) # Removes seven hours to convert to MT

  Flow <- flow.real %>%
    dplyr::filter(Date > (Sys.Date() - (60*60*24*previous_days)))

  plot <- ggplot2::ggplot(Flow, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    ggplot2::theme_classic() +
    ggplot2::geom_hline(yintercept = 0) +
    ggplot2::labs(title = paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                  subtitle = "Air Temperature",
                  x = "Date", y = "Air Temperature (?C)")

  if ((is.na(y_min) == F) && (is.na(y_max) == F)) {
    plot <- plot +
      ggplot2::ylim(y_min, y_max)
  }

  ggplot2::ggsave(paste0(station$STATION_NUMBER, Sys.Date(), "_Temps_HighRes.png"),
                  plot = plot, device = "png",
                  path = save_path,
                  scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = 300)

  plot

}

