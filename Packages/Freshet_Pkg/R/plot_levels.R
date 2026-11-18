# Plotting: water levels ------------------------------------------------

#' Plot daily water levels relative to historic
#'
#' @export
Levels <- function(
  station_number = "10MC002",
  select_years = c(2025, 2026),
  GSL_after_1972 = F,
  historic = TRUE,
  percentile_plot = FALSE,
  level_masl = FALSE,
  colour_ramp = rainbow,
  line_colour_1 = "dodgerblue",
  line_colour_2 = "blue4",
  line_colour_3 = "grey",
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
  level.historic <- (tidyhydat::hy_daily_levels(station_number = station_number)
                     [,-c(3,5)])
  colnames(level.historic) <- c("STATION_NUMBER", "Date", "Level")

  if (max(select_years) >= lubridate::year(Sys.Date() - 730)) {

    level.real.time <- tidyhydat::realtime_ws(station_number = station_number,
                                                 parameters = 46,
                                                 start_date = as.Date(ifelse(max(lubridate::year(level.historic$Date)) == lubridate::year(Sys.Date() - 365), # This 365 may need to change to 730
                                                                     paste(paste(lubridate::year(Sys.Date() - 365)), "01", "01", sep = "-"),
                                                                     paste(paste(lubridate::year(Sys.Date() - 730)), "01", "01", sep = "-"))),
                                                 end_date = as.Date(ifelse(lubridate::year(Sys.Date()) > max(select_years),
                                                                   paste(max(select_years), "12", "31", sep = "-"),
                                                                   paste(Sys.Date()-1))))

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

  # Add rows of missing dates
  level.df <- fasstr::fill_missing_dates(data = level.df, dates = "Date", pad_ends = F)

  # Remove Feb. 29 data

  level.df <- level.df[!(format(level.df$Date,"%m") == "02" & format(level.df$Date, "%d") == "29"), , drop = FALSE]

  # Add a column for masl:
  if(level_masl == T) {
    conversion <- as.numeric(tidyhydat::hy_stn_datum_conv(station_number = station_number)[,4])
    level.df <- level.df %>%
      dplyr::mutate(Level = Level + conversion)
  }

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
                  QP10 = quantile(Level, 0.10, na.rm = TRUE))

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

  dummy_year <- level.df %>%
    subset(lubridate::year(Date) == complete.year) %>%
    dplyr::select(-Level) %>%
    dplyr::mutate(Level = as.numeric(NA ),
                  Year_Real = NA,
                  prctile = NA)

  # Create a blank data frame that will be filled with the for loop

  plot_years <- data.frame()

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

  all.data <- dplyr::bind_rows(plot_years, dummy_year) %>%
    dplyr::select(-dayofyear, -Level)
  all.data <- all.data[,c(1, 2, 12, 11, 3, 4, 6:10, 5)]

  # Code for number of factors in the legend

  legend_length <- all.data %>%
    dplyr::group_by(Year_Real) %>%
    dplyr::summarize(Mean = mean(Value))
  legend_length <- length(legend_length$Year_Real) - 1 # The '-1' accounts for the NA column
  all.data$Year_Real <- as.numeric(all.data$Year_Real)

  plot <- ggplot2::ggplot(all.data, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::theme_classic() +
    ggplot2::labs(title = paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                  # subtitle = "Water Levels",
                  x = "Month", y = "Water Level (m)") +
    ggplot2::scale_x_date(date_breaks = "1 months",
                          labels = scales::date_format("%b")) +
    tidyquant::coord_x_date(xlim = c(paste(complete.year, "-01-01", sep = ""),
                                     paste(complete.year, "-12-31", sep = ""))) +
    ggplot2::theme(legend.position = legend_position,
                   legend.text = ggplot2::element_text(size = legend_text_size)) +
    ggplot2::scale_y_continuous()

  if (historic == TRUE) {
    plot <- plot +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = Min, ymax = Max, fill = "Min - Max")) +
      #ggplot2::geom_ribbon(ggplot2::aes(ymin = QP10, ymax = QP90, fill = "10th - 90th Percentiles")) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = QP25, ymax = QP75, fill = "Average Range")) +
      ggplot2::scale_fill_manual(name = "",
                                 values = c("Min - Max" = "gray85",
                                            #"10th - 90th Percentiles" = "grey80",
                                            "Average Range" = "gray75")) +
      ggplot2::theme(legend.position = legend_position,
                     legend.title = ggplot2::element_text(size = legend_text_size),
                     legend.text = ggplot2::element_text(size = legend_text_size)) #+

  }

  if (percentile_plot == TRUE && length(select_years) == 1) {
    plot <- plot +
      ggplot2::geom_point(ggplot2::aes(colour = prctile), shape = 19, size = point_size) +
      ggplot2::geom_line(data = all.data, ggplot2::aes(colour = prctile, group = Year_Real), linewidth = line_size) +
      ggplot2::scale_colour_gradientn(name = paste0(select_years,
                                                    "\nPercentiles"),
                                      limits = c(0, 100),
                                      colours = rainbow(3)) +
      ggplot2::theme(legend.position = legend_position)

  } else {

    plot <- plot +
      ggplot2::geom_point(ggplot2::aes(colour = factor(Year_Real)), shape = 19, size = point_size) +
      ggplot2::geom_line(ggplot2::aes(colour = factor(Year_Real)), linewidth = line_size) +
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

  if (percentile_plot == FALSE && legend_length == 3) {
    plot <- plot +
      ggplot2::scale_colour_manual(name = "",
                                   values = c(line_colour_1, line_colour_2, line_colour_3),
                                   na.translate = FALSE)
  }

  if ((is.na(y_min) == F) && (is.na(y_max) == F)) {
    plot <- plot +
      ggplot2::ylim(y_min, y_max) #+
  }

  if(station_number == "07OB008") {
    plot <- plot +
      ggplot2::ylim(284, 291)
  }

  if(station_number == "10PA001") {
    plot <- plot +
      ggplot2::ylim(6, 7.4)
  }

  if(station_number == "10MC008") {
    plot <- plot +
      ggplot2::labs(title = "MACKENZIE RIVER BELOW RAYMOND CHANNEL (10MC008)",
                    x = "Month", y = "Water Level (m)")
  }

  if(is.na(file_name)) {

    ggplot2::ggsave(paste0(station$STATION_NUMBER, "_", Sys.Date(), "_Level.png"),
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
#' Plot high-resolution water levels between two dates
#'
#' Real-time (5-minute) water levels from the ECCC web service.
#'
#' @param station_number WSC station number.
#' @param start_date,end_date Date range (defaults: last 7 days).
#' @param y_min,y_max y-axis limits. If both are `NA` (default) the axis runs
#'   from the lowest level (rounded down) to that value + `auto_range` m, so
#'   small changes are visible. Set `auto_range = NA` to let ggplot choose.
#' @param auto_range Height (m) of the automatic y-axis range.
#' @param point_size Point size.
#' @param title Plot title (default: station name and number).
#' @param station_title,GSL_after_1972,legend_position,line_size,legend_text_size,plot_width,plot_height,dpi
#'   Kept for compatibility with older scripts (not used).
#' @return A ggplot.
#' @export
Levels.HighRes2 <- function(station_number,
                            start_date = Sys.Date() - 7,
                            end_date = Sys.Date(),
                            station_title = F,
                            GSL_after_1972 = F,
                            legend_position = "none",
                            line_size = 0.5,
                            point_size = 0.5,
                            legend_text_size = 8,
                            y_min = NA,
                            y_max = NA,
                            auto_range = 2,
                            title = NULL,
                            plot_width = 19,
                            plot_height = 13,
                            dpi = 300)
{
  station <- tidyhydat::allstations %>%
    subset(STATION_NUMBER == station_number)

  flow.real <- tidyhydat::realtime_ws(station_number = station_number,
                                      parameters = 46,
                                      start_date = start_date,
                                      end_date = end_date)

  flow.real[,2] <- flow.real[,2] - (7*60*60) # Removes seven hours to convert to MT

  plot <- ggplot2::ggplot(flow.real, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::labs(title = title %||% paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                  x = "Date", y = "Water Level (m)") +
    ggplot2::geom_point(size = point_size) +
    ggplot2::theme_classic()

  if (!is.na(y_min) && !is.na(y_max)) {
    plot <- plot + ggplot2::coord_cartesian(ylim = c(y_min, y_max))   # manual override
  } else if (!is.na(auto_range)) {
    y_floor <- floor(min(flow.real$Value, na.rm = TRUE))
    y_top   <- max(y_floor + auto_range, max(flow.real$Value, na.rm = TRUE)) # never cut off data
    plot <- plot + ggplot2::coord_cartesian(ylim = c(y_floor, y_top))
  }

  plot
}

#' Two-panel plot: real-time levels above, historic daily levels below
#'
#' Upper panel: this year's 5-minute real-time water levels. Lower panel:
#' daily levels for each year in `select_years` over the same window, with the
#' current year in thick black and the comparison year dashed.
#'
#' @param station_number WSC station number.
#' @param select_years Years drawn in the lower panel (default: last 20 years).
#' @param start_month,start_day,end_month,end_day Plot window (month/day).
#' @param highlight_year Year drawn in thick black (default: current year).
#' @param compare_year Year drawn dashed dodger blue (default: last year;
#'   `NA` for none).
#' @param y_min,y_max y-axis limits of the lower (historic) panel.
#' @param hr_y_min,hr_y_max y-axis limits of the upper (real-time) panel.
#'   If not set, both panels use the range of all the data shown, so nothing
#'   is cut off.
#' @param show_max_line Draw a dashed line on the upper panel at the highest
#'   level in the lower panel.
#' @param title Plot title (default: HYDAT station name and number).
#' @param save Save a PNG to `save_path`.
#' @param station_title,GSL_after_1972 Kept for compatibility (not used).
#' @param legend_position,line_size,point_size,legend_text_size Plot styling.
#' @param plot_width,plot_height,dpi PNG size (cm) and resolution.
#' @param save_path Folder for the PNG.
#' @return A combined ggplot (or only the lower panel if there is no
#'   real-time data).
#' @export
Double_Level_Plot <- function(
  station_number = "07OB008",
  select_years = (lubridate::year(Sys.Date()) - 19):lubridate::year(Sys.Date()),
  start_month = "04",
  start_day = "01",
  end_month = "05",
  end_day = "30",
  highlight_year = lubridate::year(Sys.Date()),
  compare_year = highlight_year - 1,
  station_title = F,
  GSL_after_1972 = F,
  legend_position = "right",
  line_size = 0.5,
  point_size = 0.5,
  legend_text_size = 8,
  y_min = NA,
  y_max = NA,
  hr_y_min = NA,
  hr_y_max = NA,
  show_max_line = FALSE,
  title = NULL,
  save = TRUE,
  plot_width = 19,
  plot_height = 13,
  dpi = 300,
  save_path = freshet_save_path()
)
{
  this_year <- lubridate::year(Sys.Date())
  window_start <- as.Date(paste(this_year, start_month, start_day, sep = "-"))
  window_end   <- as.Date(paste(this_year, end_month, end_day, sep = "-"))

  # 1. Upper panel data: this year's 5-minute real-time levels ----
  flow.real <- tryCatch({
    tidyhydat::realtime_ws(station_number = station_number,
                           parameters = 46,
                           start_date = window_start,
                           end_date = min(Sys.Date(), window_end))
  }, error = function(e) {
    message("Note: No high-res realtime data for ", station_number, ": ", e$message)
    NULL
  })
  if (!is.null(flow.real) && nrow(flow.real) > 0) {
    flow.real[,2] <- flow.real[,2] - (7*60*60) # Removes seven hours from UTC to convert to MT
  } else {
    flow.real <- NULL
  }

  # 2. Lower panel data: daily levels for each selected year ----
  ## 2.a station metadata and historic data ----
  station <- tidyhydat::hy_stations(station_number)
  level.historic <- (tidyhydat::hy_daily_levels(station_number = station_number)
                     [,-c(3,5)])
  colnames(level.historic) <- c("STATION_NUMBER", "Date", "Level")

  ## 2.b if select_years includes the past 2 years, append daily means of real-time data ----
  if (max(select_years) >= lubridate::year(Sys.Date() - 730)) {
    level.real.time <- tidyhydat::realtime_ws(station_number = station_number,
                                              parameters = 46,
                                              start_date = as.Date(ifelse(max(lubridate::year(level.historic$Date)) == lubridate::year(Sys.Date() - 365),
                                                                          paste(paste(lubridate::year(Sys.Date() - 365)), "01", "01", sep = "-"),
                                                                          paste(paste(lubridate::year(Sys.Date() - 730)), "01", "01", sep = "-"))),
                                              end_date = as.Date(ifelse(lubridate::year(Sys.Date()) > max(select_years),
                                                                        paste(max(select_years), "12", "31", sep = "-"),
                                                                        paste(Sys.Date()))))

    level.real.time <- level.real.time %>%
      dplyr::group_by(STATION_NUMBER, lubridate::year(Date), lubridate::yday(Date)) %>%
      dplyr::summarize(Date = mean(lubridate::date(Date)),
                       Level = mean(Value), .groups = "drop")
    level.real.time <- level.real.time[,-c(2,3)]
    # keep HYDAT where it exists, real-time only for the days HYDAT does not cover
    level.real.time <- level.real.time[level.real.time$Date > max(level.historic$Date), ]
    level.df <- dplyr::bind_rows(level.historic, level.real.time)
  } else {
    level.df <- level.historic
  }

  ## 2.c leap years: drop Feb 29 so every year has 365 days ----
  level.df <- level.df[!(format(level.df$Date,"%m") == "02" & format(level.df$Date, "%d") == "29"), , drop = FALSE]

  ## 2.d remap every year onto a common (non-leap) dummy year ----
  dummy <- 2015
  plot_years <- level.df %>%
    dplyr::mutate(Year_Real = lubridate::year(Date)) %>%
    dplyr::filter(Year_Real %in% select_years) %>%
    dplyr::mutate(Date = as.Date(paste(dummy, lubridate::month(Date), lubridate::day(Date), sep = "-"))) %>%
    dplyr::rename(Value = Level)

  d_start <- as.Date(paste(dummy, start_month, start_day, sep = "-"))
  d_end   <- as.Date(paste(dummy, end_month, end_day, sep = "-"))
  new.data <- plot_years %>% dplyr::filter(Date >= d_start, Date <= d_end)
  if (nrow(new.data) == 0) stop("No daily level data for ", station_number, " in the selected window/years.")

  ## 2.e colours: one hue per year, highlight year in black ----
  gg_color_hue <- function(n) {
    hues = seq(15, 375, length = n+1)
    hcl(h=hues, l=65, c=100)[1:n]
  }
  yrs <- sort(unique(new.data$Year_Real))
  other <- setdiff(yrs, highlight_year)
  values <- stats::setNames(gg_color_hue(max(length(other), 1))[seq_along(other)], other)
  if (highlight_year %in% yrs) values <- c(values, stats::setNames("black", highlight_year))

  n_years <- length(yrs)
  legend_number <- if (n_years <= 25) 1 else if (n_years <= 50) 2 else if (n_years <= 60) 3 else if (n_years <= 80) 4 else if (n_years <= 100) 5 else 6

  ## 2.f y range shared by both panels (unless set) ----
  all_vals <- c(new.data$Value, if (!is.null(flow.real)) flow.real$Value)
  auto_lim <- range(all_vals, na.rm = TRUE)
  level_max <- max(new.data$Value, na.rm = TRUE)

  ## 2.g lower panel ----
  plot <- ggplot2::ggplot(new.data, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::theme_classic() +
    ggplot2::labs(subtitle = paste0("Historic Daily Water Levels (", min(yrs), "-", max(yrs), ")"),
                  x = "Date", y = "Water Level (m)") +
    ggplot2::scale_x_date(date_breaks = "1 week", labels = scales::date_format("%b %d")) +
    ggplot2::theme(legend.position = legend_position,
                   legend.text = ggplot2::element_text(size = legend_text_size)) +
    ggplot2::geom_line(ggplot2::aes(colour = factor(Year_Real)), linewidth = line_size) +
    ggplot2::geom_line(data = new.data[new.data$Year_Real == highlight_year, ], linewidth = line_size + 1) +
    ggplot2::scale_colour_manual(name = "", values = values, na.translate = FALSE)

  if (!is.na(compare_year) && compare_year %in% yrs) {
    plot <- plot + ggplot2::geom_line(data = new.data[new.data$Year_Real == compare_year, ],
                                      colour = "dodgerblue", linetype = "dashed")
  }

  if (legend_position == "right") {
    plot <- plot + ggplot2::guides(colour = ggplot2::guide_legend(ncol = legend_number))
  } else if (legend_position %in% c("top", "bottom")) {
    plot <- plot + ggplot2::guides(colour = ggplot2::guide_legend(nrow = legend_number, byrow = TRUE))
  }

  low_lim <- if (!is.na(y_min) && !is.na(y_max)) c(y_min, y_max) else auto_lim
  plot <- plot + ggplot2::coord_cartesian(xlim = c(d_start, d_end), ylim = low_lim)

  # 3. Upper panel ----
  if (is.null(flow.real)) {
    message("No high-res data for ", station_number, " - returning historical plot only.")
    plot <- plot + ggplot2::labs(title = title %||% paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"))
    if (save) {
      ggplot2::ggsave(paste0(station$STATION_NUMBER, "_", Sys.Date(), ".png"),
                      plot = plot, device = "png", path = save_path,
                      width = plot_width, height = plot_height, units = "cm", dpi = dpi)
    }
    return(plot)
  }

  hr_lim <- if (!is.na(hr_y_min) && !is.na(hr_y_max)) c(hr_y_min, hr_y_max) else auto_lim
  plot2 <- ggplot2::ggplot(flow.real, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::geom_point(size = point_size) +
    ggplot2::theme_classic() +
    ggplot2::coord_cartesian(xlim = as.POSIXct(c(window_start, window_end + 1)), ylim = hr_lim) +
    ggplot2::labs(title = title %||% paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                  subtitle = paste0(this_year, " Water Levels (5 minute resolution)"),
                  y = "Water Level (m)") +
    ggplot2::theme(axis.title.x = ggplot2::element_blank())

  if (isTRUE(show_max_line)) {
    plot2 <- plot2 + ggplot2::geom_hline(yintercept = level_max, linetype = "dashed")
  }

  # 4. Combine and save ----
  plot_combine <- ggpubr::ggarrange(plot2, plot, nrow = 2, common.legend = TRUE, legend = legend_position)

  if (save) {
    ggplot2::ggsave(paste0(station$STATION_NUMBER, "_", Sys.Date(), ".png"),
                    plot = plot_combine, device = "png", path = save_path,
                    scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = dpi)
  }

  plot_combine
}


#' Plot recent high-resolution water levels
#'
#' @export
Levels_HighRes <- function(station_number,
                           previous_days = 10,
                           y_min = NA,
                           y_max = NA,
                           plot_width = 16,
                           plot_height = 10,
                           save_path = freshet_save_path())
{
  station <- tidyhydat::allstations %>%
    subset(STATION_NUMBER == station_number)

  flow.real <- tidyhydat::realtime_ws(station_number = station_number,
                                         parameters = 46,
                                         start_date = lubridate::date(Sys.time() - 60*60*24*previous_days),
                                         end_date = Sys.Date())

  flow.real[,2] <- flow.real[,2] - (7*60*60) # Removes seven hours to convert to MT

  Flow <- flow.real %>%
    dplyr::filter(Date > (Sys.Date() - (60*60*24*previous_days)))

  plot <- ggplot2::ggplot(Flow, ggplot2::aes(x = Date, y = Value)) +
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    #ggplot2::geom_hline(yintercept = 344.88, linetype = "dashed", colour = "grey") +
    #ggplot2::geom_hline(yintercept = 344.68, linetype = "dashed") +
    ggplot2::theme_classic() +
    ggplot2::labs(title = paste0(station$STATION_NAME, " (", station$STATION_NUMBER, ")"),
                  subtitle = "High Resolution Water Level Data",
                  x = "Date", y = "Water Level (m)")

  if ((is.na(y_min) == F) && (is.na(y_max) == F)) {
    plot <- plot +
      ggplot2::ylim(y_min, y_max)
  }

  ggplot2::ggsave(paste0(station$STATION_NUMBER, Sys.Date(), "_Levels_HighRes.png"),
                  plot = plot, device = "png",
                  path = save_path,
                  scale = 1, width = plot_width, height = plot_height, units = c("cm"), dpi = 300)

  plot

}

