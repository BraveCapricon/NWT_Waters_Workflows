
# CDDF (Cumulative Degree Days of Freezing) Functions

# Purpose : Calculate and plot cumulative degree days of freezing per year
#           for a community, following the hydroclim package patterns.
# Depends : hydroclim package must be loaded (provides clim_calc_daily,
#           clim_parameter, analysis_prep, and the %>% operator)


# Function 1: clim_calc_cddf -----

#' Calculate cumulative degree days of freezing (CDDF) for each year
#'
#' For every day in the defined season, a Freezing Degree Day (FDD) is
#' max(0, -mean_temp).  The CDDF is the running cumulative sum of FDDs from
#' the start of the season to each day.  One CDDF time series is produced per
#' year, aligned to a common reference timeline so years can be compared.
#'
#' @param site          Character. Community/site name as stored in the
#'                      hydroclim database (e.g. "Aklavik").
#' @param start_year    Numeric. First water year to include (labelled by the
#'                      year the season *ends*, e.g. 2026 = Oct 2025–Apr 2026).
#' @param end_year      Numeric. Last water year to include.
#' @param water_year_start Numeric 1–12. Month where the water year begins
#'                      (default 1 = January calendar year).
#' @param start_month   Numeric 1–12. Month the CDDF season begins
#'                      (default 10 = October).
#' @param start_day     Numeric 1–31. Day within start_month the season begins
#'                      (default 1).
#' @param end_month     Numeric 1–12. Month the CDDF season ends
#'                      (default 5 = May).
#' @param end_day       Numeric 1–31. Day within end_month the season ends
#'                      (default 31).
#'
#' @return A tibble with one row per site × season-day, containing:
#'   Date, Value (mean temp), Site, Parameter, WaterYear, CalendarYear,
#'   WaterYear   – the year the season *ends* (water year convention, e.g. 2026
#'                 for the Oct 2025–Apr 2026 season),
#'   AnalysisDate – pseudo-date mapped to a reference season for alignment
#'                  across years (autumn/winter portion → 1900-mm-dd,
#'                  spring portion of a cross-year season → 1901-mm-dd),
#'   FDD   – daily freezing degree days (max(0, -temp)),
#'   CDDF  – cumulative FDD from season start to this day,
#'   MissingDays – count of NA temperature days in that season year.
#' @export
clim_calc_cddf <- function(
    site,
    start_year,
    end_year,
    water_year_start = 1,
    start_month      = 10, # make default start month for finding CDDF is October
    start_day        = 1, 
    end_month        = 5, # make default end month for finding CDDF as end of May
    end_day          = 31
) {
  
  # ---- 1. Fetch daily mean temperature via the standard hydroclim pipeline ----
  daily_data <- clim_calc_daily(
    site             = site,
    parameter        = "mean_temp",
    start_year       = start_year,
    end_year         = end_year,
    water_year_start = water_year_start
  )
  
  # ---- 2. Does the season cross a calendar-year boundary? -------------------
  # e.g. Sep–May  → cross_year = TRUE
  # e.g. Jun–Aug  → cross_year = FALSE
  cross_year <- start_month > end_month
  
  # ---- 3. Filter rows to season window and assign WaterYear / AnalysisDate -----
  # cross_year = TRUE ==> the period crosses a calendar year i.e., water_year
  if (cross_year) {
    
    # A date belongs to the season when:
    #   month > start_month            (e.g. Oct, Nov, Dec)
    #   month < end_month              (e.g. Jan, Feb, Mar, Apr)
    #   month == start_month AND day >= start_day
    #   month == end_month   AND day <= end_day
    daily_data <- daily_data %>%
      dplyr::filter(
        lubridate::month(Date) >  start_month |
          lubridate::month(Date) <  end_month   |
          (lubridate::month(Date) == start_month & lubridate::day(Date) >= start_day) |
          (lubridate::month(Date) == end_month   & lubridate::day(Date) <= end_day)
      ) %>%
      dplyr::mutate(
        # Water year = the year the season *ends* (matches hydroclim convention)
        # e.g. Oct 2025, Nov 2025, Dec 2025 → WaterYear 2026
        #      Jan 2026, Feb 2026, Apr 2026 → WaterYear 2026
        WaterYear = dplyr::if_else(
          lubridate::month(Date) >= start_month,
          lubridate::year(Date) + 1L,     # autumn portion: add one year
          lubridate::year(Date)           # spring portion: year as-is
        ),
        # Align all seasons to the same reference axis:
        #   autumn/winter part (month >= start_month) → reference year 1900
        #   spring part         (month <= end_month)  → reference year 1901
        AnalysisDate = dplyr::if_else(
          lubridate::month(Date) >= start_month,
          as.Date(format(Date, "1900-%m-%d")),
          as.Date(format(Date, "1901-%m-%d"))
        )
      )
    
  } else {
    
    # Same-calendar-year season: Jun–Aug, etc.
    daily_data <- daily_data %>%
      dplyr::filter(
        (lubridate::month(Date) >  start_month & lubridate::month(Date) <  end_month) |
          (lubridate::month(Date) == start_month & lubridate::day(Date) >= start_day) |
          (lubridate::month(Date) == end_month   & lubridate::day(Date) <= end_day)
      ) %>%
      dplyr::mutate(
        WaterYear   = lubridate::year(Date),
        AnalysisDate = as.Date(format(Date, "1900-%m-%d"))
      )
  }
  
  # Remove any seasons that fall outside the requested start_year:end_year
  daily_data <- dplyr::filter(daily_data,
                              WaterYear >= start_year,
                              WaterYear <= end_year)
  
  # ---- 4. Compute FDD and running CDDF per site × season year ---------------
  cddf_data <- daily_data %>%
    dplyr::arrange(Site, WaterYear, Date) %>%
    dplyr::group_by(Site, WaterYear) %>%
    dplyr::mutate(
      # variable FDD = daily degree day value
      FDD         = pmax(0, -tidyr::replace_na(Value, 0)), # for freezing negate the temperature so that cold days can produce a positive value
      # cumulative
      CDDF        = cumsum(FDD),
      MissingDays = sum(Count)
    ) %>%
    dplyr::ungroup()
  
  dplyr::as_tibble(cddf_data)
}


# Function 2: clim_plot_cddf -----
#' Plot cumulative degree days of freezing (CDDF) with historic percentile bands
#'
#' Internally calls \code{clim_calc_cddf()} to obtain the data.  Historic years
#' are summarised into Min–Max, 10th–90th, and 25th–75th percentile ribbons;
#' one or more selected years are overlaid as coloured lines (following the
#' same visual language as \code{hydro_plot_dayofyear()}).
#'
#' @param site            Character. Community/site name.
#' @param select_year     Numeric vector. Season year(s) to highlight.
#' @param start_year      Numeric. First year of the historical record.
#' @param end_year        Numeric. Last year of the historical record.
#' @param water_year_start Numeric 1–12. Water year start month (default 1).
#' @param start_month     Numeric 1–12. Season start month (default 9 = Sep).
#' @param start_day       Numeric 1–31. Season start day (default 1).
#' @param end_month       Numeric 1–12. Season end month (default 5 = May).
#' @param end_day         Numeric 1–31. Season end day (default 31).
#' @param historic        Logical. Draw percentile ribbons (default TRUE).
#' @param line_colours    Character vector. Colours for selected year lines.
#'                        Auto-expands with rainbow() if more years than colours.
#' @param legend_position Character. ggplot2 legend position (default "top").
#' @param line_size       Numeric. Line width for selected years (default 0.5).
#' @param point_size      Numeric. Point size for selected years (default 0).
#' @param legend_text_size Numeric. Legend font size (default 8).
#' @param y_min           Numeric or NA. Lower y-axis limit (default NA = auto).
#' @param y_max           Numeric or NA. Upper y-axis limit (default NA = auto).
#' @param save            Logical. Write plot to disk (default FALSE).
#' @param plot_width      Numeric. Width in cm (default 18).
#' @param plot_height     Numeric. Height in cm (default 11).
#' @param dpi             Numeric. Resolution (default 900).
#' @param file_name       Character or NULL. File stem; auto-named if NULL.
#' @param extension       Character. File format extension (default "png").
#'
#' @return A ggplot2 object.
#' @export
clim_plot_cddf <- function(
    site,
    select_year,
    start_year,
    end_year,
    water_year_start  = 1,
    start_month       = 10,
    start_day         = 1,
    end_month         = 5,
    end_day           = 31,
    truncate_date     = Sys.Date(),
    historic          = TRUE,
    line_colours      = c("dodgerblue", "blue4", "green4", "red4", "purple4", "yellow4"),
    legend_position   = "top",
    line_size         = 0.5,
    point_size        = 0,
    legend_text_size  = 8,
    y_min             = NA,
    y_max             = NA,
    save              = FALSE,
    plot_width        = 18,
    plot_height       = 11,
    dpi               = 900,
    file_name         = NULL,
    extension         = "png"
) {
  
  # ---- 1. Calculate CDDF for all years including selected --------------------
  cddf_data <- clim_calc_cddf(
    site             = site,
    start_year       = start_year,
    end_year         = end_year,
    water_year_start = water_year_start,
    start_month      = start_month,
    start_day        = start_day,
    end_month        = end_month,
    end_day          = end_day
  )
  
  # ---- 2. Historic percentile statistics per AnalysisDate -------------------
  hist_stats <- cddf_data %>%
    dplyr::group_by(Site, AnalysisDate) %>%
    dplyr::summarise(
      Min = min(CDDF,  na.rm = TRUE),
      Max = max(CDDF,  na.rm = TRUE),
      P10 = quantile(CDDF, 0.10, na.rm = TRUE),
      P25 = quantile(CDDF, 0.25, na.rm = TRUE),
      P75 = quantile(CDDF, 0.75, na.rm = TRUE),
      P90 = quantile(CDDF, 0.90, na.rm = TRUE),
      .groups = "drop"
    )
  
  # ---- 3. Selected year(s) data ---------------------------------------------
  # Truncate the selected year's line to truncate_date so in-progress seasons
  # don't project beyond what has actually been observed.  The historic ribbons
  # and x-axis still span the full season window.
  selected_data <- cddf_data %>%
    dplyr::filter(WaterYear %in% select_year)
  
  if (!is.null(truncate_date) && !is.na(truncate_date)) {
    selected_data <- dplyr::filter(selected_data, Date <= as.Date(truncate_date))
  }
  
  selected_data <- dplyr::select(selected_data, Site, AnalysisDate, WaterYear, CDDF)
  
  # Join so each AnalysisDate row carries both the ribbon bounds and the
  # selected year value(s).  One row per AnalysisDate × WaterYear.
  plot_data <- dplyr::left_join(hist_stats, selected_data,
                                by = c("Site", "AnalysisDate"))
  
  # ---- 4. Build subtitle (period of record) ---------------------------------
  years_available <- cddf_data %>%
    dplyr::filter(!is.na(Value)) %>%
    dplyr::pull(WaterYear) %>%
    unique() %>%
    sort()
  
  record_length <- length(years_available)
  
  runs    <- split(years_available, cumsum(c(1, diff(years_available) != 1)))
  periods <- sapply(runs, function(x) {
    if (length(x) == 1) as.character(x) else paste0(min(x), "\u2013", max(x))
  })
  period_string <- paste(periods, collapse = "; ")
  
  season_label  <- paste0(month.abb[start_month], " ", start_day,
                          " \u2013 ",
                          month.abb[end_month],   " ", end_day)
  title_text    <- paste0(site, " \u2013 Cumulative Degree Days of Freezing (CDDF)")
  subtitle_text <- paste0(
    "Season: ", season_label,
    "  |  Record length: ", record_length, " years",
    "  |  Period of record: ", period_string
  )
  
  # ---- 5. Trim / expand line colours to match number of selected years ------
  if (length(select_year) > length(line_colours)) {
    line_colours <- rainbow(length(select_year))
  } else {
    line_colours <- line_colours[seq_along(select_year)]
  }
  
  # ---- 6. Assemble ggplot ---------------------------------------------------
  plot <- ggplot2::ggplot(plot_data,
                          ggplot2::aes(x = AnalysisDate, y = CDDF)) +
    ggplot2::theme_classic() +
    ggplot2::labs(
      title    = title_text,
      subtitle = subtitle_text,
      x        = "Month",
      y        = "Cumulative Degree Days of Freezing (\u00B0C\u00B7days)"
    ) +
    ggplot2::theme(
      plot.title        = ggplot2::element_text(color = "gray20", size = 12, face = "bold"),
      plot.subtitle     = ggplot2::element_text(color = "gray40", size = 11),
      legend.position      = legend_position,
      legend.text          = ggplot2::element_text(size = legend_text_size)
    ) +
    ggplot2::scale_x_date(
      date_breaks = "2 weeks",
      labels      = scales::date_format("%b %d")
    ) +
    ggplot2::scale_colour_manual(
      values       = line_colours,
      na.translate = FALSE,
      name         = ""
    )
  
  if (historic) {
    plot <- plot +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = Min, ymax = Max,
                                        fill = "Min \u2013 Max")) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = P10, ymax = P90,
                                        fill = "10th \u2013 90th Percentile")) +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = P25, ymax = P75,
                                        fill = "Average Range")) +
      ggplot2::scale_fill_manual(
        name   = "",
        breaks = c("Average Range",
                   "10th \u2013 90th Percentile",
                   "Min \u2013 Max"),
        values = c("gray75", "gray85", "gray95")
      )
  }
  
  plot <- plot +
    ggplot2::geom_line(
      ggplot2::aes(colour = factor(WaterYear)),
      linewidth = line_size,
      na.rm     = TRUE
    ) +
    ggplot2::geom_point(
      ggplot2::aes(colour = factor(WaterYear)),
      shape  = 19,
      size   = point_size,
      na.rm  = TRUE
    )
  
  if (!is.na(y_min) || !is.na(y_max)) {
    plot <- plot + ggplot2::coord_cartesian(
      ylim = c(
        if (!is.na(y_min)) y_min else NA,
        if (!is.na(y_max)) y_max else NA
      )
    )
  }
  
  # ---- 7. Save if requested -------------------------------------------------
  if (save) {
    if (is.null(file_name)) {
      file_name <- paste0(
        gsub(" ", "_", site), "_CDDF_",
        paste(select_year, collapse = "_")
      )
    }
    ggplot2::ggsave(
      paste0(file_name, ".", extension),
      plot,
      width  = plot_width,
      height = plot_height,
      units  = "cm",
      dpi    = dpi
    )
  }
  
  plot
}


# Function 3: cddf_plot_communities -----
#' Box plot of CDDF values at a specific date across multiple communities
#'
#' For each supplied community, calls \code{clim_calc_cddf()} and extracts the
#' cumulative CDDF at \code{end_date} for every historical year.  Produces a
#' box plot with one box per community, historical years as jittered grey dots,
#' and \code{select_year} highlighted as a coloured point — mirroring the
#' visual style of \code{clim_plot_to_date()}.
#'
#' @param sites                Character vector. Community/site names.
#' @param select_year          Numeric. Season year to highlight on the plot.
#' @param start_year           Numeric. First year of the historical record.
#' @param end_year             Numeric. Last year of the historical record.
#' @param end_date             Date or character. Date within the season to
#'                             compute CDDF up to (default \code{Sys.Date()}).
#' @param water_year_start     Numeric 1–12. Water year start month (default 1).
#' @param start_month          Numeric 1–12. Season start month (default 10).
#' @param start_day            Numeric 1–31. Season start day (default 1).
#' @param end_month            Numeric 1–12. Season end month (default 5).
#' @param end_day              Numeric 1–31. Season end day (default 31).
#' @param max_missing_days     Numeric. Maximum allowed missing days per
#'                             season-year (default 10).
#' @param point_colour         Character. Colour for the selected-year point
#'                             (default "red").
#' @param select_year_point_size Numeric. Point size for selected year (default 2).
#' @param historic_point_size  Numeric. Point size for historical jitter (default 1).
#' @param legend_position      Numeric length-2 or character. Legend position
#'                             (default c(0.1, 0.95)).
#' @param y_min                Numeric or NA. Lower y-axis limit (default NA).
#' @param y_max                Numeric or NA. Upper y-axis limit (default NA).
#' @param title                Character or NULL. Plot title; auto-generated if NULL.
#' @param save                 Logical. Write plot to disk (default FALSE).
#' @param plot_width           Numeric. Width in cm (default 16).
#' @param plot_height          Numeric. Height in cm (default 10).
#' @param dpi                  Numeric. Resolution (default 900).
#' @param file_name            Character or NULL. File stem; auto-named if NULL.
#' @param extension            Character. File format extension (default "png").
#'
#' @return A ggplot2 object.
#' @export
cddf_plot_communities <- function(
    sites,
    select_year,
    start_year,
    end_year,
    end_date               = Sys.Date(),
    water_year_start       = 1,
    start_month            = 10,
    start_day              = 1,
    end_month              = 5,
    end_day                = 31,
    max_missing_days       = 10,
    point_colour           = "red",
    select_year_point_size = 2,
    historic_point_size    = 1,
    legend_position        = c(0.1, 0.95),
    y_min                  = NA,
    y_max                  = NA,
    title                  = NULL,
    save                   = FALSE,
    plot_width             = 16,
    plot_height            = 10,
    dpi                    = 900,
    file_name              = NULL,
    extension              = "png"
) {
  
  end_date   <- as.Date(end_date)
  cross_year <- start_month > end_month
  
  # Map end_date month/day to the reference AnalysisDate axis (1900 or 1901)
  m        <- lubridate::month(end_date)
  d        <- lubridate::day(end_date)
  ref_year <- if (cross_year && m < start_month) "1901" else "1900"
  target_analysis_date <- as.Date(sprintf("%s-%02d-%02d", ref_year, m, d))
  
  # ---- 1. Compute CDDF across all sites at once -----------------------------
  cddf_data <- clim_calc_cddf(
    site             = sites,
    start_year       = start_year,
    end_year         = end_year,
    water_year_start = water_year_start,
    start_month      = start_month,
    start_day        = start_day,
    end_month        = end_month,
    end_day          = end_day
  )
  
  # ---- 2. Extract CDDF at end_date per site × WaterYear --------------------
  plot_data <- cddf_data %>%
    dplyr::filter(AnalysisDate <= target_analysis_date) %>%
    dplyr::group_by(Site, WaterYear) %>%
    dplyr::mutate(MissingDays = sum(Count)) %>%  # recount for the filtered window
    dplyr::slice_tail(n = 1) %>%
    dplyr::ungroup() %>%
    dplyr::filter(MissingDays <= max_missing_days) %>%
    dplyr::select(Site, WaterYear, CDDF, MissingDays)
  
  # Order communities as supplied
  plot_data$Site <- ordered(plot_data$Site, levels = sites)
  
  plot_year <- plot_data$WaterYear == select_year
  
  # ---- 3. Labels ------------------------------------------------------------
  year_label <- if (cross_year) {
    paste0(select_year - 1L, "/", select_year)
  } else {
    as.character(select_year)
  }
  
  if (is.null(title)) {
    title <- "Cumulative Degree Days of Freezing (CDDF) by Community"
  }
  
  subtitle_text <- paste0(
    "Season to: ", format(end_date, "%B %d, %Y"),
    "  |  Highlighted: ", year_label,
    "  |  Season: ", month.abb[start_month], " ", start_day,
    " – ", month.abb[end_month], " ", end_day
  )
  
  # ---- 4. Build plot --------------------------------------------------------
  plot <- ggplot2::ggplot(plot_data,
                          ggplot2::aes(x = Site, y = CDDF, group = Site)) +
    ggplot2::geom_boxplot(notch = FALSE, outlier.shape = NA) +
    ggplot2::geom_jitter(
      data   = plot_data[!plot_year, ],
      colour = "grey", alpha = 0.75, size = historic_point_size
    ) +
    ggplot2::geom_point(
      data = plot_data[plot_year, ],
      ggplot2::aes(colour = year_label),
      alpha = 1,
      size  = select_year_point_size
    ) +
    ggplot2::theme_classic() +
    ggplot2::scale_colour_manual(
      name   = "",
      values = stats::setNames(point_colour, year_label)
    ) +
    ggplot2::theme(
      legend.position = legend_position,
      axis.text.x     = ggplot2::element_text(angle = 45, hjust = 1),
      plot.title      = ggplot2::element_text(color = "gray20", size = 12, face = "bold"),
      plot.subtitle   = ggplot2::element_text(color = "gray40", size = 11)
    ) +
    ggplot2::labs(
      title    = title,
      subtitle = subtitle_text,
      x        = "Community",
      y        = "CDDF (°C·days)"
    )
  
  if (!is.na(y_min) || !is.na(y_max)) {
    plot <- plot + ggplot2::ylim(
      if (!is.na(y_min)) y_min else NA,
      if (!is.na(y_max)) y_max else NA
    )
  }
  
  # ---- 5. Save if requested -------------------------------------------------
  if (save) {
    if (is.null(file_name)) {
      file_name <- paste0("CDDF_communities_", format(end_date, "%Y%m%d"))
    }
    ggplot2::ggsave(
      paste0(file_name, ".", extension),
      plot,
      width  = plot_width,
      height = plot_height,
      units  = "cm",
      dpi    = dpi
    )
  }
  
  plot
}


# Example -----

# # Load hydroclim package first (adjust path as needed):
# devtools::load_all(paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/R_Scripts/Packages/hydroclim"))
#
# # ---- Calculate CDDF (returns daily cumulative tibble per year) -------------
# cddf_daily <- clim_calc_cddf(
#   site        = "Hay River",
#   start_year  = 1951,   # WaterYear = ending year; first full season = Oct 1950–May 1951
#   end_year    = 2026,
#   start_month = 4,  # default: Oct 1 → May 31
#   start_day   = 1,
#   end_month   = 5,
#   end_day     = 31
# )

# cddf_daily

# Annual total CDDF (value at season end per year):
# cddf_annual<-cddf_daily %>%
#   dplyr::group_by(WaterYear) %>%
#   dplyr::slice_tail(n = 1) %>%
#   dplyr::select(WaterYear, CDDF, MissingDays)

# cddf_annual%>%
#   dplyr::arrange(desc(CDDF))

# ---- Plot CDDF with percentile ribbons ------------------------------------
# WaterYear 2026 = Oct 2025 – May 2026
# clim_plot_cddf(
#   site         = "Hay River",
#   select_year  = c(2021,2022, 2024, 2025, 2026),      # highlight two recent seasons
#   water_year_start = 1,
#   start_year   = 1951,
#   start_month       = 1,
#   start_day         = 1,
#   end_month         = 4,
#   end_day           = 30,
#   end_year     = 2026,
#   historic     = TRUE,
#   line_colours = c("dodgerblue", "red4"),
#   point_size   = 1,
#   save         = T,
#   file_name = paste0("Hay_River_CDDF_Jan2026_to_Present")
# )
#
# # Custom season — only the deep-winter months (Nov 1 → Mar 31):
# clim_plot_cddf(
#   site         = "Inuvik",
#   select_year  = 2026,
#   start_year   = 1956,
#   end_year     = 2026,
#   start_month  = 11,
#   start_day    = 1,
#   end_month    = 3,
#   end_day      = 31
# )

# ---- Communities box plot (CDDF to today) ----------------------------------
# cddf_plot_communities(
#   sites        = c("Fort Liard", "Watson Lake", "Fort Nelson", "Fort Simpson"),
#   select_year  = 2026,
#   start_year   = 1951,
#   end_year     = 2026,
#   end_date     = Sys.Date(),
#   water_year_start = 10,
#   start_month  = 10,
#   start_day    = 1,
#   end_month    = 5,
#   end_day      = 31,
#   max_missing_days = 10,
#   title        = "Cumulative Degree Days of Freezing for Liard River Basin Communities",
#   legend_position = c(0.1, 0.95),
#   save         = FALSE,
#   file_name    = paste0("CDDF_Liard_communities_", Sys.Date())
# )
