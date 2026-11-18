# Report assembly --------------------------------------------------------

#' Basin map(s) to insert for a basin
#'
#' @keywords internal
#' @noRd
get_basin_maps <- function(basin_name, Hydrometric_List) {
  maps_path <- paste0(freshet_file("maps"), "/")
  maps <- list()

  if(basin_name == "Hay River") {
    maps[[1]] <- list(path = paste0(maps_path, "Hay_gauges.jpg"), width = 6.49, height = 5.07)
  }
  if(basin_name == "Liard River") {
    maps[[1]] <- list(path = paste0(maps_path, "Liard_gauges.jpg"), width = 6.49, height = 5.35)
  }
  if(basin_name == "Mackenzie River") {
    # Show Sahtu map if Norman Wells is active, otherwise FS map for upper stations
    if("10KA001" %in% Hydrometric_List) {
      maps[[1]] <- list(path = paste0(maps_path, "Mack_Sahtu_V3.png"), width = 6.5, height = 4.93)
    } else if(any(c("10FB007", "10FB006", "10GC001") %in% Hydrometric_List)) {
      maps[[1]] <- list(path = paste0(maps_path, "Mack_at_FS_gauges_V2.jpg"), width = 6.5, height = 5.03)
    }
  }
  if(basin_name == "Beaufort Delta") {
    maps[[1]] <- list(path = paste0(maps_path, "Mack_Peel_Delta_V2.png"), width = 6.5, height = 5.08)
  }

  return(maps)
}

#' Default report sections (river basins) for a set of stations
#'
#' Splits the stations into the report's basin sections using the
#' [station_lists] (`Slave_River_GSL_List`, `Hay_River_List`, ...). Stations
#' that are in none of the lists go in an "Other Stations" section.
#'
#' @param Hydrometric_List Station numbers.
#' @return A named list: section name -> station numbers (in report order).
#' @export
default_river_basins <- function(Hydrometric_List) {
  lists <- list(
    "Slave River and Great Slave Lake" = Slave_River_GSL_List,
    "Hay River"       = Hay_River_List,
    "Liard River"     = Liard_River_List,
    "Mackenzie River" = Mackenzie_River_List,
    "Beaufort Delta"  = Beaufort_Delta_List,
    "Peel River"      = Peel_River_list
  )
  basins <- lapply(lists, function(l) intersect(Hydrometric_List, l))
  basins <- basins[lengths(basins) > 0]
  other <- setdiff(Hydrometric_List, unlist(basins))
  if (length(other)) basins[["Other Stations"]] <- other
  basins
}

#' Generate the spring break-up Word report
#'
#' Builds the NWT Water Monitoring Bulletin (break-up report) from
#' `Template_BreakUpReport.docx`: title, current status, water level summary
#' table, one section per river basin (status notes, station map, hydrographs,
#' gauge photos), weather (air temperature plots + ECCC forecast screenshots),
#' Factors to Watch (from `Template_FactorsToWatch.docx`) and the appendices
#' (river ice imagery placeholder, high-resolution / historic level plots).
#'
#' Every step is wrapped so one failing station, site or screenshot does not
#' stop the report: the problem is reported with `message()` and noted in the
#' document.
#'
#' @param Hydrometric_List Station numbers to include.
#' @param output_path Path of the .docx to write.
#' @param Climate_List Communities for the air temperature plots.
#' @param climate_start_month,climate_start_day Start of the temperature plots
#'   (they run to today).
#' @param climate_hist_years Years used for the normal band of the
#'   temperature plots (also used in the caption).
#' @param plot_start_month,plot_start_day Start of the Appendix B plots.
#' @param plot_end_month,plot_end_day End of the Appendix B plots. `NULL`
#'   (default) = one week after today.
#' @param double_level_n_years Number of years in the Appendix B historic panel.
#' @param plot_settings Optional per-station plot settings for Appendix B: a
#'   data frame with a `station` column and any of `y_min`, `y_max`
#'   (historic panel), `hr_y_min`, `hr_y_max` (real-time panel),
#'   `show_max_line` and `title`. Stations not listed use automatic limits.
#' @param hydro_years Years drawn on the basin hydrographs (default: last
#'   year and this year).
#' @param Weather_URLs Named vector: community -> weather.gc.ca page, for the
#'   forecast screenshots.
#' @param days_back Days of WSC gauge photos to include.
#' @param last_report Date-time of the previous bulletin (for the
#'   "change since last report" column).
#' @param peak_data Historic peaks table, see [read_historic_peaks()].
#' @param climate_data Merged climate data (see [read_climate_data()]); if
#'   `NULL`, [Temps()] reads it from `getOption("freshet.climate_data_dir")`.
#' @param river_basins Named list: section name -> station numbers. Default:
#'   [default_river_basins()].
#' @param camera_stations Stations with WSC field cameras (photos are only
#'   requested for these).
#' @param status_notes Optional named list of character vectors with the
#'   current status bullets. Use the name `"Overall"` for the summary at the
#'   top and the basin section names for each basin. Sections without notes
#'   get an empty "Current Status" heading to fill in Word.
#' @return The output path, invisibly.
#' @export
generate_spring_breakup_report <- function(Hydrometric_List, output_path, Climate_List = NULL,
                                           climate_start_month = 03, climate_start_day = 01,
                                           climate_hist_years = 1991:(lubridate::year(Sys.Date()) - 1),
                                           plot_start_month = "03", plot_start_day = "15",
                                           plot_end_month = NULL, plot_end_day = NULL,
                                           double_level_n_years = 20,
                                           plot_settings = NULL,
                                           hydro_years = lubridate::year(Sys.Date()) - 1:0,
                                           Weather_URLs = NULL, days_back = 2,
                                           last_report = NULL,
                                           peak_data = read_historic_peaks(),
                                           climate_data = NULL,
                                           river_basins = default_river_basins(Hydrometric_List),
                                           camera_stations = unique(c(WSC_images_NT, WSC_images_AB,
                                                                      WSC_images_YT, WSC_images_BC)),
                                           status_notes = list()) {

  doc <- officer::read_docx(path = freshet_file("templates", "Template_BreakUpReport.docx"))

  current_datetime <- lubridate::with_tz(Sys.time(), tzone = "America/Edmonton")
  current_year <- lubridate::year(current_datetime)
  formatted_datetime <- paste0(format(current_datetime, "%B"), " ", lubridate::day(current_datetime), ", ",
                               current_year, " at ", format(current_datetime, "%H:%M"))

  if (is.null(plot_end_month) || is.null(plot_end_day)) {
    plot_end <- Sys.Date() + 7
    plot_end_month <- format(plot_end, "%m")
    plot_end_day   <- format(plot_end, "%d")
  }

  caption <- function(text, size = NULL) {
    officer::fpar(
      officer::ftext("Above", officer::fp_text(font.family = "Times New Roman", italic = TRUE, font.size = size %||% 11)),
      officer::ftext(text, officer::fp_text(font.family = "Times New Roman", font.size = size %||% 11))
    )
  }
  add_status <- function(doc, key) {
    doc <- officer::body_add_par(doc, "Current Status:", style = "heading 2")
    notes <- status_notes[[key]]
    if (length(notes)) {
      for (n in notes) doc <- officer::body_add_par(doc, paste0("• ", n), style = "List Paragraph")
    } else {
      doc <- officer::body_add_par(doc, "")  # to be filled in manually in Word
    }
    doc
  }

  title_style <- officer::fp_text(font.size = 36, font.family = "Calibri Light", color = "#808285")

  # 1. Title ----
  doc <- doc %>%
    officer::body_add_fpar(officer::fpar(officer::ftext("NWT Water Monitoring Bulletin", title_style))) %>%
    officer::body_add_fpar(officer::fpar(officer::ftext(paste0("– ", formatted_datetime), title_style))) %>%
    officer::body_add_par("") %>%
    officer::body_add_par("") %>%
    officer::body_add_par("")

  # 2. Current status + water levels summary table ----
  doc <- add_status(doc, "Overall")
  doc <- doc %>%
    officer::body_add_par("") %>%
    officer::body_add_par("Water Levels Summary:", style = "heading 2")

  wl_table <- tryCatch({
    if (is.null(last_report)) stop("last_report not supplied")
    WL_status_flextable(WL_status_data(Hydrometric_List, last_report, peak_data = peak_data))
  }, error = function(e) {
    message("Error generating water levels table: ", e$message)
    NULL
  })
  if (!is.null(wl_table)) {
    doc <- doc %>% body_add_flextable(wl_table, align = "center") %>% officer::body_add_par("")
  } else {
    doc <- doc %>% officer::body_add_par("Water level data is currently unavailable.")
  }

  # 3. Table of contents ----
  doc <- doc %>%
    officer::body_add_par("") %>%
    officer::body_add_par("Contents", style = "TOC Heading") %>%
    officer::body_add_toc(level = 3) %>%
    officer::body_add_break()

  # 4. Station metadata, hydrographs and photos ----
  stations_data <- tryCatch(
    tidyhydat::hy_stations() %>% dplyr::filter(STATION_NUMBER %in% Hydrometric_List),
    error = function(e) {
      message("Error loading HYDAT data: ", e$message)
      data.frame(STATION_NUMBER = character(), STATION_NAME = character())
    })

  all_plots <- list()
  all_images <- list()

  for (station in Hydrometric_List) {
    message("Processing station: ", station)

    all_plots[[station]] <- tryCatch({
      hydro_plot_dayofyear(
        parameter = "level",
        station_number = station,
        select_years = hydro_years,
        after_bennett = station %in% Post_Bennett,
        historic_min = NA,
        historic_max = min(hydro_years) - 1,
        historic = T,
        log_scale = F,
        start_month = 01,
        start_day = 01,
        end_month = 12,
        end_day = 31,
        line_colours = c("dodgerblue", "blue4","green4", "red4", "purple4", "yellow4"),
        legend_position = "top",
        line_size = 0.3,
        point_size = 0,
        y_min = NA,
        y_max = NA,
        save = F,
        plot_width = 18,
        plot_height = 11,
        file_name = paste0("Hydrograph_", station)
      )
    }, error = function(e) {
      message("Error creating hydrograph for station ", station, ": ", e$message)
      NULL
    })

    if (station %in% camera_stations) {
      tryCatch({
        images_info <- retrieve_all_recent_images(station, days_back = days_back)
        image_paths <- lapply(images_info, function(x) x$path)
        if (length(image_paths) > 0) all_images[[station]] <- image_paths
      }, error = function(e) {
        message("Image error for station ", station, ": ", e$message)
      })
    }
  }

  # 5. One section per river basin ----
  for (basin_name in names(river_basins)) {
    stations <- river_basins[[basin_name]]

    doc <- doc %>%
      officer::body_add_par("") %>%
      officer::body_add_par(basin_name, style = "heading 1")
    doc <- add_status(doc, basin_name)

    ## 5.a basin map ----
    basin_maps <- get_basin_maps(basin_name, Hydrometric_List)
    basin_maps <- Filter(function(m) file.exists(m$path), basin_maps)
    if (length(basin_maps) > 0) {
      doc <- doc %>% officer::body_add_par("Station Map:", style = "heading 2")
      for (map_info in basin_maps) {
        doc <- doc %>%
          officer::body_add_img(src = map_info$path, width = map_info$width, height = map_info$height) %>%
          officer::body_add_fpar(caption(": Map of Hydrometric Stations and nearby communities for the plots included in this section."),
                                 style = "Normal") %>%
          officer::body_add_par("")
      }
    }

    ## 5.b hydrographs ----
    doc <- doc %>% officer::body_add_par("Hydrometric Data:", style = "heading 2")
    for (station in stations) {
      if (!is.null(all_plots[[station]])) {
        doc <- doc %>%
          officer::body_add_par(get_formatted_location_name(station, stations_data), style = "heading 3") %>%
          officer::body_add_gg(all_plots[[station]], width = 6.36, height = 3.66) %>%
          officer::body_add_fpar(caption(paste0(" - Water level data for ", get_formatted_location_caption(station, stations_data),
                                                ". Daily average levels for ",
                                                paste(setdiff(hydro_years, current_year), collapse = ", "),
                                                " also are shown here.")),
                                 style = "Normal")
      }
    }

    ## 5.c gauge photos ----
    basin_photos <- stations[stations %in% names(all_images)]
    if (length(basin_photos)) {
      doc <- doc %>%
        officer::body_add_par("") %>%
        officer::body_add_par("Gauge photos:", style = "heading 2")
      for (station in basin_photos) {
        doc <- doc %>% officer::body_add_par(get_formatted_location_name(station, stations_data), style = "heading 3")
        for (img_path in all_images[[station]]) {
          if (!file.exists(img_path)) next
          timestamp_str <- gsub(".*_(\\d{8}T\\d{6})Z\\.jpg", "\\1", basename(img_path))
          img_datetime <- lubridate::with_tz(as.POSIXct(timestamp_str, format = "%Y%m%dT%H%M%S", tz = "UTC"),
                                             "America/Edmonton")
          img_when <- paste0(format(img_datetime, "%B"), " ", lubridate::day(img_datetime), " at ", format(img_datetime, "%H:%M"))
          doc <- doc %>%
            officer::body_add_img(src = img_path, width = 6.5, height = 3.66) %>%
            officer::body_add_fpar(caption(paste0(" - ", get_formatted_location_caption(station, stations_data),
                                                  " hydrometric gauge photo from ", img_when,
                                                  ". Photo courtesy of Water Survey of Canada and GNWT."), size = 10),
                                   style = "Normal")
        }
      }
    }

    all_plots[stations] <- NULL
    all_images[stations] <- NULL
    doc <- doc %>% officer::body_add_break()
  }

  # 6. Weather ----
  doc <- doc %>%
    officer::body_add_par("") %>%
    officer::body_add_par("Weather Data:", style = "heading 1") %>%
    officer::body_add_par(paste(
      "Weather information informs how snow and ice will melt and provides information about",
      "how this spring is unfolding relative to previous springs. Warmer than normal conditions",
      "early in the spring allow for additional energy to melt the snowpack and soften river ice.",
      "Rain-on-snow events can cause rapid melt of snowpacks and facilitate quick delivery of",
      "snowmelt water to rivers. Locations included here cover basin areas that feed into NWT",
      "rivers that are currently undergoing break-up."), style = "Normal") %>%
    officer::body_add_par(paste(
      "The first set of figures show how temperatures have been relative to average (dark grey",
      "band) this spring, while the second set is Environment and Climate Change Canada (ECCC)",
      "weather forecast data for the next seven days."), style = "Normal") %>%
    officer::body_add_par("")

  ## 6.a air temperature plots ----
  for (site in Climate_List) {
    message("Processing climate data for: ", site)
    temp_plot <- tryCatch(
      Temps(
        site = site,
        variable = "Mean",
        select_year = current_year,
        start_month = climate_start_month,
        start_day = climate_start_day,
        end_month = format(Sys.Date(), "%m"),
        end_day = as.numeric(format(Sys.Date(), "%d")),
        start_year = min(climate_hist_years),
        end_year = max(climate_hist_years),
        ymin = -40,
        ymax = 30,
        percentile_plot = TRUE,
        legend_position = "none",
        line_size = 0.5,
        point_size = 0.5,
        save = FALSE,
        climate_data = climate_data
      ),
      error = function(e) {
        message("Error creating temperature plot for ", site, ": ", e$message)
        NULL
      })

    if (!is.null(temp_plot)) {
      doc <- doc %>%
        officer::body_add_par(paste0(site, " Air Temperature"), style = "heading 3") %>%
        officer::body_add_gg(temp_plot, width = 6.36, height = 3.66) %>%
        officer::body_add_fpar(caption(paste0(" - Daily mean air temperature for ", site,
                                              ". Shaded areas represent the historical range (",
                                              min(climate_hist_years), "-", max(climate_hist_years), ").")),
                               style = "Normal") %>%
        officer::body_add_par("")
    } else {
      doc <- doc %>% officer::body_add_par(paste0("Temperature data for ", site, " is currently unavailable."))
    }
  }

  ## 6.b ECCC 7-day forecast screenshots ----
  if (length(Weather_URLs) > 0) {
    doc <- doc %>%
      officer::body_add_par("Weather Forecasts:", style = "heading 2") %>%
      officer::body_add_par("")

    for (community in names(Weather_URLs)) {
      message("Capturing weather forecast for: ", community)
      temp_img <- tempfile(fileext = ".png")
      ok <- tryCatch({
        webshot::webshot(url = Weather_URLs[[community]], file = temp_img,
                         vwidth = 1200, vheight = 1600, selector = "details.wxo-fcst", delay = 5)
        file.exists(temp_img) && file.info(temp_img)$size > 0
      }, error = function(e) {
        message("Error capturing forecast for ", community, ": ", e$message)
        FALSE
      })
      if (isTRUE(ok)) {
        doc <- doc %>%
          officer::body_add_par(paste0(community, " seven-day weather forecast:"), style = "Normal") %>%
          officer::body_add_img(src = temp_img, width = 6.5, height = 5.5) %>%
          officer::body_add_par("")
      } else {
        doc <- doc %>% officer::body_add_par(paste0("Weather forecast for ", community, " could not be retrieved."))
      }
    }
  }

  # 7. Factors to watch (template) ----
  doc <- doc %>% officer::body_add_docx(src = freshet_file("templates", "Template_FactorsToWatch.docx"))

  # 8. Appendices ----
  doc <- doc %>%
    body_add_par("Appendix A: River Ice Imagery", style = "heading 1") %>%
    body_add_par("", style = "Normal") %>%
    officer::body_add_par(" ")

  doc <- doc %>%
    body_add_par("Appendix B: High resolution and historic water level plots", style = "heading 1") %>%
    body_add_par("", style = "Normal")

  setting <- function(station, col, default) {
    if (is.null(plot_settings) || !col %in% names(plot_settings)) return(default)
    v <- plot_settings[[col]][plot_settings$station == station]
    if (length(v) == 0 || is.na(v[1])) default else v[1]
  }
  double_level_years <- (current_year - double_level_n_years + 1):current_year

  for (station in Hydrometric_List) {
    p2 <- tryCatch(
      Double_Level_Plot(
        station_number = station,
        select_years = double_level_years,
        start_month = plot_start_month,
        start_day = plot_start_day,
        end_month = plot_end_month,
        end_day = plot_end_day,
        legend_position = "none",
        line_size = 0.5,
        point_size = 0.5,
        legend_text_size = 8,
        y_min = setting(station, "y_min", NA),
        y_max = setting(station, "y_max", NA),
        hr_y_min = setting(station, "hr_y_min", NA),
        hr_y_max = setting(station, "hr_y_max", NA),
        show_max_line = setting(station, "show_max_line", FALSE),
        title = setting(station, "title", NULL),
        plot_width = 19,
        plot_height = 13,
        dpi = 300
      ),
      error = function(e) {
        message("Error creating double level plot for station ", station, ": ", e$message)
        NULL
      })
    if (is.null(p2)) next

    doc <- doc %>%
      officer::body_add_par(get_formatted_location_name(station, stations_data), style = "heading 3") %>%
      officer::body_add_gg(p2, width = 6.36, height = 3.89) %>%
      officer::body_add_fpar(caption(paste0(
        " - The upper graph in the figure presents real time water level data at 5-minute resolution. ",
        "The lower graph shows daily average levels relative to the previous ", double_level_n_years, " years (",
        current_year, " levels: thick black; ", current_year - 1, " levels: dashed dodger blue).")),
        style = "Normal") %>%
      officer::body_add_par("")
  }

  # 9. Save ----
  print(doc, target = output_path)
  message("Report saved: ", output_path)
  invisible(output_path)
}

#' Formatted station location name
#'
#' @keywords internal
#' @noRd
get_formatted_location_name <- function(station, stations_data, filler_words = c("The", "Near", "At", "Above", "Below")) {
  location_name <- stations_data %>%
    dplyr::filter(STATION_NUMBER == station) %>%
    pull(STATION_NAME) %>%
    first() %>%
    {if(length(.) > 0 && !is.na(.)) . else paste("Station", station)}

  formatted_name <- title_case_name(location_name)

  for (word in filler_words) {
    # Replace only if preceded by a space (not at start) and followed by space or end of string
    formatted_name <- gsub(
      paste0("(?<=\\s)", word, "(?=\\s|$)"),
      tolower(word),
      formatted_name,
      perl = TRUE
    )
  }

  return(paste0(formatted_name, " [", station, "]"))
}

#' Formatted station location caption
#'
#' @keywords internal
#' @noRd
get_formatted_location_caption <- function(station, stations_data, filler_words = c("The", "Near", "At", "Above", "Below")) {
  get_formatted_location_name(station, stations_data, filler_words)
}

#' Title-case a station name, keeping "Mc" names right (Fort McPherson)
#'
#' @keywords internal
#' @noRd
title_case_name <- function(x) {
  gsub("\\bMc([a-z])", "Mc\\U\\1", stringr::str_to_title(x), perl = TRUE)
}
