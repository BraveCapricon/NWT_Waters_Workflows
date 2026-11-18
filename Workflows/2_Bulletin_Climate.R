# =============================================================================
# 2. BULLETIN - CLIMATE PLOTS (hydroclim)
# =============================================================================
# Monthly rain / precipitation / temperature boxplots, cumulative
# precipitation to date, the climate station network map and the FTS360
# station data download.
#
# Run order:  1_Bulletin_Update_Climate.R -> 2_Bulletin_Climate.R -> 3_Bulletin_Hydro.R
# (Run_1_2_3_Monthly_Bulletin.bat runs all three automatically and writes a log to logs/)
#
# Needs the merged climate file from 1_Bulletin_Update_Climate.R.
# All years and water-year windows come from hydroclim::bulletin_settings(),
# so nothing needs editing month to month. Runtime ~3-5 min.
#
# Outputs: Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/
# =============================================================================

cat("Starting climate plots...\n")
start_time <- Sys.time()
if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf, no plot windows

library(nwtclimate) # downloadFTS()
library(hydroclim)

# 1. SETTINGS ------------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

# Figures for this bulletin
save_path <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", Sys.Date())

# Merged climate file written by 1_Bulletin_Update_Climate.R (nwtclimate package folder)
climate_file <- paste0(user, "NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/ECCC_Climate_Data_Merged.rds")

# What to run
run_station_map       <- TRUE
run_monthly_boxplots  <- TRUE
run_cumulative_precip <- TRUE
run_fts_download      <- TRUE

# FTS360 login for downloadFTS(). You can type them here, e.g.
#   fts_email <- "your.name@gov.nt.ca"; fts_password <- "your-password"
# but for scheduled runs it is safer to keep them in .Renviron
# (FTS360_EMAIL=... and FTS360_PASSWORD=...), which is what these lines read.
fts_email    <- Sys.getenv("FTS360_EMAIL")
fts_password <- Sys.getenv("FTS360_PASSWORD")

# Years and windows for today (see ?bulletin_settings).
# To re-make a past bulletin: bulletin_settings("2026-07-08")
s <- hydroclim::bulletin_settings()
print(s)

dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
setwd(save_path) # downloadFTS() writes to the working directory

# Climate data (read once, cached in memory)
hydroclim::hydroclim_set_climate_data(climate_file)
if (difftime(Sys.time(), file.mtime(climate_file), units = "days") > 2) {
  warning("The climate file is more than 2 days old - did 1_Bulletin_Update_Climate.R run?",
          call. = FALSE)
}

# Communities for the monthly boxplots
communities <- c(
  "Mackenzie",
  "Peace River",
  "Fort St John",
  "High Level",
  "Fort Chipewyan",
  "Fort Nelson",
  "Watson Lake",
  #"Athabasca", # 1 Oct 2025 - ECCC no longer uploading data, not reported on
  "Fort McMurray",
  "Fort Smith",
  "Hay River",
  "Yellowknife",
  "Fort Simpson",
  "Fort Good Hope",
  "Norman Wells",
  "Inuvik",
  "Fort Liard",
  "Fort McPherson"
)

# 2. WEATHER NETWORK RECORD MAP ---------------------------------------------------
# Every station in the merged climate dataset, coloured by precipitation
# record length. Saved as ECCC_weather_network_records_map.html.

if (run_station_map) {
  tryCatch({
    Master <- readRDS(climate_file)

    stations_record_sf <- Master %>%
      dplyr::group_by(station_name) %>%
      dplyr::summarise(
        merged_name    = dplyr::first(merged_name[!is.na(merged_name)]),
        lat            = dplyr::first(lat[!is.na(lat)]),
        lon            = dplyr::first(lon[!is.na(lon)]),
        n_years        = dplyr::n_distinct(year[!is.na(total_precip)]),
        start_year     = if (any(!is.na(total_precip))) min(year[!is.na(total_precip)]) else NA_real_,
        end_year       = if (any(!is.na(total_precip))) max(year[!is.na(total_precip)]) else NA_real_,
        record_periods = {
          y <- sort(unique(year[!is.na(total_precip)]))
          if (length(y) == 0) {
            NA_character_
          } else {
            b <- cumsum(c(1, diff(y) != 1))
            paste(tapply(y, b, function(x) if (length(x) == 1) as.character(x) else paste0(min(x), "-", max(x))),
                  collapse = ", ")
          }
        },
        obs_days       = sum(!is.na(total_precip)),
        .groups        = "drop"
      ) %>%
      dplyr::arrange(station_name) %>%
      dplyr::filter(!is.na(lat), !is.na(lon)) %>%
      sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, sf_column_name = "location")

    # Blue = long record, red = short
    num_pal <- leaflet::colorNumeric(palette = "RdYlBu", domain = stations_record_sf$n_years, reverse = TRUE)

    popup_content <- paste0(
      "<b>Station: </b>", stations_record_sf$station_name, "<br/>",
      "<b>Group: </b>", stations_record_sf$merged_name, "<br/>",
      "<b>Record Period: </b>", stations_record_sf$record_periods, "<br/>",
      "<b>Total Years: </b>", stations_record_sf$n_years, "<br/>",
      "<b>Observation Days: </b>", stations_record_sf$obs_days
    )

    weather_station_map <- leaflet::leaflet(stations_record_sf) %>%
      leaflet::addProviderTiles(leaflet::providers$OpenStreetMap) %>%
      leaflet::addCircleMarkers(
        radius = 7, stroke = TRUE, color = "black", weight = 1,
        fillColor = ~num_pal(n_years), fillOpacity = 0.8,
        label = ~station_name, popup = popup_content
      ) %>%
      leaflet::addLegend(pal = num_pal, values = ~n_years,
                         title = "Record Length (Years)", position = "bottomright")

    # Show in the RStudio Viewer when run by hand; always save the HTML
    if (interactive()) print(weather_station_map)
    htmlwidgets::saveWidget(
      widget        = weather_station_map,
      file          = file.path(save_path, "ECCC_weather_network_records_map.html"),
      selfcontained = rmarkdown::pandoc_available() # one file if pandoc is available
    )
  }, error = function(e) cat("ERROR [ Station map ] :", conditionMessage(e), "\n"))
}

# 3. MONTHLY BOXPLOTS: rain, total precipitation, mean temperature ----------------
# Oct-Mar: water year, months Oct -> Mar. Apr-Sep: calendar year, Apr -> Sep.

if (run_monthly_boxplots) {
  monthly_plots <- list(
    # parameter, max_missing_days, legend position, file suffix
    list(param = "rain",          max_missing = 3, legend = c(0.1, 0.95), suffix = "_rain"),
    list(param = "Precipitation", max_missing = 4, legend = c(0.5, 0.99), suffix = "_total_precip"),
    list(param = "mean_temp",     max_missing = 4, legend = c(0.5, 0.99), suffix = "_temp_wy")
  )

  for (mp in monthly_plots) {
    for (i in communities) {
      tryCatch(
        hydroclim::clim_plot_monthly(
          site = i,
          parameter = mp$param,
          start_year = 1950,
          end_year = s$monthly_end_year,       # must be set for water_year = TRUE to work
          select_year = s$monthly_select_year, # year highlighted in the plot
          water_year_start = s$monthly_start_month,
          water_year_end = s$monthly_end_month,
          water_year = s$monthly_water_year,
          max_missing_days = mp$max_missing,
          legend_position = mp$legend,
          save = TRUE,
          file_name = paste0(i, mp$suffix)
        ),
        error = function(e) cat("ERROR [ Monthly", mp$param, "|", i, "] :", conditionMessage(e), "\n")
      )
    }
  }
}

# 4. CUMULATIVE PRECIPITATION TO DATE ---------------------------------------------
# Sums run to the last complete day of data (yesterday) for every year.
#
# Cross-reference precip/temp values for AB and BC communities with:
# - AB-Gov-led source: https://acis.alberta.ca/acis/weather-data-viewer.jsp
# - BC-Gov-led source: https://services.pacificclimate.org/met-data-portal-pcds/app/

if (run_cumulative_precip) {

  # Common settings for all cumulative plots
  plot_cum <- function(site, title, file_label, max_missing_days = 10, y_max = NA,
                       water_year = s$cum_water_year, water_year_start = s$cum_start_month,
                       select_year = s$cum_select_year, save = TRUE) {
    tryCatch(
      print(hydroclim::clim_plot_to_date(
        site = site,
        parameter = "precip",
        select_year = select_year,
        water_year_start = water_year_start,
        end_year = s$cum_end_year,
        end_date = s$data_end_date,
        max_missing_days = max_missing_days, # usually 10; 12-14 for sites with more missing data (e.g. Watson Lake)
        y_min = 0,
        y_max = y_max,                       # NA = automatic
        legend_position = c(0.5, 0.99),
        save = save,
        title = title,
        file_name = paste0(file_label, "_", Sys.Date()),
        extension = "png",
        plot_width = 20,
        plot_height = 10,
        water_year = water_year
      )),
      error = function(e) cat("ERROR [ Cumulative:", file_label, "] :", conditionMessage(e), "\n")
    )
  }

  ### Select NWT communities -----
  plot_cum(
    site = c("Fort Smith", "Hay River", "Fort Simpson", "Yellowknife", "Norman Wells", "Inuvik"),
    title = "Cumulative precipitation for select NWT communities",
    file_label = "Cumulative Precip for Select NWT communities",
    y_max = 80
  )

  ### Slave River Basin -----
  # Athabasca removed 1 Oct 2025 (ECCC no longer uploading data)
  plot_cum(
    site = c("Mackenzie", "Fort St John", "Peace River", "High Level", "Fort McMurray",
             "Fort Chipewyan", "Fort Smith"),
    title = "Cumulative precipitation for AB/BC/NWT communities in the Slave River Basin",
    file_label = "Cumulative Precip for Slave River Basin communities",
    max_missing_days = 14
  )

  ### Liard River Basin -----
  plot_cum(
    site = c("Fort Liard", "Fort Nelson", "Fort Simpson", "Watson Lake"),
    title = "Cumulative precipitation for BC_NWT_YT communities in the Liard River Basin",
    file_label = "Cumulative Precip for Liard River Basin communities",
    y_max = 80
  )

  ### Hay River Basin (water year to date) -----
  # From Monthly_Bulletin_JS.R. save = FALSE there - set TRUE to save it.
  plot_cum(
    site = c("Fort Nelson", "High Level", "Hay River"),
    title = "Cumulative precipitation for BC_NWT_YT communities in the Hay River Basin",
    file_label = "Cumulative Precip for Hay River Basin communities",
    water_year = TRUE, water_year_start = 10, select_year = s$current_water_year,
    save = FALSE
  )

  ### Mackenzie River Basin (water year to date) -----
  plot_cum(
    site = c("Fort Smith", "Hay River", "Yellowknife", "Fort Liard", "Fort Simpson",
             "Norman Wells", "Inuvik", "Fort Nelson", "Peace River", "Fort McMurray", "High Level"),
    title = "Cumulative precipitation for select communities in the Mackenzie River Basin",
    file_label = "Cumulative Precip for Mackenzie River Basin communities",
    max_missing_days = 14,
    water_year = TRUE, water_year_start = 10, select_year = s$current_water_year
  )
}

# 5. FTS STATION DATA (csv) ---------------------------------------------------------
# FTS data can be downloaded 3 ways: the FTS 360 website, downloadFTS() in R,
# or the Oracle database connection in R.

if (run_fts_download) {
  tryCatch(
    nwtclimate::downloadFTS(
      start_date  = paste0(s$fts_start_date, "T05:00:00Z"),
      end_date    = paste0(Sys.Date(), "T07:00:00Z"),
      output_date = Sys.Date(),
      email       = fts_email,
      password    = fts_password
    ),
    error = function(e) cat("ERROR [ FTS download ] :", conditionMessage(e), "\n")
  )
}

# 6. EXAMPLES AND DATA EXPLORATION (optional) -----------------------------------------
# Set run_examples <- TRUE, or run the lines you need by hand.

run_examples <- FALSE

if (run_examples) {

  ## 6.1 Monthly boxplot with a fixed y-axis -----
  print(hydroclim::clim_plot_monthly(
    site = "Norman Wells", parameter = "precip",
    start_year = 1950, end_year = s$monthly_end_year, select_year = s$monthly_select_year,
    water_year_start = s$monthly_start_month, water_year_end = s$monthly_end_month,
    water_year = s$monthly_water_year, max_missing_days = 11,
    y_min = 0, y_max = 80, legend_position = c(0.1, 0.99), save = FALSE
  ))

  ## 6.2 Daily climate time series, comparing sites -----
  hydroclim::clim_plot_timeseries(
    site = c("Hay River", "Yellowknife", "Fort Simpson", "Inuvik"),
    parameter = "temp", start_year = 2020, end_year = 2024, select_year = 2024,
    water_year_start = 10,
    zoom_x = c(as.Date("2024-06-01"), as.Date("2024-08-31")), zoom_y = c(-10, 35),
    save = FALSE
  )

  ## 6.3 Climate data exploration -----
  Master <- readRDS(climate_file)
  unique(Master$merged_name)    # ~46 communities
  unique(Master$station_id)     # ~101 stations

  # Record period for each station
  Data_Records <- Master %>%
    dplyr::group_by(station_name, station_id) %>%
    dplyr::summarise(
      start_year         = min(year, na.rm = TRUE),
      end_year           = max(year, na.rm = TRUE),
      total_unique_years = dplyr::n_distinct(year),
      time_span          = end_year - start_year + 1,
      .groups = "drop"
    ) %>%
    dplyr::arrange(start_year)

  # Days of record per year for one community
  Master %>%
    dplyr::filter(merged_name == "Fort McPherson") %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(days_recorded = sum(!is.na(total_precip)), .groups = "drop")
}

# 7. RUN TIME ------------------------------------------------------------------------
elapsed_secs <- round(as.numeric(Sys.time() - start_time, units = "secs"))
cat(sprintf("Climate plots done in %02d:%02d (MM:SS). Figures saved in: %s\n",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60), save_path))
