# =============================================================================
# 2. BULLETIN - CLIMATE PLOTS (hydroclim)
# =============================================================================
# Monthly rain / precipitation / temperature boxplots, cumulative
# precipitation to date, CDDF (Oct 1 - today+7) / CDDT (Mar 15 - May 15),
# daily temperature (Jan-Dec),
# the climate station network map and the FTS360 station data download.
#
# Run order:  1_Bulletin_Update_Climate.R -> 2_Bulletin_Climate.R -> 3_Bulletin_Hydro.R
# (Run_1_2_3_Monthly_Bulletin.bat runs all three automatically and writes a log to logs/)
#
# Needs the merged climate file from 1_Bulletin_Update_Climate.R.
# All years and water-year windows come from hydroclim::bulletin_settings(),
# so nothing needs editing month to month. Runtime ~3-5 min.
#
# Outputs: Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/Climate Plots/
#          (FTS csv: Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/)
# =============================================================================

cat("Starting climate plots...\n")
start_time <- Sys.time()
if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf, no plot windows

library(nwtclimate) # downloadFTS()
library(hydroclim) # keep attached: freshet's CDDF/CDDT functions call hydroclim functions unqualified

# 1. SETTINGS ------------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

# Folder for today's bulletin, and the climate plots subfolder inside it
# (the plot functions save to `save_path` or to the working directory)
bulletin_dir <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", Sys.Date())
save_path    <- file.path(bulletin_dir, "Climate Plots")

# Merged climate file written by 1_Bulletin_Update_Climate.R (nwtclimate package folder)
climate_file <- paste0(user, "NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/ECCC_Climate_Data_Merged.rds")

# What to run
run_station_map       <- TRUE
run_monthly_boxplots  <- TRUE
run_cumulative_precip <- TRUE
run_degree_days       <- TRUE # CDDF (Oct 1 - today+7) + CDDT (Mar 15 - May 15), 4 seasons each
run_temp_timeseries   <- TRUE # daily mean temperature, Jan-Dec
run_fts_download      <- TRUE

# Background of the station map (section 2): "carto" (CARTO light, no labels;
# uses CARTO_API_KEY from .Renviron), "carto_labels", "carto_dark", "esri_topo",
# "esri_imagery", "esri_gray", "osm", "none" - see hydroclim::basemap_options()
basemap <- "carto"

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
setwd(save_path) # CDDF/CDDT plots save to the working directory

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
      hydroclim::add_basemap(basemap) %>%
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

# 5. CUMULATIVE DEGREE DAYS OF FREEZING / THAWING -----------------------------------
# One CDDF and one CDDT plot per community, with historic Min-Max / 10-90th /
# 25-75th ribbons and 4 highlighted seasons (this one + the 3 before it).
#
#  CDDF: Oct 1 -> today + 7 calendar days. The current season's line stops at
#        the last day of data (yesterday); the 3 past seasons and the ribbons
#        carry on for the extra 7 days, so you can see where they went next.
#  CDDT: Mar 15 -> May 15 (spring melt). "This year" = the latest spring that has
#        started: until Mar 15 that is last spring, from Mar 15 the new one.
#
# Season year label: the freshet functions label a season by the year it ENDS
# when it crosses Jan 1 (Oct -> Jan..Sep), otherwise by its calendar year
# (Oct -> Oct..Dec, and Mar -> May). dd_season_year below follows that rule.
# Note: missing days count as 0 degree days, so gappy years plot low.

if (run_degree_days) {
  dd_colours <- c("green4", "purple4", "dodgerblue", "red4") # oldest -> this season (red)

  ## CDDF window: Oct 1 of the current winter -> today + 7 days
  data_end    <- as.Date(s$data_end_date)
  oct1_year   <- as.integer(format(data_end, "%Y")) - (as.integer(format(data_end, "%m")) < 10)
  cddf_start  <- as.Date(sprintf("%d-10-01", oct1_year))
  cddf_end    <- min(as.Date(s$report_date) + 7, as.Date(sprintf("%d-09-30", oct1_year + 1L)))
  cddf_end_m  <- as.integer(format(cddf_end, "%m"))
  cddf_end_d  <- as.integer(format(cddf_end, "%d"))
  # Window ending in October (first days of the season): the freshet function
  # takes the whole month when start and end month are both October
  if (cddf_end_m == 10) cddf_end_d <- 31L
  # Season label year (see note above)
  cddf_year   <- if (cddf_end_m >= 10) oct1_year else oct1_year + 1L
  cddf_years  <- cddf_year - 3:0
  cddf_label  <- paste0("Oct1-", month.abb[cddf_end_m], cddf_end_d)

  ## CDDT window: Mar 15 -> May 15 of the latest spring that has started
  cddt_year   <- as.integer(format(data_end, "%Y"))
  if (data_end < as.Date(sprintf("%d-03-15", cddt_year))) cddt_year <- cddt_year - 1L
  cddt_years  <- cddt_year - 3:0

  cat("CDDF: Oct 1 -", format(cddf_end, "%b %d"), "| seasons", paste(cddf_years, collapse = ", "), "\n")
  cat("CDDT: Mar 15 - May 15 | springs", paste(cddt_years, collapse = ", "), "\n")

  for (i in communities) {
    tryCatch(
      print(freshet::clim_plot_cddf(
        site = i,
        select_year = cddf_years,
        start_year = 1951,
        end_year = cddf_year,
        start_month = 10, start_day = 1,
        end_month = cddf_end_m, end_day = cddf_end_d,
        truncate_date = s$data_end_date, # current season stops at the last day of data
        line_colours = dd_colours,
        save = TRUE,
        file_name = paste0(i, "_CDDF_", cddf_label)
      )),
      error = function(e) cat("ERROR [ CDDF |", i, "] :", conditionMessage(e), "\n")
    )

    tryCatch(
      print(freshet::clim_plot_cddt(
        site = i,
        select_year = cddt_years,
        start_year = 1951,
        end_year = cddt_year,
        start_month = 3, start_day = 15,
        end_month = 5, end_day = 15,
        truncate_date = s$data_end_date,
        line_colours = dd_colours,
        save = TRUE,
        file_name = paste0(i, "_CDDT_Mar15-May15")
      )),
      error = function(e) cat("ERROR [ CDDT |", i, "] :", conditionMessage(e), "\n")
    )
  }
}

# 6. DAILY MEAN TEMPERATURE TIME SERIES (Jan 1 - Dec 31) ----------------------------
# Current calendar year to date against the historic daily range
# (reference period 1991 to last year). Line colour = percentile of each day.

if (run_temp_timeseries) {
  temp_year <- as.integer(format(s$data_end_date, "%Y"))
  climate_master <- readRDS(climate_file) # read once, shared by all communities

  for (i in communities) {
    tryCatch({
      p <- freshet::Temps(
        site = i,
        variable = "Mean",
        select_year = temp_year,
        start_year = 1991,
        end_year = temp_year - 1,
        start_month = 1, start_day = 1,
        end_month = 12, end_day = 31,
        ymin = -50, ymax = 35,       # points outside this range are dropped
        legend_position = "right",
        save = FALSE,
        climate_data = climate_master
      )
      print(p)
      ggplot2::ggsave(file.path(save_path, paste0(i, "_temp_Jan-Dec.png")), p,
                      width = 20, height = 10, units = "cm", dpi = 300)
    }, error = function(e) cat("ERROR [ Temp time series |", i, "] :", conditionMessage(e), "\n"))
  }
}

# 7. FTS STATION DATA (csv) ---------------------------------------------------------
# FTS data can be downloaded 3 ways: the FTS 360 website, downloadFTS() in R,
# or the Oracle database connection in R.

if (run_fts_download) {
  # downloadFTS() writes to the working directory: put the csv in today's
  # bulletin folder (not in Climate Plots), then come back
  setwd(bulletin_dir)
  tryCatch(
    nwtclimate::downloadFTS(
      start_date  = paste0(s$fts_start_date, "T05:00:00Z"),
      end_date    = paste0(Sys.Date(), "T07:00:00Z"),
      output_date = Sys.Date(),
      email       = fts_email,
      password    = fts_password
    ),
    error = function(e) cat("ERROR [ FTS download ] :", conditionMessage(e), "\n"),
    finally = setwd(save_path)
  )
}

# 8. EXAMPLES AND DATA EXPLORATION (optional) -----------------------------------------
# One example for every kind of plot this script makes, plus a few extras.
# They are commented out so the batch file does not run them.
#
# To test one, in a fresh R session (no need to run sections 1-7):
#   1. Uncomment and run 8.0 (setup, once per session).
#   2. Uncomment and run the example you want.
# Uncomment / comment: select the lines under the ## heading, Ctrl+Shift+C.
# Comment them out again before running the batch file.
# All use save = FALSE (plot only). To save a plot: set save = TRUE, and change
# file_name (no extension, .png is added). The file goes to save_path (set in 8.0).

## 8.0 Setup for the examples (run first, once per R session) -----
library(hydroclim) # freshet's CDDF/CDDT functions call hydroclim functions unqualified
user         <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
climate_file <- paste0(user, "NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/ECCC_Climate_Data_Merged.rds")
hydroclim::hydroclim_set_climate_data(climate_file)
s <- hydroclim::bulletin_settings() # years and windows for today
save_path <- getwd() # where save = TRUE writes. Any folder works, e.g. "C:/Users/<you>/Desktop"
setwd(save_path)     # CDDF/CDDT functions always save to the working directory

## 8.0b Weather network record map (section 2) -----
# No single function: set run_station_map <- TRUE and run sections 1 and 2.
# The map shows in the RStudio Viewer and is saved as
# ECCC_weather_network_records_map.html in save_path.

## 8.1 Monthly boxplot with a fixed y-axis (section 3) -----
# # parameter: "rain", "Precipitation"/"precip", "mean_temp"
# hydroclim::clim_plot_monthly(
#     site = "Norman Wells", 
#     parameter = "precip",
#     start_year = 1950, end_year = s$monthly_end_year, select_year = s$monthly_select_year,
#     water_year_start = s$monthly_start_month, water_year_end = s$monthly_end_month,
#     water_year = s$monthly_water_year, max_missing_days = 11,
#     file_name = paste0(site, "_precip_monthly"),
#     y_min = 0, y_max = 70, legend_position = c(0.1, 0.99), save = TRUE
#   )

## 8.1b Monthly mean temperature boxplot -----
# hydroclim::clim_plot_monthly(
#     site = "Yellowknife", parameter = "mean_temp",
#     start_year = 1950, end_year = s$monthly_end_year, select_year = s$monthly_select_year,
#     water_year_start = s$monthly_start_month, water_year_end = s$monthly_end_month,
#     water_year = s$monthly_water_year, max_missing_days = 4,
#     file_name = "Yellowknife_mean_temp_monthly",
#     legend_position = c(0.5, 0.99), save = FALSE
# )

## 8.2 Cumulative precipitation to date (section 4) -----
# # One site or several. water_year = TRUE + water_year_start = 10 = since Oct 1.
# hydroclim::clim_plot_to_date(
#     site = c("Yellowknife", "Hay River"),
#     parameter = "precip",
#     select_year = s$current_water_year,
#     water_year_start = 10,
#     end_year = s$cum_end_year,
#     end_date = s$data_end_date,
#     max_missing_days = 10,
#     y_min = 0, y_max = NA,
#     legend_position = c(0.5, 0.99),
#     title = "Cumulative precipitation since Oct 1 - Yellowknife and Hay River",
#     file_name = "Cumulative precip Yellowknife and Hay River",
#     save = FALSE,
#     water_year = TRUE
# )

## 8.3 CDDF for one community, custom window (section 5) -----
# # Season Oct 1 -> Dec 15, highlighting 2023-2026 (the Oct-Dec seasons are
# # labelled by their calendar year). For a season that crosses Jan 1
# # (e.g. Oct 1 -> Apr 30) the label is the year it ENDS (2027 = Oct 2026 - Apr 2027).
# freshet::clim_plot_cddf(
#     site = "Hay River",
#     select_year = 2023:2026,
#     start_year = 1951, end_year = 2026,
#     start_month = 10, start_day = 1,
#     end_month = 12, end_day = 15,
#     truncate_date = s$data_end_date,    # current season stops at the last day of data
#     line_colours = c("green4", "purple4", "dodgerblue", "red4"),
#     file_name = "Hay River_CDDF_Oct1-Dec15",
#     save = FALSE
# )

## 8.3b CDDF for the whole winter, Oct 1 -> Apr 30 -----
# freshet::clim_plot_cddf(
#     site = "Inuvik",
#     select_year = c(s$current_water_year - 1L, s$current_water_year),
#     start_year = 1956, end_year = s$current_water_year,
#     start_month = 10, start_day = 1,
#     end_month = 4, end_day = 30,
#     truncate_date = s$data_end_date,
#     line_colours = c("dodgerblue", "red4"),
#     file_name = "Inuvik_CDDF_Oct1-Apr30",
#     save = FALSE
# )

## 8.4 CDDF to date, several communities on one box plot -----
# freshet::cddf_plot_communities(
#     sites = c("Fort Liard", "Watson Lake", "Fort Nelson", "Fort Simpson"),
#     select_year = s$current_water_year,
#     start_year = 1951, end_year = s$current_water_year,
#     end_date = s$data_end_date,
#     water_year_start = 10,
#     start_month = 10, start_day = 1,
#     end_month = 5, end_day = 31,
#     max_missing_days = 10,
#     title = "Cumulative Degree Days of Freezing for Liard River Basin Communities",
#     file_name = "CDDF_Liard_communities",
#     save = FALSE
# )

## 8.5 CDDT for one community, Mar 15 -> May 15 (section 5) -----
# # Springs are labelled by their calendar year.
# freshet::clim_plot_cddt(
#     site = "Fort Simpson",
#     select_year = 2023:2026,
#     start_year = 1951, end_year = 2026,
#     start_month = 3, start_day = 15,
#     end_month = 5, end_day = 15,
#     truncate_date = s$data_end_date,
#     line_colours = c("green4", "purple4", "dodgerblue", "red4"),
#     file_name = "Fort Simpson_CDDT_Mar15-May15",
#     save = FALSE
# )

## 8.6 CDDT to date, several communities on one box plot -----
# freshet::cddt_plot_communities(
#     sites = c("Fort Smith", "Hay River", "Fort Simpson", "Yellowknife"),
#     select_year = 2026,
#     start_year = 1951, end_year = 2026,
#     end_date = as.Date("2026-05-15"),
#     start_month = 3, start_day = 15,
#     end_month = 5, end_day = 15,
#     max_missing_days = 10,
#     title = "Cumulative Degree Days of Thawing, Mar 15 - May 15",
#     file_name = "CDDT_communities_Mar15-May15",
#     save = FALSE
# )

## 8.7 Daily mean temperature, Jan 1 -> Dec 31 (section 6) -----
# # variable: "Mean", "Min" or "Max". Narrow the window with start_/end_month.
# freshet::Temps(
#     site = "Yellowknife",
#     variable = "Mean",
#     select_year = as.integer(format(s$data_end_date, "%Y")),
#     start_year = 1991,
#     end_year = as.integer(format(s$data_end_date, "%Y")) - 1,
#     start_month = 1, start_day = 1,
#     end_month = 12, end_day = 31,
#     ymin = -50, ymax = 35,
#     legend_position = "right",
#     save_path = save_path, # no file_name: always saved as <site>_<date>_Temperature.png
#     save = FALSE,
#     climate_data = readRDS(climate_file)
# )

## 8.8 Daily climate time series, comparing sites -----
# hydroclim::clim_plot_timeseries(
#     site = c("Hay River", "Yellowknife", "Fort Simpson", "Inuvik"),
#     parameter = "temp", start_year = 2020, end_year = 2024, select_year = 2024,
#     water_year_start = 10,
#     zoom_x = c(as.Date("2024-06-01"), as.Date("2024-08-31")), zoom_y = c(-10, 35),
#     file_name = "Temperature_timeseries_summer2024", # a suffix is added per plot
#     save = FALSE
# )

## 8.9 Climate data exploration -----
# Master <- readRDS(climate_file)
# unique(Master$merged_name)    # ~46 communities
# unique(Master$station_id)     # ~101 stations

# # Record period for each station
# Data_Records <- Master |>
#     dplyr::group_by(station_name, station_id) |>
#     dplyr::summarise(
#       start_year         = min(year, na.rm = TRUE),
#       end_year           = max(year, na.rm = TRUE),
#       total_unique_years = dplyr::n_distinct(year),
#       time_span          = end_year - start_year + 1,
#       .groups = "drop"
#     ) |>
#     dplyr::arrange(start_year)
# Data_Records

# # Days of record per year for one community
# Master |>
#     dplyr::filter(merged_name == "Fort McPherson") |>
#     dplyr::group_by(year) |>
#     dplyr::summarise(days_recorded = sum(!is.na(total_precip)), .groups = "drop")


# 9. RUN TIME ------------------------------------------------------------------------
elapsed_secs <- round(as.numeric(Sys.time() - start_time, units = "secs"))
cat(sprintf("Climate plots done in %02d:%02d (MM:SS). Figures saved in: %s\n",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60), save_path))
