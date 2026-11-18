# =============================================================================
# NWT Monthly Water Bulletin - hydroclim workflow
# =============================================================================
#
# Merges (and replaces) the old Monthly_Bulletin.R + Monthly_Bulletin_JS.R.
# The old nwtclimate_functions.R (which source()d ~30 hydroclim scripts) is no
# longer needed: all of those functions now come from library(hydroclim).
# The old files are kept in Workflows/archive/.
#
# Run the whole file (Ctrl+Shift+S / Ctrl+Shift+Enter in RStudio).
# Everything is driven by the SETTINGS in section 1 - the years, the water-
# year windows and the FTS start date are computed from today's date, so in
# most months you do not need to edit anything below section 1.
#
# Outputs go to: Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/
#   - hydrographs (level + flow) for ~44 hydrometric stations
#   - Great Slave Lake and Great Bear Lake water level time series
#   - monthly rain / precipitation / temperature boxplots for 17 communities
#   - cumulative precipitation plots for 5 groups of communities
#   - FTS360 station data (csv)
#
# The same workflow, with explanations, is the package vignette:
#   vignette("monthly-bulletin", package = "hydroclim")
# =============================================================================

cat("Starting bulletin assembly...\n")
start_time <- Sys.time()

# 0. PACKAGES ------------------------------------------------------------------

library(nwtclimate) # climate database update (used by update_climate.R) + downloadFTS()
library(hydroclim)  # all hydro/climate calculation and plotting functions

# tidyhydat::download_hydat() # use when the HYDAT version needs updating

# 1. SETTINGS ------------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
report_date <- Sys.Date()

## 1.1 Folders and files -----

# Figures for this bulletin
save_path <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", report_date)

# nwtclimate workflow that updates the climate database (~10-15 min)
update_climate_script <- paste0(user, "NWT_Waters_Scripts/Workflows/update_climate.R")

# Merged climate file written by update_climate.R (= data_path + merged_data + ".rds"
# in update_climate.R). All clim_* functions read this file.
climate_file <- paste0(user, "R_Scripts/Packages/nwtclimate/data/ECCC_Climate_Data_Merged.rds")

## 1.2 What to run -----

run_climate_update     <- TRUE  # source update_climate.R (~10-15 min)
run_hydro_plots        <- TRUE  # hydrographs for all stations (~10-15 min)
run_lake_timeseries    <- TRUE  # GSL + GBL water level time series
run_station_map        <- TRUE  # leaflet map of the climate station network
run_monthly_boxplots   <- TRUE  # monthly rain / precip / temp boxplots
run_cumulative_precip  <- TRUE  # cumulative precipitation to date
run_fts_download       <- TRUE  # FTS360 station data (needs FTS360_EMAIL/PASSWORD in .Renviron)
run_examples           <- FALSE # one-off example plots and data exploration (section 6)

## 1.3 Dates and water-year windows (automatic - override here if needed) -----

this_year  <- lubridate::year(report_date)
this_month <- lubridate::month(report_date)
winter     <- this_month %in% c(10:12, 1:3)

# NOTE: fasstr (used by hydroclim) names a water year by the year it ENDS in,
# e.g. water year 2027 = 2026-10-01 to 2027-09-30.
current_water_year <- if (this_month >= 10) this_year + 1 else this_year

# Hydrographs: previous year + current year (was c(2025, 2026))
hydro_years <- c(this_year - 1, this_year)

# Monthly boxplots
#   Oct-Mar: water year, months Oct -> Mar, highlight the current water year
#   Apr-Sep: calendar year, months Apr -> Sep, highlight the current year
if (winter) {
  monthly_water_year  <- TRUE
  monthly_start_month <- 10
  monthly_end_month   <- 3
  monthly_select_year <- current_water_year
} else {
  monthly_water_year  <- FALSE
  monthly_start_month <- 4
  monthly_end_month   <- 9
  monthly_select_year <- this_year
}
monthly_end_year <- monthly_select_year - 1 # last year of the historic period

# Cumulative precipitation to date (main NWT / Slave / Liard plots)
#   Oct-Dec: Oct 1 -> today           (water_year = FALSE, start month 10)
#   Jan-Mar: water year to date       (water_year = TRUE,  start month 10)
#   Apr-Sep: Apr 1 -> today           (water_year = FALSE, start month 4)
if (this_month %in% 10:12) {
  cum_water_year  <- FALSE
  cum_start_month <- 10
} else if (this_month %in% 1:3) {
  cum_water_year  <- TRUE
  cum_start_month <- 10
} else {
  cum_water_year  <- FALSE
  cum_start_month <- 4
}
cum_select_year <- this_year
cum_end_year    <- this_year - 1

# FTS360 download starts at the beginning of the current water year (Oct 1)
fts_start_date <- as.Date(sprintf("%d-10-01", current_water_year - 1))

cat("Report date:", format(report_date),
    "| monthly boxplots:", if (monthly_water_year) "water year" else "calendar year", monthly_select_year,
    "| cumulative precip from month", cum_start_month, "\n")

## 1.4 Output folder -----
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
setwd(save_path) # hydro_plot_dayofyear() and downloadFTS() write to the working directory

# 2. UPDATE CLIMATE DATA (nwtclimate) -------------------------------------------

if (run_climate_update) {
  tryCatch(
    source(update_climate_script), # update -> filter -> stitch -> nt_merge
    error = function(e) stop(
      "Climate update failed: ", conditionMessage(e),
      "\nCheck data_path in ", update_climate_script,
      ", or set run_climate_update <- FALSE to use the existing climate file.",
      call. = FALSE)
  )
  setwd(save_path)

  # Safety check: the file the plots read should be the one just updated
  if (exists("data_path") && exists("merged_data")) {
    updated_file <- paste0(data_path, merged_data, ".rds")
    if (normalizePath(updated_file, winslash = "/", mustWork = FALSE) !=
        normalizePath(climate_file, winslash = "/", mustWork = FALSE)) {
      warning("update_climate.R wrote ", updated_file,
              " but this workflow reads ", climate_file,
              ". Update climate_file in section 1.1.", call. = FALSE)
    }
  }
}

# Tell hydroclim which climate file to use (read once, cached in memory)
hydroclim_set_climate_data(climate_file)

# 3. HYDRO PLOTS -----------------------------------------------------------------

## 3.1 Hydrometric sites (listed moving downstream) -----
# Name = station number, value = station name used in the file name.

hydro_sites <- c(
  # (4) Slave River
  "07KC001" = "PEACE RIVER AT PEACE POINT [AB]",                    # Level and Flow
  "07DA001" = "ATHABASCA RIVER BELOW FORT MCMURRAY [AB]",           # Level and Flow
  "07DD001" = "ATHABASCA RIVER NEAR OLD FORT [AB]",                 # Level only
  "07NB001" = "SLAVE RIVER AT FITZGERALD",                          # Level and Flow
  # (3) Hay River
  "07OB008" = "HAY RIVER NEAR ALBERTA_NWT BOUNDARY",                # Level and Flow
  "07OB001" = "HAY RIVER NEAR HAY RIVER",                           # Level and Flow
  "07OB002" = "GREAT SLAVE LAKE AT HAY RIVER",                      # Level only
  # (3) Taltson River
  "07QC002" = "TAZIN LAKE NEAR OUTLET",                             # Level only
  "07QC007" = "TAZIN RIVER NEAR THE MOUTH",                         # Level and Flow
  "07QD007" = "TALTSON RIVER BELOW HYDRO DAM",                      # Level and Flow
  # (4) Smaller rivers feeding into GSL (eventually into Mackenzie)
  "07RD001" = "LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE",         # Level and Flow
  "07SA002" = "SNARE RIVER BELOW GHOST RIVER",                      # Level and Flow
  "07SC004" = "HOARFROST RIVER NEAR THE MOUTH",                     # Level only
  "07TA001" = "LA MATRE RIVER BELOW OUTLET OF LAC LA MARTRE",       # Level and Flow
  # (5) Yellowknife area
  # Cameron River -> Prelude Lake -> Prosperous Lake -> YK River -> GSL
  "07SB010" = "CAMERON RIVER BELOW REID LAKE",                      # Level and Flow
  "07SB017" = "PRELUDE LAKE NEAR YELLOWKNIFE",                      # Level only
  "07SB014" = "PROSPEROUS LAKE NEAR MCKEEKAN BAY",                  # Level only
  "07SB002" = "YELLOWKNIFE RIVER AT OUTLET OF PROSPEROUS LAKE",     # Level only
  "07SB001" = "GREAT SLAVE LAKE AT YELLOWKNIFE BAY",                # Level and Flow
  # (3) Liard River
  "10EB001" = "SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS",           # Level and Flow
  "10ED001" = "LIARD RIVER AT FORT LIARD",                          # Level and Flow
  "10ED002" = "LIARD RIVER NEAR THE MOUTH",                         # Level and Flow
  # (5) Mackenzie tributaries in Dehcho
  "10GA001" = "ROOT RIVER NEAR THE MOUTH",                          # Level and Flow
  "10HA004" = "KEELE RIVER ABOVE TWITYA RIVER",                     # Level and Flow
  "10HB005" = "REDSTONE RIVER 63KM ABOVE THE MOUTH",                # Level and Flow
  "10KB001" = "CARCAJOU RIVER BELOW IMPERIAL RIVER",                # Level and Flow
  "10KC001" = "MOUNTAIN RIVER BELOW CAMBRIAN CREEK",                # Level and Flow
  # (4) Great Bear
  "10JA002" = "CAMSELL RIVER AT OUTLET OF CLUT LAKE",               # Level and Flow (tributary of GBL)
  "10JD002" = "WHITEFISH RIVER NEAR THE MOUTH",                     # Level and Flow
  "10JE002" = "GREAT BEAR LAKE AT HORNBY BAY",                      # Level only
  "10JC003" = "GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE",       # Level and Flow
  # (9) Mackenzie stem, Peel, Arctic Red and Delta
  "10FB006" = "MACKENZIE RIVER AT STRONG POINT",                    # Level and Flow
  "10GC001" = "MACKENZIE RIVER AT FORT SIMPSON",                    # Level and Flow
  "10KA001" = "MACKENZIE RIVER AT NORMAN WELLS",                    # Level and Flow
  "10LD001" = "MACKENZIE RIVER AT FORT GOOD HOPE",                  # Level only
  "10LA002" = "ARCTIC RED RIVER NEAR THE MOUTH",                    # Level and Flow
  "10LC014" = "MACKENZIE RIVER AT ARCTIC RED RIVER",                # Level and Flow
  "10MC002" = "PEEL RIVER ABOVE FORT MCPHERSON",                    # Level and Flow
  "10LC002" = "MACKENZIE RIVER (EAST CHANNEL) AT INUVIK",           # Level and Flow
  "10MC003" = "MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK",       # Level and Flow
  # (4) Other rivers not feeding into the Mackenzie
  "06KB003" = "DUBAWNT RIVER ABOVE DUBAWNT LAKE",                   # Level and Flow
  "10PA001" = "COPPERMINE RIVER BELOW DESTEFFANY LAKE",             # Level and Flow
  "10PA002" = "YAMBA RIVER BELOW DARING LAKE",                      # Level and Flow
  "10PB003" = "POINT LAKE NEAR THE OUTLET"                          # Level only
)

## 3.2 Post-Bennett Dam sites -----
# Stations downstream of the Peace River / Lake Athabasca / Slave system.
# Their statistics use 1972 onwards only (after_bennett = TRUE).
post_bennett <- c(
  "07KC001", # PEACE RIVER AT PEACE POINT [AB]
  "07NB001", # SLAVE RIVER AT FITZGERALD
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER
  "07SB001"  # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
)

## 3.3 Hydrographs (level + flow) for all sites -----
# Expect ~2 plots per station (fewer for level-only stations; extra full-record
# plots for post-Bennett sites). Errors for one station are printed and the
# loop continues.
#
# File names: "<ID>_<NAME>_Level.png" / "<ID>_<NAME>_Flow.png".
# Post-Bennett sites: "_Level" / "_Flow" is the post-Bennett version (as in the
# old workflow, where it overwrote the full-record plot); the full-record
# version is now kept too, as "_Level_FullRecord" / "_Flow_FullRecord".

if (run_hydro_plots) {
  for (i in names(hydro_sites)) {
    site_name <- paste0(i, "_", hydro_sites[[i]])

    for (param in c("Level", "Flow")) {
      tryCatch({
        is_post_bennett <- i %in% post_bennett

        # Full record (for post-Bennett sites saved with a _FullRecord suffix)
        hydro_plot_dayofyear(
          station_number = i,
          parameter = param,
          select_years = hydro_years,
          line_colours = c("dodgerblue", "blue4"),
          save = TRUE,
          file_name = paste0(site_name, "_", param,
                             if (is_post_bennett) "_FullRecord" else "")
        )

        # Post-Bennett Dam version (statistics from 1972 onwards)
        if (is_post_bennett) {
          hydro_plot_dayofyear(
            station_number = i,
            parameter = param,
            select_years = hydro_years,
            line_colours = c("dodgerblue", "blue4"),
            after_bennett = TRUE,
            save = TRUE,
            file_name = paste0(site_name, "_", param)
          )
        }
      }, error = function(e) {
        cat("ERROR [ Station:", site_name, "|", param, "] :", conditionMessage(e), "\n")
      })
    }
  }
}

## 3.4 Lake level time series: Great Slave Lake and Great Bear Lake -----
# Full daily record (HYDAT + provisional real-time) with the record-wide
# 25-75th and 10-90th percentile bands.

if (run_lake_timeseries) {
  tryCatch({
    print(GSL_Timeseries(save_path = save_path)) # 07SB001 since 1934 -> GSL_Timeseries_since1934_<date>.png
    print(GBL_Timeseries(save_path = save_path)) # 10JE002 since 1983 -> GBL_Timeseries_since1983_<date>.png
  }, error = function(e) cat("ERROR [ Lake time series ] :", conditionMessage(e), "\n"))
}

# 4. CLIMATE PLOTS --------------------------------------------------------------

## 4.1 Communities to plot -----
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

## 4.2 Weather network record map -----
# Interactive map of every station in the merged climate dataset, coloured by
# precipitation record length. Click a station for its record periods.

if (run_station_map) {
  Master <- readRDS(climate_file)

  # 1. Summarize precipitation record metrics AND extract coordinates per station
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

  # 2. Colour palette on record length (blue = long record, red = short)
  num_pal <- leaflet::colorNumeric(
    palette = "RdYlBu",
    domain  = stations_record_sf$n_years,
    reverse = TRUE
  )

  # 3. HTML popups
  popup_content <- paste0(
    "<b>Station: </b>", stations_record_sf$station_name, "<br/>",
    "<b>Group: </b>", stations_record_sf$merged_name, "<br/>",
    "<b>Record Period: </b>", stations_record_sf$record_periods, "<br/>",
    "<b>Total Years: </b>", stations_record_sf$n_years, "<br/>",
    "<b>Observation Days: </b>", stations_record_sf$obs_days
  )

  # 4. Leaflet map
  weather_station_map <- leaflet::leaflet(stations_record_sf) %>%
    leaflet::addProviderTiles(leaflet::providers$OpenStreetMap) %>%
    leaflet::addCircleMarkers(
      radius      = 7,
      stroke      = TRUE,
      color       = "black",
      weight      = 1,
      fillColor   = ~num_pal(n_years),
      fillOpacity = 0.8,
      label       = ~station_name,
      popup       = popup_content
    ) %>%
    leaflet::addLegend(
      pal      = num_pal,
      values   = ~n_years,
      title    = "Record Length (Years)",
      position = "bottomright"
    )

  print(weather_station_map) # shows in the RStudio Viewer

  # 5. Optional: save as a standalone HTML file
  # htmlwidgets::saveWidget(
  #   widget        = weather_station_map,
  #   file          = "ECCC_weather_network_records_map.html",
  #   selfcontained = TRUE
  # )
}

## 4.3 Monthly boxplots: rain, total precipitation, mean temperature -----
# Windows/years come from section 1.3 (Oct-Mar water year in winter,
# Apr-Sep calendar year in summer).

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
        clim_plot_monthly(
          site = i,
          parameter = mp$param,
          start_year = 1950,
          end_year = monthly_end_year,       # must be set for water_year = TRUE to work
          select_year = monthly_select_year, # year highlighted in the plot
          water_year_start = monthly_start_month,
          water_year_end = monthly_end_month,
          water_year = monthly_water_year,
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

## 4.4 Cumulative precipitation to date -----
# IMPORTANT: after the climate update to Sys.Date() (e.g. July 8), the last
# daily precipitation value is for the day before (July 7). The subtitle is
# built automatically to end yesterday.
#
# Cross-reference precip/temp values for AB and BC communities with:
# - AB-Gov-led source: https://acis.alberta.ca/acis/weather-data-viewer.jsp
# - BC-Gov-led source: https://services.pacificclimate.org/met-data-portal-pcds/app/

if (run_cumulative_precip) {

  # Common settings for all cumulative plots
  plot_cum <- function(site, title, file_label, max_missing_days = 10, y_max = NA,
                       water_year = cum_water_year, water_year_start = cum_start_month,
                       select_year = cum_select_year, save = TRUE) {
    tryCatch(
      print(clim_plot_to_date(
        site = site,
        parameter = "precip",
        select_year = select_year,
        water_year_start = water_year_start,
        end_year = cum_end_year,
        end_date = Sys.Date(),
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
    water_year = TRUE, water_year_start = 10, select_year = current_water_year,
    save = FALSE
  )

  ### Mackenzie River Basin (water year to date) -----
  # From Monthly_Bulletin_JS.R: AB/BC/YT/NWT communities in the MRB
  plot_cum(
    site = c("Fort Smith", "Hay River", "Yellowknife", "Fort Liard", "Fort Simpson",
             "Norman Wells", "Inuvik", "Fort Nelson", "Peace River", "Fort McMurray", "High Level"),
    title = "Cumulative precipitation for select communities in the Mackenzie River Basin",
    file_label = "Cumulative Precip for Mackenzie River Basin communities",
    max_missing_days = 14,
    water_year = TRUE, water_year_start = 10, select_year = current_water_year
  )
}

# 5. FTS STATION DATA (csv) ------------------------------------------------------
# FTS data can be downloaded 3 ways: the FTS 360 website, downloadFTS() in R,
# or the Oracle database connection in R.

if (run_fts_download) {
  tryCatch(
    nwtclimate::downloadFTS(
      start_date  = paste0(fts_start_date, "T05:00:00Z"),
      end_date    = paste0(Sys.Date(), "T07:00:00Z"),
      output_date = Sys.Date()
    ),
    error = function(e) cat("ERROR [ FTS download ] :", conditionMessage(e), "\n")
  )
}

# 6. EXAMPLES AND DATA EXPLORATION (optional) ------------------------------------
# Set run_examples <- TRUE in section 1.2, or run the lines you need by hand.

if (run_examples) {

  ## 6.1 Single hydrograph, custom years / window -----
  hydro_plot_dayofyear(
    station_number = "07KC005",
    parameter = "flow",
    after_bennett = FALSE,
    historic_max = 2024,
    select_years = hydro_years,
    # select_years = c(2007, 2011, 2015),
    # start_month = 10, start_day = 25, end_month = 11, end_day = 24,
    line_colours = c("dodgerblue", "blue4"),
    save = FALSE
  )
  # Interactive version: plotly::ggplotly(<plot>)

  ## 6.2 Several hydrographs (e.g. Liard River stations) -----
  stations_Liard <- c(
    "10AA001", # LIARD RIVER AT UPPER CROSSING
    "10BE001", # LIARD RIVER AT LOWER CROSSING
    "10ED001", # LIARD RIVER AT FORT LIARD
    "10EB001", # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
    "10EC004"  # SOUTH NAHANNI RIVER NEAR LIARD RIVER CONFLUENCE
  )
  for (station in stations_Liard) {
    for (param in c("level", "flow")) {
      tryCatch(
        print(hydro_plot_dayofyear(
          station_number = station,
          parameter = param,
          historic_max = 2024,
          select_years = c(2012, hydro_years),
          line_colours = c("grey40", "dodgerblue", "blue4"),
          save = FALSE,
          file_name = paste0(station, "_", param)
        )),
        error = function(e) message("Skipping station ", station, " (", param, "): ", conditionMessage(e))
      )
    }
  }

  ## 6.3 Monthly boxplot with fixed y-axis -----
  clim_plot_monthly(
    site = "Norman Wells",
    parameter = "precip",
    start_year = 1950,
    end_year = monthly_end_year,
    select_year = monthly_select_year,
    water_year_start = monthly_start_month,
    water_year_end = monthly_end_month,
    water_year = monthly_water_year,
    max_missing_days = 11,
    y_min = 0,
    y_max = 80,
    legend_position = c(0.1, 0.99),
    save = FALSE,
    file_name = "Norman Wells_y_axis_fix_total_precip"
  )

  ## 6.4 Daily climate time series, comparing sites -----
  clim_plot_timeseries(
    site = c("Hay River", "Yellowknife", "Fort Simpson", "Inuvik"),
    parameter = "temp",
    start_year = 2020,
    end_year = 2024,
    select_year = 2024,
    water_year_start = 10,
    zoom_x = c(as.Date("2024-06-01"), as.Date("2024-08-31")),
    zoom_y = c(-10, 35),
    save = FALSE,
    file_name = "HayRiver_vs_Yellowknife_vs_FortSimpson_Summer2020-2024",
    extension = "png",
    plot_width = 18,
    plot_height = 10,
    dpi = 600
  )

  ## 6.5 Climate data exploration -----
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

  # Daily precipitation for a few communities
  Inuvik       <- dplyr::filter(Master, merged_name == "Inuvik")       %>% dplyr::select(station_name, merged_name, date, total_precip)
  Ft_Simp      <- dplyr::filter(Master, merged_name == "Fort Simpson") %>% dplyr::select(station_name, merged_name, date, total_precip)
  Ft_Smith     <- dplyr::filter(Master, merged_name == "Fort Smith")   %>% dplyr::select(station_name, merged_name, date, total_precip)
  Yellowknife  <- dplyr::filter(Master, merged_name == "Yellowknife")  %>% dplyr::select(station_name, merged_name, date, total_precip)
  Ft_Liard     <- dplyr::filter(Master, merged_name == "Fort Liard")   %>% dplyr::select(station_name, merged_name, date, total_precip)
  Norman_Wells <- dplyr::filter(Master, merged_name == "Norman Wells") %>% dplyr::select(station_name, merged_name, date, total_precip)

  # Days of record per year for one community
  Master %>%
    dplyr::filter(merged_name == "Fort McPherson") %>%
    dplyr::group_by(year) %>%
    dplyr::summarise(days_recorded = sum(!is.na(total_precip)), .groups = "drop")
}

# 7. TOTAL RUN TIME ---------------------------------------------------------------
end_time <- Sys.time()
elapsed_secs <- round(as.numeric(end_time - start_time, units = "secs")) # round first so it never shows ":60"
cat(sprintf("Total run time for bulletin: %02d:%02d (MM:SS)\n",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60)))
cat("Figures saved in:", save_path, "\n")
