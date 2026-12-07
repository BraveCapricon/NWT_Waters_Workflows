# =============================================================================
# 3. BULLETIN - HYDRO PLOTS (hydroclim)
# =============================================================================
# Hydrographs (level + flow) for ~44 hydrometric stations and the Great Slave
# Lake / Great Bear Lake water level time series.
#
# Run order:  1_Bulletin_Update_Climate.R -> 2_Bulletin_Climate.R -> 3_Bulletin_Hydro.R
# (Run_1_2_3_Monthly_Bulletin.bat runs all three automatically and writes a log to logs/)
# (4_Daily_WL_Status.R - daily water level status email - uses the same
# station list, grouped by subbasin: update both when adding/removing gauges)
#
# Independent of the climate data: uses HYDAT + the ECCC real-time web
# service only, so it can be run on its own at any time.
# Years come from hydroclim::bulletin_settings(). Runtime ~10-15 min.
#
# Outputs: Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/Hydro Plots/
# =============================================================================

cat("Starting hydro plots...\n")
start_time <- Sys.time()
if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf, no plot windows

library(hydroclim)

# tidyhydat::download_hydat() # use when the HYDAT version needs updating

# 1. SETTINGS ------------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

# Folder for today's bulletin (same as 2_Bulletin_Climate.R), and the hydro
# plots subfolder inside it (the plot functions save to `save_path` or to the working directory)
bulletin_dir <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", Sys.Date())
save_path    <- file.path(bulletin_dir, "Hydro Plots")

# What to run
run_hydro_plots     <- TRUE
run_lake_timeseries <- TRUE
run_examples        <- FALSE # one-off example plots (section 4)

# Years for today (see ?bulletin_settings)
s <- hydroclim::bulletin_settings()
print(s)

dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
setwd(save_path) # hydro_plot_dayofyear() saves to the working directory

# 2. HYDROGRAPHS -----------------------------------------------------------------

## 2.1 Hydrometric sites (listed moving downstream) -----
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
  "07SB001" = "GREAT SLAVE LAKE AT YELLOWKNIFE BAY",                # Level only (no flow in HYDAT)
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

## 2.2 Post-Bennett Dam sites -----
# Downstream of the Peace River / Lake Athabasca / Slave system: statistics
# use 1972 onwards only (after_bennett = TRUE).
post_bennett <- c(
  "07KC001", # PEACE RIVER AT PEACE POINT [AB]
  "07NB001", # SLAVE RIVER AT FITZGERALD
  "07OB002", # GREAT SLAVE LAKE AT HAY RIVER
  "07SB001"  # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
)

## 2.3 Hydrographs (level + flow) for all sites -----
# File names: "<ID>_<NAME>_Level.png" / "<ID>_<NAME>_Flow.png".
# Post-Bennett sites: "_Level"/"_Flow" is the post-Bennett version and the
# full-record version is saved as "_Level_FullRecord"/"_Flow_FullRecord".
# Level-only stations print a SKIP line for Flow - that is expected.

if (run_hydro_plots) {
  for (i in names(hydro_sites)) {
    site_name <- paste0(i, "_", hydro_sites[[i]])

    for (param in c("Level", "Flow")) {
      tryCatch({
        is_post_bennett <- i %in% post_bennett

        # Full record (for post-Bennett sites saved with a _FullRecord suffix)
        hydroclim::hydro_plot_dayofyear(
          station_number = i,
          parameter = param,
          title = FALSE,
          select_years = s$hydro_years,
          historic_max = s$historic_max,
          line_colours = c("dodgerblue", "blue4"),
          save = TRUE,
          file_name = paste0(site_name, "_", param,
                             if (is_post_bennett) "_FullRecord" else "")
        )

        # Post-Bennett Dam version (statistics from 1972 onwards)
        if (is_post_bennett) {
          hydroclim::hydro_plot_dayofyear(
            station_number = i,
            parameter = param,
            title = FALSE,
            select_years = s$hydro_years,
            historic_max = s$historic_max,
            line_colours = c("dodgerblue", "blue4"),
            after_bennett = TRUE,
            save = TRUE,
            file_name = paste0(site_name, "_", param)
          )
        }
      }, error = function(e) {
        if (grepl("Invalid date format", conditionMessage(e))) {
          # The station has no data for this parameter (e.g. Flow at a level-only station)
          cat("SKIP  [ Station:", site_name, "|", param, "] : no", param, "data in HYDAT\n")
        } else {
          cat("ERROR [ Station:", site_name, "|", param, "] :", conditionMessage(e), "\n")
        }
      })
    }
  }
}

# 3. LAKE LEVEL TIME SERIES: Great Slave Lake and Great Bear Lake -----------------
# Full daily record (HYDAT + provisional real-time) with the record-wide
# 25-75th and 10-90th percentile bands.

if (run_lake_timeseries) {
  tryCatch(print(hydroclim::GSL_Timeseries(save_path = save_path)), # 07SB001 since 1934 -> GSL_Timeseries_since1934_<date>.png
           error = function(e) cat("ERROR [ GSL time series ] :", conditionMessage(e), "\n"))
  tryCatch(print(hydroclim::GBL_Timeseries(save_path = save_path)), # 10JE002 since 1983 -> GBL_Timeseries_since1983_<date>.png
           error = function(e) cat("ERROR [ GBL time series ] :", conditionMessage(e), "\n"))
}

# 4. EXAMPLES (optional) ------------------------------------------------------------
# Set run_examples <- TRUE above, or run the lines you need by hand.

if (run_examples) {

  ## 4.1 Single hydrograph, custom years / window, not saved -----
  print(hydroclim::hydro_plot_dayofyear(
    station_number = "07KC005",
    parameter = "flow",
    title = FALSE,
    select_years = s$hydro_years,
    # select_years = c(2007, 2011, 2015),
    # start_month = 10, start_day = 25, end_month = 11, end_day = 24,
    line_colours = c("dodgerblue", "blue4"),
    save = FALSE
  ))
  # Interactive version: plotly::ggplotly(<plot>)

  ## 4.2 Several hydrographs (e.g. Liard River stations) -----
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
        print(hydroclim::hydro_plot_dayofyear(
          station_number = station,
          parameter = param,
          title = FALSE,
          select_years = c(2012, s$hydro_years),
          line_colours = c("grey40", "dodgerblue", "blue4"),
          save = FALSE
        )),
        error = function(e) message("Skipping station ", station, " (", param, "): ", conditionMessage(e))
      )
    }
  }
}

# 5. RUN TIME ------------------------------------------------------------------------
elapsed_secs <- round(as.numeric(Sys.time() - start_time, units = "secs"))
cat(sprintf("Hydro plots done in %02d:%02d (MM:SS). Figures saved in: %s\n",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60), save_path))
