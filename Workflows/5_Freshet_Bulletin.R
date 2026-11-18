# =============================================================================
# 5. FRESHET / SPRING BREAK-UP BULLETIN (freshet)
# =============================================================================
# Builds the NWT Water Monitoring Bulletin for spring break-up as a Word draft:
#   title + current status, water level summary table, one section per river
#   basin (status notes, station map, hydrographs, WSC gauge photos), air
#   temperature plots + ECCC 7-day forecast screenshots, Factors to Watch
#   (template wording), Appendix A (river ice imagery - add by hand) and
#   Appendix B (5-minute + 20-year historic level plots).
#
# Run during break-up (roughly April-June), as often as bulletins go out:
#   Run_1_5_Freshet_Bulletin.bat updates the climate data (1_Bulletin_Update_Climate.R)
#   and then runs this script, or run this file on its own in RStudio.
#
# What to edit each bulletin (section 1):
#   - active_regions     : which basins are in the bulletin (follows break-up north)
#   - status_notes       : optional current-status bullets (else fill in Word)
#   - exclude_stations   : gauges to leave out (seasonal / broken)
#
# Outputs: Documents/NT_Hydrology/Figures/Breakup/<year>/<date>/
#   Spring_Break_Up_Report_<date>_<time>.docx  - the bulletin draft
#   <station>_<date>.png                        - Appendix B plots
#   Station_Status_<date>_<time>.docx           - station status table (optional)
#
# Needs: WSC_USERNAME / WSC_PASSWORD in .Renviron for gauge photos
#        (usethis::edit_r_environ()); PhantomJS for the forecast screenshots
#        (webshot::install_phantomjs()). Without them those parts are skipped.
# =============================================================================

cat("Starting freshet bulletin...\n")
start_time <- Sys.time()
if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf

library(freshet) # also loads hydroclim and nwtclimate

# tidyhydat::download_hydat() # use when the HYDAT version needs updating

# 1. SETTINGS (edit for each bulletin) ------------------------------------------

## 1.1 Which basins are in this bulletin -----
# Any of: "Slave River and Great Slave Lake", "Hay River", "Liard River",
#         "Mackenzie River", "Beaufort Delta", "Peel River"
active_regions <- c(
  # "Slave River and Great Slave Lake",
  # "Hay River",
  # "Liard River",
  # "Mackenzie River",
  "Beaufort Delta",
  "Peel River"
)

# Gauges to leave out this time (seasonal gauges not installed yet, broken, ...)
exclude_stations <- c(
  "10MC022", # **Seasonal** Peel River at Frog Creek
  "10MA001"  # Peel River above Canyon Creek
)

## 1.2 Current status bullets (optional) -----
# Name "Overall" = status at the top; basin names = status in each basin
# section. Leave empty (list()) to fill the Current Status headings in Word.
status_notes <- list(
  # "Overall"        = c("Break-up is under way in the Beaufort Delta."),
  # "Beaufort Delta" = c("Ice moving past Inuvik on May 20.", "Levels at Aklavik rising.")
)

## 1.3 Dates -----
season_year <- lubridate::year(Sys.Date())

# Air temperature plots run from this date to today
climate_start_month <- 03
climate_start_day   <- 01
climate_hist_years  <- 1991:(season_year - 1) # normal band in the temperature plots

# Appendix B plots (5-minute + historic levels): window start / end
plot_start_month <- "04"
plot_start_day   <- "01"
plot_end_month   <- NULL # NULL = one week after today
plot_end_day     <- NULL
double_level_n_years <- 20

# WSC gauge photos: how many days back
photo_days_back <- 2

# "Change since last report" column: time of the previous bulletin.
# NA = read it from last_report.txt (written after each successful run).
last_report_manual <- NA # e.g. "2027-05-10 14:00:00"

## 1.4 Per-station y-axis limits for the Appendix B plots (optional) -----
# Leave a station out to use automatic limits (whole range of the data, so
# nothing is cut off). y_min/y_max = historic (lower) panel, hr_y_min/hr_y_max
# = 5-minute (upper) panel; show_max_line = dashed line at the historic max.
plot_settings <- data.frame(
  station       = c("07OB008", "07OB001"),
  y_min         = NA_real_,
  y_max         = NA_real_,
  hr_y_min      = c(284, NA),
  hr_y_max      = c(288, NA),
  show_max_line = c(TRUE, TRUE)
)
# Limits used during the 2026 season (hard-coded in the old Double_Level_Plot),
# copy rows above if useful:
#   07OB003 hr 3-4 | 07OC001 hr 0-2 | 07OB004 hr 3-6 | 07KC001 hr 2.5-14
#   07SB001 hr 156.1-156.5 | 07OB002 hr 156-157 | 10LC014 hr 2.5-12.5
#   10MC003 hr 9.5-16 | 10LC019 hr 10-15 | 10LA002 hr 0-11 | 10ED001 hr 2-6
#   10ED002 hr 2-7 | 10GC001 hr 2-8 | 10KA001 hr 2-8

## 1.5 Extras -----
make_station_status_table <- TRUE  # station status table (update statuses with 6_Station_Status.R)
station_status_csv <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/NWT_Waters_Scripts/Workflows/data/station_status.csv") # shared with 6_Station_Status.R

email_draft <- TRUE                  # email the draft .docx (through Outlook) when done
email_to    <- c("jad_saade@gov.nt.ca")
max_attach_mb <- 15                  # larger drafts: email the file path only

run_examples <- FALSE                # ad-hoc plots (section 5)

# 2. REGIONS: stations, climate sites, forecast pages ------------------------------
# Stations come from the freshet station lists (?station_lists).

regions <- list(
  "Slave River and Great Slave Lake" = list(
    stations = Slave_River_GSL_List,
    climate  = c("Fort Smith"),
    weather  = c("Fort Smith" = "https://weather.gc.ca/en/location/index.html?coords=60.009,-111.883")
  ),
  "Hay River" = list(
    stations = Hay_River_List,
    climate  = c("High Level", "Hay River"),
    weather  = c("High Level" = "https://weather.gc.ca/en/location/index.html?coords=58.516,-117.138",
                 "Hay River"  = "https://weather.gc.ca/en/location/index.html?coords=60.815,-115.783")
  ),
  "Liard River" = list(
    stations = Liard_River_List,
    climate  = c("Fort Nelson", "Fort Liard"),
    weather  = c("Fort Nelson" = "https://weather.gc.ca/en/location/index.html?coords=58.806,-122.697",
                 "Fort Liard"  = "https://weather.gc.ca/en/location/index.html?coords=60.235,-123.472")
  ),
  "Mackenzie River" = list(
    stations = Mackenzie_River_List,
    climate  = c("Fort Simpson", "Norman Wells"),
    weather  = c("Fort Simpson" = "https://weather.gc.ca/en/location/index.html?coords=61.863,-121.35",
                 "Norman Wells" = "https://weather.gc.ca/en/location/index.html?coords=65.282,-126.831")
  ),
  "Beaufort Delta" = list(
    stations = Beaufort_Delta_List,
    climate  = c("Inuvik", "Aklavik"),
    weather  = c("Inuvik"  = "https://weather.gc.ca/en/location/index.html?coords=68.360,-133.725",
                 "Aklavik" = "https://weather.gc.ca/en/location/index.html?coords=68.222,-135.009")
  ),
  "Peel River" = list(
    stations = Peel_River_list,
    climate  = c("Fort McPherson"),
    weather  = c("Fort McPherson" = "https://weather.gc.ca/en/location/index.html?coords=67.440,-134.861")
  )
)

bad <- setdiff(active_regions, names(regions))
if (length(bad)) stop("Unknown region(s) in active_regions: ", paste(bad, collapse = ", "))

Hydrometric_List <- setdiff(unique(unlist(lapply(regions[active_regions], `[[`, "stations"), use.names = FALSE)),
                            exclude_stations)
Climate_List <- unique(unlist(lapply(regions[active_regions], `[[`, "climate"), use.names = FALSE))
Weather_URLs <- unlist(unname(lapply(regions[active_regions], `[[`, "weather")))
Weather_URLs <- Weather_URLs[!duplicated(names(Weather_URLs))]

# 3. PATHS AND OPTIONS --------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

breakup_root <- paste0(user, "NT_Hydrology/Figures/Breakup/")
save_path    <- paste0(breakup_root, season_year, "/", Sys.Date())
dir.create(save_path, recursive = TRUE, showWarnings = FALSE)

stamp       <- format(lubridate::with_tz(Sys.time(), "America/Edmonton"), "%Y-%m-%d_%H%M")
output_path <- file.path(save_path, paste0("Spring_Break_Up_Report_", stamp, ".docx"))
last_report_file <- paste0(breakup_root, "last_report.txt")

options(
  freshet.save_path        = save_path,                                                  # plot PNGs
  freshet.climate_data_dir = paste0(user, "NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw"), # merged climate data
  freshet.image_dir        = file.path(save_path, "wsc_images")                          # gauge photos
)

if (is.na(last_report_manual)) {
  last_report <- if (file.exists(last_report_file)) readLines(last_report_file, n = 1, warn = FALSE) else Sys.time() - 3 * 24 * 3600
} else {
  last_report <- last_report_manual
}

cat("Regions :", paste(active_regions, collapse = ", "), "\n")
cat("Stations:", paste(Hydrometric_List, collapse = ", "), "\n")
cat("Climate :", paste(Climate_List, collapse = ", "), "\n")
cat("Change since last report is relative to:", format(as.POSIXct(last_report)), "\n")
if (!nzchar(Sys.getenv("WSC_USERNAME"))) cat("Note: WSC_USERNAME not set - gauge photos will be skipped.\n")
if (length(Weather_URLs) && !webshot::is_phantomjs_installed()) cat("Note: PhantomJS not installed - forecast screenshots will be skipped.\n")

# 4. BUILD THE BULLETIN ------------------------------------------------------------------

## 4.1 Station status table (separate Word file, not in the bulletin) -----
if (make_station_status_table) {
  tryCatch(
    freshet::generate_station_table(
      stations    = freshet::read_station_status(station_status_csv),
      output_file = file.path(save_path, paste0("Station_Status_", stamp, ".docx"))
    ),
    error = function(e) cat("ERROR [ station status table ] :", conditionMessage(e), "\n"))
}

## 4.2 Bulletin -----
report_ok <- tryCatch({
  freshet::generate_spring_breakup_report(
    Hydrometric_List     = Hydrometric_List,
    output_path          = output_path,
    Climate_List         = Climate_List,
    climate_start_month  = climate_start_month,
    climate_start_day    = climate_start_day,
    climate_hist_years   = climate_hist_years,
    plot_start_month     = plot_start_month,
    plot_start_day       = plot_start_day,
    plot_end_month       = plot_end_month,
    plot_end_day         = plot_end_day,
    double_level_n_years = double_level_n_years,
    plot_settings        = plot_settings,
    Weather_URLs         = Weather_URLs,
    days_back            = photo_days_back,
    last_report          = last_report,
    status_notes         = status_notes
  )
  TRUE
}, error = function(e) {
  cat("ERROR [ bulletin ] :", conditionMessage(e), "\n")
  FALSE
})

if (report_ok) {
  writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), last_report_file)

  ## 4.3 Email the draft -----
  if (email_draft) {
    size_mb <- file.size(output_path) / 1024^2
    tryCatch(
      freshet::send_outlook_email(
        to = email_to,
        subject = paste0("DRAFT Break-up Bulletin - ", paste(active_regions, collapse = ", "), " - ",
                         format(Sys.Date(), "%b %d, %Y")),
        html_body = paste0(
          "<p>The break-up bulletin draft is ready (", round(size_mb, 1), " MB):<br>",
          "<code>", normalizePath(output_path), "</code></p>",
          "<p>Regions: ", paste(active_regions, collapse = ", "), "<br>",
          "Stations: ", paste(Hydrometric_List, collapse = ", "), "</p>",
          "<p>To do in Word: fill in the Current Status sections, add Appendix A ",
          "(river ice imagery), update the table of contents (right-click &gt; Update Field).</p>"),
        attachments = if (size_mb <= max_attach_mb) output_path else NULL
      ),
      error = function(e) cat("ERROR [ email ] :", conditionMessage(e), "\n"))
  }
}

# 5. AD-HOC PLOTS (optional) -------------------------------------------------------------
# Set run_examples <- TRUE, or run the lines you need by hand. PNGs go to save_path.

if (run_examples) {

  ## 5.1 Hydrograph for any station / years / window (interactive with plotly) -----
  p <- hydroclim::hydro_plot_dayofyear(station_number = "10MC003", parameter = "level", title = FALSE,
                            select_years = c(season_year - 1, season_year), historic_max = season_year - 2,
                            start_month = 5, start_day = 1, end_month = 7, end_day = 1,
                            line_colours = c("dodgerblue", "blue4"), save = FALSE)
  print(p) # plotly::ggplotly(p)

  ## 5.2 Real-time 5-minute levels for the last week (auto 2 m y-range) -----
  print(freshet::Levels.HighRes2(station_number = "07OB001", start_date = Sys.Date() - 7))

  ## 5.3 One Appendix B plot with custom limits / years -----
  print(freshet::Double_Level_Plot(station_number = "10MC003", select_years = c(2013, 2021, season_year - 1, season_year),
                          start_month = "04", start_day = "15", end_month = "06", end_day = "15",
                          legend_position = "right", hr_y_min = 9.5, hr_y_max = 16))

  ## 5.4 Air temperature for one community -----
  print(freshet::Temps(site = "Fort McPherson", variable = "mean", start_month = 4, start_day = 1,
              end_month = lubridate::month(Sys.Date()), end_day = lubridate::day(Sys.Date()),
              ymin = -30, ymax = 30))

  ## 5.5 Cumulative degree days of freezing / thawing -----
  print(freshet::clim_plot_cddf(site = "Hay River", select_year = season_year, start_year = 1951, end_year = season_year))

  ## 5.6 Water level status table for any stations -----
  print(freshet::WL_change_table(c("10LC002", "10MC003"), Last_Report = Sys.time() - 24 * 3600))
}

# 6. RUN TIME ------------------------------------------------------------------------------
elapsed_secs <- round(as.numeric(Sys.time() - start_time, units = "secs"))
cat(sprintf("Freshet bulletin %s in %02d:%02d (MM:SS). Files saved in: %s\n",
            if (report_ok) "done" else "FAILED",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60), save_path))
if (!report_ok && !interactive()) quit(status = 1)
