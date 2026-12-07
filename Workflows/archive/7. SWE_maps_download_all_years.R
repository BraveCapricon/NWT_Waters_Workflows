# MTS Snow Maps - ERA5-Land SWE % of normal, Mackenzie River Basin
#
# using the snow.nwt package instead of functions written inside the scripts:
#     1. Downloads daily-max ERA5-Land SWE, one file per WATER YEAR (Oct 1 - Sep 30)
#        (snow.nwt::get_era5_swe_dates)
#          - past water years: downloaded once, then kept (they never change)
#          - current water year: Oct 1 to the latest day ERA5-Land has; replaced
#            every run (yesterday's file is deleted first, so disk use stays flat)
#     2. Cuts the chosen date window out of each water-year file, takes the
#        per-grid-point maximum, and saves one wide CSV: lon, lat, Snow_<year>
#        (snow.nwt::era5_max_table with date_start / date_end)
#        -> changing the window (e.g. Nov 20 -> Nov 21) needs NO new download
#     3. Maps % of normal = SWE current year / mean SWE normal period x 100,
#        clipped to the Mackenzie River Basin, saved as .html + hi-res .png
#        (snow.nwt::map_swe_wateryear / map_swe_calendaryear)
#
# FOLDERS  (Workflows/data/)
#   snow nc files/past years/    swe_wy_<1994-95>.nc ...  kept
#   snow nc files/current year/  swe_wy_<2026-27>_to_<date>.nc  replaced every run
#   swe maps/<window>/           per-point max CSV, deleted by Run_SWE_Maps.bat before each run
# MAPS  Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/SWE Maps/
#                                 .png, .html, _pernorm.csv, .tif (kept)
#
# OUTLINE  (in RStudio: Ctrl+Shift+O shows these sections)
#   0. Setup ............. packages, folders
#   1. User settings ..... pick the window, years, toggles  <- EDIT
#   2. Download .nc files  missing past water years (slow, first time only) + current water year
#   3. Per-point max table cut each year's window -> wide CSV
#   4. % of normal map ... .html, .png, _pernorm.csv
#   5. Email ............. .png + .html through Outlook (subject: Mackenzie River Basin SWE maps status)
#
# TO RUN A NEW WINDOW: add an entry to `windows` (section 1b) and set `run`.
# SNAPSHOT OF THE LATEST DAY: run <- "latest" (SWE on the most recent ERA5-Land
#                     day vs the same day in the normal-period years)
# DEFAULT:            run <- "to_date" (Oct 1 to the latest ERA5-Land day, Sys.Date() - 6)
# FROM A .BAT FILE:   Run_SWE_Maps.bat [to_date | latest | oct_apr | oct_nov | spring] [auto]
#                     (a window name given there overrides `run`)
#
# ONE-TIME REQUIREMENTS
#   - snow.nwt:  remotes::install_local("C:/Users/<you>/Documents/R_Scripts/Packages/snow")
#   - KrigR (downloads only): see snow.nwt README
#   - CDS e-mail + API key in Documents/.Renviron:  CDS_API_USER=...  CDS_API_KEY=...
#   - webshot2 + Chrome for the .png

# 0. SETUP ---------------------------------------------------------------------

library(snow.nwt)

if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf, no plot windows
start_time <- Sys.time()

user     <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
data_dir <- paste0(user, "NWT_Waters_Scripts/Workflows/data/")
nc_past  <- paste0(data_dir, "snow nc files/past years/")    # one .nc per finished water year (kept)
nc_cur   <- paste0(data_dir, "snow nc files/current year/")  # current water year so far (replaced each run)
out_root <- paste0(data_dir, "swe maps/")                    # per-point max table (.csv), one subfolder per window
# Maps (.png, .html, _pernorm.csv, .tif) go in today's monthly bulletin folder
bulletin_dir <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", Sys.Date(), "/")
swe_map_dir  <- paste0(bulletin_dir, "SWE Maps/")

# 1. USER SETTINGS -------------------------------------------------------------

## 1a. Years ----
first_year    <- 1995      # first year in the table (and earliest possible normal year)
current_year  <- "auto"    # year being mapped. "auto" = the latest year whose window has
                           # started (it may still be in progress). Or a number, e.g. 2026.
                           # Water-year windows use the END year: 2026 = winter 2025-26.
normal_start  <- 1995      # normal (average) period
normal_end    <- 2025
era5_lag_days <- 6         # ERA5-Land is ~5 days behind real time: download up to today minus this
last_day      <- Sys.Date() - era5_lag_days   # latest ERA5-Land day (used by the `latest` window below)

## 1b. Date windows ----
# water_year = TRUE  -> window crosses Jan 1 (start date is in the previous year)
# water_year = FALSE -> window is inside one calendar year
# A window must fit inside one water year (Oct 1 - Sep 30). Change start_md / end_md
# freely (e.g. "11-20" -> "11-21"): the dates are cut from the water-year files,
# so no new download is needed.
snap_md <- format(last_day, "%m-%d")
if (snap_md == "02-29") snap_md <- "02-28"   # Feb 29 doesn't exist in most years
snap_day <- as.Date(paste0("2001-", snap_md))  # only for the label / file name
# Oct 1 to last_day crosses Jan 1 once last_day is in Jan-Sep -> water-year window
to_date_wy <- as.integer(format(last_day, "%m")) < 10

windows <- list(
  # Snapshot of the latest day: SWE on last_day vs mean SWE on the SAME calendar
  # day in each normal-period year (e.g. Nov 20, 2026 vs Nov 20, 1995-2025).
  # The date moves forward on its own each run.
  latest  = list(water_year = FALSE, start_md = snap_md, end_md = snap_md,
                 window = paste0("Snapshot_", format(snap_day, "%b%d")),
                 map_label = format(snap_day, "%b %d"), snapshot = TRUE),

  # Oct 1 to the latest ERA5-Land day (Sys.Date() - era5_lag_days). The end
  # date moves forward on its own each run (e.g. Oct1_Nov21, then Oct1_Nov22).
  to_date = list(water_year = to_date_wy, start_md = "10-01", end_md = snap_md,
                 window = paste0("Oct1_", format(snap_day, "%b%d")),
                 map_label = paste0("Oct 1-", format(snap_day, "%b %d"))),

  oct_apr = list(water_year = TRUE,  start_md = "10-01", end_md = "04-01",
                 window = "Oct1_Apr1",  map_label = "Oct 1-Apr 1"),

  oct_nov = list(water_year = FALSE, start_md = "10-01", end_md = "11-20",
                 window = "Oct1_Nov20", map_label = "Oct 1-Nov 20"),

  # Spring max in ONE window (Feb 1 - May 31). Replaces the old section 5 that
  # merged a separate Feb max into the Mar-May max.
  spring  = list(water_year = FALSE, start_md = "02-01", end_md = "05-31",
                 window = "Feb1_May31", map_label = "Feb 1-May 31")
)

# Output folder per window (e.g. data/swe maps/Oct1_Nov20/)
for (k in names(windows)) windows[[k]]$out_dir <- paste0(out_root, windows[[k]]$window, "/")

run <- "to_date"   # <- which window to run ("to_date" = Oct 1 to the latest ERA5-Land day,
                   #    "latest" = snapshot of the most recent day)

# Run from the .bat file with a window name (e.g. Run_SWE_Maps.bat spring): use that one
cli_run <- commandArgs(trailingOnly = TRUE)
if (length(cli_run)) run <- cli_run[1]
if (!run %in% names(windows)) stop("Unknown window '", run, "'. Use one of: ", paste(names(windows), collapse = ", "))
cat("Window:", run, "\n")
w   <- windows[[run]]

## 1c. Spatial extent / grid (degrees) ----
lat_min  <- 51
lat_max  <- 80
long_min <- -140
long_max <- -105
interval <- 0.1   # 0.1 deg grid (~11 km x 11 km at the equator)

## 1d. What to (re)run ----
download_missing   <- TRUE   # download past water years with no .nc file yet
redownload_current <- FALSE  # TRUE = download the current water year again even if today's file is there
rebuild_table      <- TRUE   # FALSE = re-use the CSV from a previous run (skips section 3)

## 1e. Map options ----
min_normal_m  <- if (w$water_year) 0 else 0.005  # drop cells with normal SWE < this (m); early-season normals near 0 give silly %
show_basemap  <- TRUE
basin_outline <- TRUE
add_legend    <- TRUE
add_scalebar  <- TRUE
bounds        <- c(-150, 49, -98, 70)  # fixed view (lng1, lat1, lng2, lat2) - keep the same so CorelDRAW labels line up

## 1f. PNG size / extra outputs ----
img_width     <- 1000   # final px = width x zoom by height x zoom (3000 x 2490)
img_height    <- 830
img_zoom      <- 3
webshot_delay <- 15     # seconds to let basemap tiles load before the snapshot
save_png      <- TRUE
save_csv      <- TRUE   # lon, lat, SWE, normal, % of normal, bin
save_tif      <- FALSE  # GeoTIFF of % of normal (ArcGIS/QGIS)

## 1g. Email (through Outlook on this computer) ----
send_email    <- TRUE
email_to      <- c("jad_saade@gov.nt.ca")  # add more, e.g. "nwtwaters@gov.nt.ca"
email_cc      <- NULL
email_subject <- "Mackenzie River Basin SWE maps status"
max_attach_mb <- 15     # if the .png + .html are bigger than this, only the .png is attached

## 1h. Derived (no need to edit) ----
last_full_wy <- snow.nwt::water_year(last_day + 1) - 1            # latest water year that is complete
cur_wy       <- last_full_wy + 1                                  # water year in progress

# Window start / end dates for map year(s) y
win_start <- function(y) as.Date(sprintf("%d-%s", if (w$water_year) y - 1 else y, w$start_md))
win_end   <- function(y) as.Date(sprintf("%d-%s", y, w$end_md))

if (identical(current_year, "auto")) {
  cand <- first_year:(as.integer(format(last_day, "%Y")) + 1)
  current_year <- max(cand[win_start(cand) <= last_day])
}
years <- first_year:current_year
cat("Mapping year:", current_year, "  ERA5-Land data up to:", format(last_day), "\n")

# Which water-year file each map year is cut from
yr_tab <- data.frame(year = years, start = win_start(years), end = win_end(years))

# Current window not finished yet: end EVERY year on the same day (e.g. Oct 1 - Nov 19
# for all years), so the current year is compared with the normal to the same date
in_progress <- win_end(current_year) > last_day
if (in_progress) {
  cut_md  <- format(last_day, "%m-%d")
  if (cut_md == "02-29") cut_md <- "02-28"
  yr_off  <- as.integer(format(last_day, "%Y")) - current_year    # 0, or -1 for a water-year window
  yr_tab$end <- pmin(yr_tab$end, as.Date(sprintf("%d-%s", years + yr_off, cut_md)))
}
yr_tab$wy  <- snow.nwt::water_year(yr_tab$start)
if (any(snow.nwt::water_year(win_end(years)) != yr_tab$wy)) {
  stop("Window ", w$start_md, " to ", w$end_md, " crosses Oct 1, so it does not fit in one water year.")
}
cur_file   <- paste0(nc_cur, "swe_wy_", snow.nwt::water_year_label(cur_wy), "_to_", format(last_day), ".nc")
yr_tab$file <- ifelse(yr_tab$wy <= last_full_wy,
                      paste0(nc_past, "swe_wy_", snow.nwt::water_year_label(yr_tab$wy), ".nc"),
                      cur_file)

# The map title says how far the data go when the current window is not finished yet
map_label <- w$map_label
if (in_progress) map_label <- paste0(w$map_label, " (to ", format(last_day, "%b %d"), ", all years)")

csv_path <- paste0(w$out_dir, w$window, "_combined_max_snow.csv")
map_dir  <- swe_map_dir   # Monthly_Bulletins/<today>/SWE Maps/ (file names include the window)
extent   <- c(long_min, long_max, lat_min, lat_max)

# Shortcut (not a package function): the water-year or calendar-year version of
# the snow.nwt map function, so section 4 works for any window
map_swe <- if (w$water_year) snow.nwt::map_swe_wateryear else snow.nwt::map_swe_calendaryear

dir.create(nc_past,   recursive = TRUE, showWarnings = FALSE)
dir.create(nc_cur,    recursive = TRUE, showWarnings = FALSE)
dir.create(w$out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(map_dir,   recursive = TRUE, showWarnings = FALSE)


# 2. DOWNLOAD .nc FILES --------------------------------------------------------
## 2a. Past water years (Oct 1 - Sep 30): downloaded once, then kept ----
# Slow the first time (one file per year); after that only a new year is added
# each October. A failed year is reported and skipped: rerun to retry it.

past_wy <- sort(unique(yr_tab$wy[yr_tab$wy <= last_full_wy]))
missing <- past_wy[!file.exists(paste0(nc_past, "swe_wy_", snow.nwt::water_year_label(past_wy), ".nc"))]

if (download_missing && length(missing)) {
  cat("Downloading past water years:", snow.nwt::water_year_label(missing), "\n")
  for (wy in missing) {
    snow.nwt::get_era5_swe_dates(date_start = sprintf("%d-10-01", wy - 1),
                                 date_end   = sprintf("%d-09-30", wy),
                                 file_name  = paste0("swe_wy_", snow.nwt::water_year_label(wy)),
                                 dir        = nc_past,
                                 extent     = extent)
  }
} else {
  cat("Past water years: all", length(past_wy), "on disk - nothing to download.\n")
}

## 2b. Current water year: Oct 1 to last_day, replaced every run ----
# Older current-year files (yesterday's) are deleted first so they don't pile up.

if (any(yr_tab$file == cur_file)) {
  old_cur <- list.files(nc_cur, full.names = TRUE)
  old_cur <- old_cur[basename(old_cur) != basename(cur_file)]
  if (length(old_cur)) {
    cat("Deleting old current-year file(s):", basename(old_cur), "\n")
    unlink(old_cur, recursive = TRUE)
  }
  if (!file.exists(cur_file) || redownload_current) {
    got <- snow.nwt::get_era5_swe_dates(date_start = sprintf("%d-10-01", cur_wy - 1),
                                        date_end   = last_day,
                                        file_name  = sub("[.]nc$", "", basename(cur_file)),
                                        dir        = nc_cur,
                                        extent     = extent,
                                        overwrite  = redownload_current)
    if (is.na(got)) stop("Current water year download failed (see messages above). ",
                         "If ERA5-Land does not have ", format(last_day), " yet, raise era5_lag_days.")
  } else {
    cat("Current water year already downloaded today:", basename(cur_file), "\n")
  }
}

# 3. PER-POINT MAX TABLE -> WIDE CSV -------------------------------------------
# One Snow_<year> column per year (year = END year of the window). Each year's
# window is cut out of its water-year file (date_start / date_end).

print(transform(yr_tab, file = basename(file)), row.names = FALSE)

if (rebuild_table) {
  swe <- snow.nwt::era5_max_table(files      = yr_tab$file,
                                  years      = yr_tab$year,
                                  file       = csv_path,
                                  lat_min    = lat_min,  lat_max  = lat_max,
                                  long_min   = long_min, long_max = long_max,
                                  interval   = interval,
                                  date_start = yr_tab$start,
                                  date_end   = yr_tab$end)
  cat("Saved", csv_path, "\n")
} else {
  if (!file.exists(csv_path)) stop("CSV not found: ", csv_path, "\nSet rebuild_table <- TRUE.")
  swe <- utils::read.csv(csv_path)
}

# Quick check: domain-wide mean of the per-point max, by year
yr_cols <- grep("^Snow_\\d{4}$", names(swe), value = TRUE) # the word snow folowed by a 4-digit number (like a year)
print(round(colMeans(swe[, yr_cols], na.rm = TRUE), 4))

# 4. % OF NORMAL MAP -----------------------------------------------------------
# Saves to Monthly_Bulletins/<today>/SWE Maps/:  map_MRB_<window>_<year>.html / .png / _pernorm.csv

map <- map_swe(data          = swe,           # = snow.nwt::map_swe_wateryear / _calendaryear (see 1h)
               current_year  = current_year,
               normal_start  = normal_start,
               normal_end    = normal_end,
               map_label     = map_label,
               min_normal_m  = min_normal_m,
               window        = w$window,
               show_basemap  = show_basemap,
               basin_outline = basin_outline,
               add_legend    = add_legend,
               add_scalebar  = add_scalebar,
               bounds        = bounds,
               out_dir       = map_dir,
               save_png      = save_png,
               save_csv      = save_csv,
               save_tif      = save_tif,
               img_width     = img_width,
               img_height    = img_height,
               img_zoom      = img_zoom,
               webshot_delay = webshot_delay)

if (interactive()) map   # preview in the RStudio Viewer (skipped when run from the .bat file)

## 4a. Optional: just the % of normal table (no map) ----
# pct <- snow.nwt::swe_percent_normal(swe, current_year, normal_start, normal_end, min_normal_m)
# table(pct$Bin)


# 5. EMAIL THE MAPS ------------------------------------------------------------
# Sends the .png and .html made in section 4 through Outlook (Outlook must be
# installed and the user logged in). Uses freshet::send_outlook_email().

map_tag  <- paste0("map_MRB_", w$window, "_",
                   if (w$water_year) snow.nwt::water_year_label(current_year) else current_year)
png_file  <- file.path(map_dir, paste0(map_tag, ".png"))
html_file <- file.path(map_dir, paste0(map_tag, ".html"))
map_files <- c(png_file, html_file)[file.exists(c(png_file, html_file))]

if (send_email) {
  tryCatch({
    if (!length(map_files)) stop("no .png or .html found for ", map_tag, " in ", map_dir)
    size_mb  <- sum(file.size(map_files)) / 1024^2
    attach   <- if (size_mb <= max_attach_mb) map_files else map_files[grepl("[.]png$", map_files)]
    left_out <- setdiff(map_files, attach)

    yr_txt <- if (w$water_year) paste0("winter ", snow.nwt::water_year_label(current_year)) else current_year
    what <- if (isTRUE(w$snapshot)) {
      paste0("SWE on ", map_label, " ", yr_txt, " as % of the mean SWE on ", map_label, ", ")
    } else {
      paste0("maximum SWE for ", map_label, " ", yr_txt, " as % of the ")
    }
    body <- paste0(
      "<p>ERA5-Land snow water equivalent (SWE), Mackenzie River Basin: ", what,
      normal_start, "-", normal_end, " normal",
      " (ERA5-Land data up to ", format(last_day, "%b %d, %Y"), ").</p>",
      "<p>Attached: ", paste(basename(attach), collapse = ", "), ".",
      if (any(grepl("[.]html$", attach))) " Open the .html in a browser for the interactive map." else "",
      "</p>",
      if (length(left_out)) paste0("<p>Too large to attach (", round(size_mb, 1), " MB in total), saved here:<br>",
                                   paste(normalizePath(left_out), collapse = "<br>"), "</p>") else "",
      "<p>All outputs: ", normalizePath(map_dir), "</p>")

    freshet::send_outlook_email(to = email_to, cc = email_cc,
                                subject = paste0(email_subject, " - ", map_label, " ", yr_txt,
                                                 " - ", format(Sys.Date(), "%b %d, %Y")),
                                html_body = body, attachments = attach)
    cat("Email sent:", paste(basename(attach), collapse = ", "), "\n")
  }, error = function(e) {
    cat("ERROR [ email ] :", conditionMessage(e), "\n")
    if (!interactive()) quit(status = 1)
  })
}

cat(sprintf("SWE maps done in %.1f min. Files saved in: %s\n",
            as.numeric(Sys.time() - start_time, units = "mins"), normalizePath(map_dir)))
