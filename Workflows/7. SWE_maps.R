# MTS Snow Maps - ERA5-Land SWE % of normal, Mackenzie River Basin
#
# Maps SWE on ONE DAY of the current winter (a snapshot, e.g. Nov 24, 2026) as
# % of the normal SWE on the SAME day in past winters (Nov 24, 1995-2025).
# SWE is the snow on the ground at a moment, so a snapshot shows current
# conditions; a date range (max SWE over e.g. Oct 1 - Nov 24) is still possible
# (section 1b) but stays high after any melt.
#
#     1. Past winters: read from the archive of daily-max SWE .nc files
#        (Oct 1 - Apr 1, one file per winter) - NOTHING is downloaded for them
#     2. Current winter: downloads ONLY your date (or range) (snow.nwt::get_era5_swe_dates)
#     3. Cuts the same day out of every winter (for a range: the per-grid-point
#        maximum) and saves one wide CSV: lon, lat, Snow_<year>
#        (snow.nwt::era5_max_table with date_start / date_end)
#     4. Maps % of normal = current SWE / mean SWE of the normal winters x 100,
#        clipped to the Mackenzie River Basin, saved as .html + hi-res .png
#        (snow.nwt::map_swe_wateryear)
#     5. Emails the .png + .html through Outlook
#
# YEARS = the year the winter ENDS: 2027 = winter 2026-27 (Oct 2026 - Apr 2027).
#
# FOLDERS
#   Packages/snow.nwt_Pkg/data-raw/nc - Oct1-April1/
#       snow_depth_Oct1_April1<year>.nc  daily SWE, Oct 1 - Apr 1, one per winter (kept, never downloaded)
#       -> after each winter, add that winter's file here (see 1a) so it becomes a past year
#   Workflows/data/snow nc files/current year/
#       swe_<start>_to_<end>.nc          current winter, your date range only (replaced every run)
#   Workflows/data/swe maps/<window>/    per-point max CSV (deleted by Run_7_SWE_Maps.bat before each run)
#   Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/SWE Maps/
#       .png, .html, _pernorm.csv, .tif  (kept)
#
# OUTLINE  (in RStudio: Ctrl+Shift+O shows these sections)
#   0. Setup ............. packages, folders
#   1. User settings ..... date range, years, toggles  <- EDIT
#   2. Download .......... current winter, your date range only
#   3. Per-point max table same dates cut from every winter -> wide CSV
#   4. % of normal map ... .html, .png, _pernorm.csv
#   5. Email ............. .png + .html through Outlook
#
# DATE (section 1b):  date_end = the snapshot day, inside Oct 1 - Apr 1 (the
#   archive only covers those dates). Default: the latest ERA5-Land day
#   (today - era5_lag_days). date_start "auto" = same day (snapshot); set it to
#   "oct1" or a date for a max-over-range map instead.
# FROM A .BAT FILE:   Run_7_SWE_Maps.bat [date | start end] [auto]
#                     e.g. Run_7_SWE_Maps.bat 2026-11-24             (snapshot)
#                          Run_7_SWE_Maps.bat 2026-10-01 2026-11-24  (range)
#                     (dates given there override date_start / date_end)
#
# ONE-TIME REQUIREMENTS
#   - snow.nwt:  remotes::install_local("C:/Users/<you>/Documents/NWT_Waters_Scripts/Packages/snow.nwt_Pkg")
#   - KrigR (downloads only): see snow.nwt README
#   - CDS e-mail + API key in Documents/.Renviron:  CDS_API_USER=...  CDS_API_KEY=...
#   - webshot2 + Chrome for the .png

# 0. SETUP ---------------------------------------------------------------------

library(snow.nwt)

if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf, no plot windows
start_time <- Sys.time()

user     <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
data_dir <- paste0(user, "NWT_Waters_Scripts/Workflows/data/")
nc_cur   <- paste0(data_dir, "snow nc files/current year/")  # current winter, your date range (replaced each run)
out_root <- paste0(data_dir, "swe maps/")                    # per-point max table (.csv), one subfolder per window
# Maps (.png, .html, _pernorm.csv, .tif) go in today's monthly bulletin folder
bulletin_dir <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", Sys.Date(), "/")
map_dir      <- paste0(bulletin_dir, "SWE Maps/")

# 1. USER SETTINGS -------------------------------------------------------------

## 1a. Archive of past winters (daily SWE, Oct 1 - Apr 1) ----
archive_dir  <- paste0(user, "NWT_Waters_Scripts/Packages/snow.nwt_Pkg/data-raw/nc - Oct1-April1/")
archive_file <- function(y) paste0(archive_dir, "snow_depth_Oct1_April1", y, ".nc")  # y = winter END year

## 1b. Snapshot date for the CURRENT winter ----
# "auto" or a date ("YYYY-MM-DD"). Must be inside Oct 1 - Apr 1 of one winter.
era5_lag_days <- 6         # ERA5-Land is ~5 days behind real time
last_day      <- Sys.Date() - era5_lag_days   # latest day ERA5-Land should have
date_end      <- "auto"    # snapshot day. "auto" = last_day (or Apr 1, if the winter's Oct 1 - Apr 1 is already over)
date_start    <- "auto"    # "auto" = date_end (snapshot, recommended)
                           # "oct1" or a date = max SWE over date_start - date_end instead

## 1c. Years ----
first_year    <- 1995      # first winter in the table (1995 = 1994-95)
normal_start  <- 1995      # normal (average) period, by winter end year
normal_end    <- 2025      # 2025 = 2024-25

## 1d. Spatial extent / grid (degrees) - same as the archive files ----
lat_min  <- 51
lat_max  <- 80
long_min <- -140
long_max <- -105
interval <- 0.1   # 0.1 deg grid (~11 km x 11 km at the equator)

## 1e. What to (re)run ----
redownload_current <- FALSE  # TRUE = download the current winter again even if today's file is there
rebuild_table      <- TRUE   # FALSE = re-use the CSV from a previous run (skips section 3)

## 1f. Map options ----
# Background map: "carto" (CARTO light, no labels; uses CARTO_API_KEY from .Renviron),
# "carto_labels", "carto_dark", "esri_topo", "esri_imagery", "esri_gray", "osm", "none"
basemap       <- "carto"
show_basemap  <- TRUE
show_borders  <- TRUE   # province/territory borders (NWT-AB, AB-BC, ...) on top of the map
basin_outline <- TRUE
add_legend    <- TRUE
add_scalebar  <- TRUE
bounds        <- c(-150, 49, -98, 70)  # fixed view (lng1, lat1, lng2, lat2) - keep the same so CorelDRAW labels line up

## 1g. PNG size / extra outputs ----
img_width     <- 1000   # final px = width x zoom by height x zoom (3000 x 2490)
img_height    <- 830
img_zoom      <- 3
webshot_delay <- 15     # seconds to let basemap tiles load before the snapshot
save_png      <- TRUE
save_csv      <- TRUE   # lon, lat, SWE, normal, % of normal, bin
save_tif      <- FALSE  # GeoTIFF of % of normal (ArcGIS/QGIS)

## 1h. Email (through Outlook on this computer) ----
send_email    <- TRUE
email_to      <- c("jad_saade@gov.nt.ca")  # add more, e.g. "nwtwaters@gov.nt.ca"
email_cc      <- NULL
email_subject <- "Mackenzie River Basin SWE maps status"
max_attach_mb <- 15     # if the .png + .html are bigger than this, only the .png is attached
# Run_8a_SWE_Map_withRivers.bat sets SWE_SEND_EMAIL=FALSE: it emails the map with rivers instead
if (nzchar(Sys.getenv("SWE_SEND_EMAIL"))) send_email <- as.logical(Sys.getenv("SWE_SEND_EMAIL"))

## 1i. Derived (no need to edit) ----

# Dates from the .bat file (Run_7_SWE_Maps.bat 2026-11-01 2026-11-20) override 1b
cli_dates <- grep("^\\d{4}-\\d{2}-\\d{2}$", commandArgs(trailingOnly = TRUE), value = TRUE)
if (length(cli_dates) == 1) { date_start <- cli_dates[1]; date_end <- cli_dates[1] }
if (length(cli_dates) >= 2) { date_start <- cli_dates[1]; date_end <- cli_dates[2] }

# Same day-of-year k winters earlier (Feb 29 -> Feb 28)
shift_years <- function(d, k) {
  md <- format(d, "%m-%d")
  md[md == "02-29"] <- "02-28"
  as.Date(paste0(as.integer(format(d, "%Y")) - k, "-", md))
}
oct1 <- function(y) as.Date(sprintf("%d-10-01", y - 1))  # first day of winter y
apr1 <- function(y) as.Date(sprintf("%d-04-01", y))      # last day of winter y in the archive

if (identical(date_end, "auto")) {
  date_end <- min(last_day, apr1(snow.nwt::water_year(last_day)))
} else {
  date_end <- as.Date(date_end)
}
current_year <- snow.nwt::water_year(date_end)   # winter END year (2027 = 2026-27)
if (date_end > last_day) {
  message("date_end ", date_end, " is after the latest ERA5-Land day: using ", last_day)
  date_end <- last_day
}
date_start <- if (identical(date_start, "auto")) date_end else
              if (identical(date_start, "oct1")) oct1(current_year) else as.Date(date_start)
if (date_start > date_end) stop("date_start (", date_start, ") is after date_end (", date_end, ").")
if (date_start < oct1(current_year) || date_end > apr1(current_year)) {
  stop("The date range ", date_start, " to ", date_end, " must be inside Oct 1 - Apr 1 of one winter ",
       "(", oct1(current_year), " to ", apr1(current_year), "): the archive only covers those dates.")
}

# Window name / label, e.g. Oct1_Nov21 and "Oct 1-Nov 21" (one day: Snapshot_Nov21)
md_tag   <- function(d) paste0(format(d, "%b"), as.integer(format(d, "%d")))
md_label <- function(d) paste0(format(d, "%b"), " ", as.integer(format(d, "%d")))
snapshot <- date_start == date_end
window    <- if (snapshot) paste0("Snapshot_", md_tag(date_end)) else paste0(md_tag(date_start), "_", md_tag(date_end))
map_label <- if (snapshot) md_label(date_end) else paste0(md_label(date_start), "-", md_label(date_end))

# Map legend title: "SWE - 27NOV2026" / "% of normal"
# (range: "Max SWE - 01OCT2026-27NOV2026" / "% of normal")
dmy_tag <- function(d) paste0(format(d, "%d"), toupper(month.abb[as.integer(format(d, "%m"))]), format(d, "%Y"))
legend_title <- if (snapshot) {
  paste0("SWE - ", dmy_tag(date_end), "<br>% of normal")
} else {
  paste0("Max SWE - ", dmy_tag(date_start), "-", dmy_tag(date_end), "<br>% of normal")
}

# Early-season normals near 0 give silly %: drop cells with normal SWE below
# 5 mm when the range ends before Jan 1
min_normal_m <- if (format(date_end, "%m") %in% c("10", "11", "12")) 0.005 else 0

# One row per winter: which file, and which dates to cut from it
years  <- first_year:current_year
yr_tab <- data.frame(year  = years,
                     start = shift_years(date_start, current_year - years),
                     end   = shift_years(date_end,   current_year - years))
in_archive <- file.exists(archive_file(current_year)) &&
  date_end <= max(as.Date(terra::time(terra::rast(archive_file(current_year)))))
cur_file    <- paste0(nc_cur, "swe_", date_start, "_to_", date_end, ".nc")
yr_tab$file <- ifelse(yr_tab$year == current_year & !in_archive, cur_file, archive_file(yr_tab$year))

missing <- yr_tab$year[yr_tab$file != cur_file & !file.exists(yr_tab$file)]
if (length(missing)) {
  warning("No archive file for winter(s) ", paste(missing, collapse = ", "),
          " - they are left out (add snow_depth_Oct1_April1<year>.nc to ", archive_dir, ")", call. = FALSE)
}
if (any(seq(normal_start, normal_end) %in% missing)) {
  warning("Normal period ", normal_start, "-", normal_end, " is missing winter(s) ",
          paste(intersect(missing, normal_start:normal_end), collapse = ", "), call. = FALSE)
}

out_dir  <- paste0(out_root, window, "/")
csv_path <- paste0(out_dir, window, "_combined_max_snow.csv")
extent   <- c(long_min, long_max, lat_min, lat_max)

cat("Winter:", snow.nwt::water_year_label(current_year), "  Date range:", format(date_start), "to", format(date_end),
    "  (ERA5-Land data up to:", format(last_day), ")\n")

dir.create(nc_cur,  recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(map_dir, recursive = TRUE, showWarnings = FALSE)


# 2. DOWNLOAD THE CURRENT WINTER (your date range only) -------------------------
# Past winters come from the archive (1a). Only date_start - date_end of the
# current winter is downloaded, as one new file; older current-winter files are
# deleted so they don't pile up. Skipped if the current winter is already in
# the archive (e.g. re-making last winter's map).

if (in_archive) {
  cat("Current winter is in the archive - nothing to download.\n")
} else {
  old_cur <- list.files(nc_cur, full.names = TRUE)
  old_cur <- old_cur[basename(old_cur) != basename(cur_file)]
  if (length(old_cur)) {
    cat("Deleting old current-winter file(s):", basename(old_cur), "\n")
    unlink(old_cur, recursive = TRUE)
  }
  if (!file.exists(cur_file) || redownload_current) {
    cat("Downloading", format(date_start), "to", format(date_end), "\n")
    got <- snow.nwt::get_era5_swe_dates(date_start = date_start,
                                        date_end   = date_end,
                                        file_name  = sub("[.]nc$", "", basename(cur_file)),
                                        dir        = nc_cur,
                                        extent     = extent,
                                        overwrite  = redownload_current)
    if (is.na(got)) stop("Current winter download failed (see messages above). ",
                         "If ERA5-Land does not have ", format(date_end), " yet, raise era5_lag_days.")
  } else {
    cat("Current winter already downloaded today:", basename(cur_file), "\n")
  }
}

# 3. PER-POINT MAX TABLE -> WIDE CSV -------------------------------------------
# One Snow_<year> column per winter. The same dates (e.g. Oct 1 - Nov 21) are
# cut out of every winter's file, so the current winter is compared like for like.

print(transform(yr_tab, file = basename(file)), row.names = FALSE)

if (rebuild_table) {
  ok  <- file.exists(yr_tab$file)
  swe <- snow.nwt::era5_max_table(files      = yr_tab$file[ok],
                                  years      = yr_tab$year[ok],
                                  file       = csv_path,
                                  lat_min    = lat_min,  lat_max  = lat_max,
                                  long_min   = long_min, long_max = long_max,
                                  interval   = interval,
                                  date_start = yr_tab$start[ok],
                                  date_end   = yr_tab$end[ok])
  cat("Saved", csv_path, "\n")
} else {
  if (!file.exists(csv_path)) stop("CSV not found: ", csv_path, "\nSet rebuild_table <- TRUE.")
  swe <- utils::read.csv(csv_path)
}

# Quick check: domain-wide mean of the per-point max, by winter
yr_cols <- grep("^Snow_\\d{4}$", names(swe), value = TRUE) # the word Snow followed by a 4-digit year
print(round(colMeans(swe[, yr_cols], na.rm = TRUE), 4))

# 4. % OF NORMAL MAP -----------------------------------------------------------
# Saves to Monthly_Bulletins/<today>/SWE Maps/:  map_MRB_<window>_<winter>.html / .png / _pernorm.csv

map_tag <- paste0("map_MRB_", window, "_", snow.nwt::water_year_label(current_year))  # file name used by section 5

map <- snow.nwt::map_swe_wateryear(data          = swe,
                                   current_year  = current_year,
                                   normal_start  = normal_start,
                                   normal_end    = normal_end,
                                   map_label     = map_label,
                                   min_normal_m  = min_normal_m,
                                   window        = window,
                                   basemap       = basemap,
                                   show_basemap  = show_basemap,
                                   borders       = show_borders,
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
                                   webshot_delay = webshot_delay,
                                   legend_title  = legend_title)  # "SWE - 27NOV2026" / "% of normal" (built in 1i)

if (interactive()) map   # preview in the RStudio Viewer (skipped when run from the .bat file)

## 4a. Optional: just the % of normal table (no map) ----
# pct <- snow.nwt::swe_percent_normal(swe, current_year, normal_start, normal_end, min_normal_m)
# table(pct$Bin)


# 5. EMAIL THE MAPS ------------------------------------------------------------
# Sends the .png and .html made in section 4 through Outlook (Outlook must be
# installed and the user logged in). Uses freshet::send_outlook_email().

png_file  <- file.path(map_dir, paste0(map_tag, ".png"))
html_file <- file.path(map_dir, paste0(map_tag, ".html"))
map_files <- c(png_file, html_file)[file.exists(c(png_file, html_file))]

if (send_email) {
  tryCatch({
    if (!length(map_files)) stop("no .png or .html found for ", map_tag, " in ", map_dir)
    size_mb  <- sum(file.size(map_files)) / 1024^2
    attach   <- if (size_mb <= max_attach_mb) map_files else map_files[grepl("[.]png$", map_files)]
    left_out <- setdiff(map_files, attach)

    yr_txt <- if (snapshot) format(date_end, "%Y") else paste0("winter ", snow.nwt::water_year_label(current_year))
    what <- if (snapshot) {
      paste0("SWE on ", map_label, ", ", yr_txt, " as % of the mean SWE on ", map_label, ", ")
    } else {
      paste0("maximum SWE for ", map_label, " ", yr_txt, " as % of the ")
    }
    body <- paste0(
      "<p>ERA5-Land snow water equivalent (SWE), Mackenzie River Basin: ", what,
      snow.nwt::water_year_label(normal_start), " to ", snow.nwt::water_year_label(normal_end), " normal",
      " (ERA5-Land data up to ", format(date_end, "%b %d, %Y"), ").</p>",
      "<p>Attached: ", paste(basename(attach), collapse = ", "), ".",
      if (any(grepl("[.]html$", attach))) " Open the .html in a browser for the interactive map." else "",
      "</p>",
      if (length(left_out)) paste0("<p>Too large to attach (", round(size_mb, 1), " MB in total), saved here:<br>",
                                   paste(normalizePath(left_out), collapse = "<br>"), "</p>") else "",
      "<p>All outputs: ", normalizePath(map_dir), "</p>")

    freshet::send_outlook_email(to = email_to, cc = email_cc,
                                subject = paste0(email_subject, " - ", map_label,
                                                 if (snapshot) ", " else " ", yr_txt,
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
