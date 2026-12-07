# =============================================================================
# ERA5-Land download + per-point seasonal maximum
#
#   get_era5_swe_wateryear()  windows that cross Jan 1 (e.g. Oct 1 - Apr 1)
#   get_era5_swe_calendaryear()      windows inside one calendar year (e.g. Oct 1 - Nov 15)
#   era5_max_table()          .nc files -> wide table (lon, lat, Snow_<year>)
#   era5_point_max()          one .nc file -> per-point max
#   get_spring_snow()         original single-year downloader (kept for old scripts)
# =============================================================================

# "10-01" -> "Oct01"
.md_tag <- function(md) {
  m <- as.integer(substr(md, 1, 2))
  paste0(month.abb[m], substr(md, 4, 5))
}

# "2026" -> "2025-26"
#' Water-year label
#'
#' Labels a water year by the year it ends: `2026` becomes `"2025-26"`.
#'
#' @param y Integer end year(s).
#' @return Character label(s).
#' @examples
#' water_year_label(2026)
#' @export
water_year_label <- function(y) paste0(y - 1, "-", substr(y, 3, 4))

.check_md <- function(md) {
  if (!grepl("^\\d{2}-\\d{2}$", md)) stop("Dates must be \"MM-DD\", got: ", md)
}

# Download one window with KrigR; returns the .nc path.
.era5_download_one <- function(date_start, date_stop, file_name, dir, extent,
                               api_user, api_key, verbose) {
  if (!requireNamespace("KrigR", quietly = TRUE)) {
    stop("Package 'KrigR' is required: remotes::install_github('ErikKusch/KrigR')")
  }
  if (api_user == "") stop("CDS_API_USER not set: add your CDS e-mail to .Renviron and restart R.")
  if (api_key == "") stop("CDS_API_KEY not set: add it to .Renviron and restart R.")
  if (is.numeric(extent)) extent <- terra::ext(extent)

  KrigR::CDownloadS(
    Variable = "snow_depth_water_equivalent",
    DataSet = "reanalysis-era5-land",
    Type = NA,
    DateStart = date_start,
    DateStop = date_stop,
    TZone = "UTC",
    TResolution = "day",
    TStep = 1,
    FUN = "max",
    Extent = extent,
    Dir = dir,
    FileName = file_name,
    FileExtension = ".nc",
    API_User = api_user,
    API_Key = api_key,
    verbose = verbose
  )
  file.path(dir, paste0(file_name, ".nc"))
}

# Loop over years. `water_year` decides dates + naming.
.era5_download_years <- function(years, start_md, end_md, water_year, window,
                                 dir, extent, overwrite, api_user, api_key, verbose) {
  .check_md(start_md); .check_md(end_md)
  if (is.null(window)) window <- paste0(.md_tag(start_md), "_", .md_tag(end_md))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  out <- data.frame(year = years,
                    label = if (water_year) water_year_label(years) else as.character(years),
                    file = NA_character_, status = NA_character_,
                    stringsAsFactors = FALSE)

  for (i in seq_along(years)) {
    y <- years[i]
    start_y <- if (water_year) y - 1 else y
    file_name <- paste0("swe_", window, "_", out$label[i])
    path <- file.path(dir, paste0(file_name, ".nc"))
    out$file[i] <- path

    if (file.exists(path) && !overwrite) {
      message(sprintf("%s: already downloaded, skipping (%s)", out$label[i], basename(path)))
      out$status[i] <- "existing"
      next
    }
    message(sprintf("\nDownloading %s ...", out$label[i]))
    out$status[i] <- tryCatch({
      .era5_download_one(sprintf("%d-%s 00:00", start_y, start_md),
                         sprintf("%d-%s 23:00", y, end_md),
                         file_name, dir, extent, api_user, api_key, verbose)
      "downloaded"
    }, error = function(e) {
      message(sprintf("Error for %s: %s", out$label[i], conditionMessage(e)))
      # KrigR reuses TEMP_* files: delete after a failure so the next year
      # does not silently load this year's data.
      unlink(list.files(dir, pattern = "^TEMP_", full.names = TRUE))
      "failed"
    })
  }
  invisible(out)
}

#' Download ERA5-Land SWE for water-year windows (crossing Jan 1)
#'
#' For windows that start in one calendar year and end in the next, such as
#' Oct 1 - Apr 1. Each year in `years` is the year the window ENDS, so
#' `2026` downloads Oct 1, 2025 - Apr 1, 2026 and the file is labelled with
#' the water year: `swe_Oct01_Apr01_2025-26.nc`.
#'
#' Files that already exist in `dir` are skipped unless `overwrite = TRUE`, so
#' an interrupted run can simply be restarted. Requires the KrigR package and a
#' Copernicus CDS account (`CDS_API_USER` / `CDS_API_KEY` in .Renviron).
#'
#' @param years End years of the water years to download, e.g. `1995:2026`.
#' @param start_md,end_md Window start (previous year) and end, as "MM-DD".
#' @param window Short name for the window used in file names. Defaults to
#'   e.g. `"Oct01_Apr01"`.
#' @param dir Folder to save .nc files in.
#' @param extent `terra::ext()` or numeric `c(long_min, long_max, lat_min, lat_max)`.
#' @param overwrite Re-download files that already exist.
#' @param api_user,api_key CDS e-mail and API key.
#' @param verbose Passed to KrigR.
#' @return Invisibly, a data frame with year, label, file and status
#'   ("downloaded", "existing" or "failed"). Pass it to [era5_max_table()].
#' @seealso [get_era5_swe_calendaryear()] for windows inside one calendar year.
#' @examples
#' \dontrun{
#' dl <- get_era5_swe_wateryear(1995:2026, "10-01", "04-01", dir = "nc_Oct1_Apr1")
#' swe <- era5_max_table(dl, file = "Oct1_Apr1_max_swe.csv")
#' map_swe_wateryear(swe, current_year = 2026, map_label = "Oct 1-Apr 1")
#' }
#' @export
get_era5_swe_wateryear <- function(years,
                                   start_md = "10-01",
                                   end_md = "04-01",
                                   window = NULL,
                                   dir = getwd(),
                                   extent = c(-140, -105, 51, 80),
                                   overwrite = FALSE,
                                   api_user = Sys.getenv("CDS_API_USER"),
                                   api_key = Sys.getenv("CDS_API_KEY"),
                                   verbose = TRUE) {
  if (start_md <= end_md) {
    stop("start_md (", start_md, ") is not after end_md (", end_md, "), so the window ",
         "does not cross Jan 1. Use get_era5_swe_calendaryear() instead.")
  }
  .era5_download_years(years, start_md, end_md, water_year = TRUE, window = window,
                       dir = dir, extent = extent, overwrite = overwrite,
                       api_user = api_user, api_key = api_key, verbose = verbose)
}

#' Download ERA5-Land SWE for same calendar year windows
#'
#' For windows inside one calendar year, such as Oct 1 - Nov 15 or
#' Mar 1 - May 31. Files are named `swe_<window>_<year>.nc`.
#'
#' @inheritParams get_era5_swe_wateryear
#' @param years Calendar years to download, e.g. `1995:2026`.
#' @param start_md,end_md Window start and end in the same year, as "MM-DD".
#' @return Invisibly, a data frame with year, label, file and status.
#'   Pass it to [era5_max_table()].
#' @seealso [get_era5_swe_wateryear()] for windows that cross Jan 1.
#' @examples
#' \dontrun{
#' dl <- get_era5_swe_calendaryear(1995:2026, "10-01", "11-15", dir = "nc_Oct1_Nov15")
#' swe <- era5_max_table(dl)
#' map_swe_calendaryear(swe, current_year = 2026, map_label = "Oct 1-Nov 15")
#' }
#' @export
get_era5_swe_calendaryear <- function(years,
                               start_md,
                               end_md,
                               window = NULL,
                               dir = getwd(),
                               extent = c(-140, -105, 51, 80),
                               overwrite = FALSE,
                               api_user = Sys.getenv("CDS_API_USER"),
                               api_key = Sys.getenv("CDS_API_KEY"),
                               verbose = TRUE) {
  if (start_md > end_md) {
    stop("start_md (", start_md, ") is after end_md (", end_md, "), so the window ",
         "crosses Jan 1. Use get_era5_swe_wateryear() instead.")
  }
  .era5_download_years(years, start_md, end_md, water_year = FALSE, window = window,
                       dir = dir, extent = extent, overwrite = overwrite,
                       api_user = api_user, api_key = api_key, verbose = verbose)
}

#' Combine ERA5-Land .nc files into a wide per-point maximum table
#'
#' Runs [era5_point_max()] on each file and joins the results into one table
#' with columns lon, lat and `Snow_<year>` (year = end year of the window).
#' This is the input for [map_swe_wateryear()] / [map_swe_calendaryear()].
#'
#' @param files Either the data frame returned by [get_era5_swe_wateryear()] /
#'   [get_era5_swe_calendaryear()], or a character vector of .nc paths.
#' @param years End years matching `files` (only needed when `files` is a
#'   character vector).
#' @param file Optional CSV path to write the table to.
#' @inheritParams era5_point_max
#' @return Data frame: lon, lat, Snow_<year>, ...
#' @export
era5_max_table <- function(files, years = NULL, file = NULL,
                           lat_min = 51, lat_max = 80,
                           long_min = -140, long_max = -105,
                           interval = 0.1) {
  if (is.data.frame(files)) {
    years <- files$year
    files <- files$file
  }
  if (is.null(years) || length(years) != length(files)) {
    stop("Supply one year per file (`years`).")
  }

  out <- NULL
  for (i in seq_along(files)) {
    if (!file.exists(files[i])) {
      warning("Missing file, skipped: ", files[i])
      next
    }
    message("Processing ", basename(files[i]))
    yr <- era5_point_max(files[i], years[i], lat_min, lat_max, long_min, long_max, interval)
    out <- if (is.null(out)) yr else dplyr::full_join(out, yr, by = c("lon", "lat"))
    terra::tmpFiles(remove = TRUE)
  }
  if (is.null(out)) stop("No files could be read.")
  out <- as.data.frame(out)

  if (!is.null(file)) utils::write.csv(out, file, row.names = FALSE)
  out
}

#' Per-grid-point maximum SWE from an ERA5-Land NetCDF file
#'
#' Samples a regular lon/lat grid from a multi-layer NetCDF, cleans fill values,
#' the glacier flag (10 m) and implausible values, and returns the maximum over
#' time for each point.
#'
#' @param nc_file Path to the .nc file.
#' @param year Year used to name the output column `Snow_<year>`.
#' @param lat_min,lat_max,long_min,long_max Grid bounds (degrees).
#' @param interval Grid spacing (degrees).
#' @return Tibble with lon, lat and `Snow_<year>`.
#' @export
era5_point_max <- function(nc_file, year,
                           lat_min = 51, lat_max = 80,
                           long_min = -140, long_max = -105,
                           interval = 0.1) {
  r <- terra::rast(nc_file)
  coord_grid <- expand.grid(lon = seq(long_min, long_max, by = interval),
                            lat = seq(lat_min, lat_max, by = interval))
  pts <- terra::vect(coord_grid, geom = c("lon", "lat"), crs = terra::crs(r))
  vals <- as.matrix(terra::extract(r, pts)[, -1, drop = FALSE])

  vals[vals <= -1e30] <- NA                       # fill value
  vals[vals == 10] <- NA                          # glacier flag
  vals[vals < 0 & abs(vals) < 1e-12] <- 0         # underflow
  vals[vals < 0 | vals > 10] <- NA                # physical bounds

  point_max <- suppressWarnings(apply(vals, 1, max, na.rm = TRUE))
  point_max[is.infinite(point_max)] <- NA

  dplyr::tibble(lon = coord_grid$lon, lat = coord_grid$lat,
                !!paste0("Snow_", year) := point_max)
}

#' Download ERA5-Land SWE for one season (original function)
#'
#' Kept so existing scripts keep working. For new work use
#' [get_era5_swe_wateryear()] or [get_era5_swe_calendaryear()], which loop over years,
#' skip finished files and name files by water year.
#'
#' The window runs from `start_md` in year `year - start_year_offset` to
#' `end_md` in `year`. Output: `snow_depth_<file><year>.nc`.
#'
#' @param year Year (season end year).
#' @param extent `terra::ext()` or numeric `c(long_min, long_max, lat_min, lat_max)`.
#' @param file Tag used in the output file name.
#' @param start_md,end_md Start / end month-day, "MM-DD".
#' @param start_year_offset 1 for a window crossing Jan 1, 0 for same-year.
#' @param dir Folder to save the .nc file in.
#' @param api_user,api_key CDS e-mail and API key.
#' @param verbose Passed to KrigR.
#' @return Path to the .nc file.
#' @export
get_spring_snow <- function(year,
                            extent = c(-140, -105, 51, 80),
                            file = "Oct1_April1",
                            start_md = "10-01",
                            end_md = "04-01",
                            start_year_offset = 1,
                            dir = getwd(),
                            api_user = Sys.getenv("CDS_API_USER"),
                            api_key = Sys.getenv("CDS_API_KEY"),
                            verbose = TRUE) {
  .era5_download_one(sprintf("%d-%s 00:00", year - start_year_offset, start_md),
                     sprintf("%d-%s 23:00", year, end_md),
                     paste0("snow_depth_", file, year), dir, extent,
                     api_user, api_key, verbose)
}
