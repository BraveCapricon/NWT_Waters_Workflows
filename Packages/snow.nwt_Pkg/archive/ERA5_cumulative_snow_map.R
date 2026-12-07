# ERA5-Land Cumulative Snow - download (ecmwfr) + map for user-defined periods
#
# Downloads ERA5-Land snow data straight from the Copernicus CDS with the
# ecmwfr package, computes a cumulative snow metric per grid cell for the
# periods you specify, and maps it.
#
# Data: one snapshot per day at 00:00 UTC, downloaded one month per file and
# cached in dl_dir, so reruns and overlapping periods don't download twice.
#
# Cumulative options (set `variable` and `metric` below):
#   variable = "swe"        -> snow_depth_water_equivalent (m w.e.)  -> mapped in mm
#   variable = "snow_depth" -> snow_depth (m)                        -> mapped in cm
#   variable = "snowfall"   -> snowfall (m w.e.)                     -> mapped in mm
#
#   metric = "accumulation" -> sum of day-to-day INCREASES over the period
#                              (total snow gained; melt/settling is ignored).
#                              Recommended for swe / snow_depth.
#   metric = "sum"          -> sum of daily values (e.g. "SWE-days" / "snow-depth-days")
#   metric = "net"          -> last day minus first day (net change over the period)
#   metric = "max"          -> peak daily value in the period
#   For variable = "snowfall" the metric is always total snowfall over the period.

`%>%` <- magrittr::`%>%`
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")))

# Install anything missing (runs once)
options(download.file.method = "wininet", timeout = 300)
needed <- c("ecmwfr", "terra", "dplyr", "tidyr", "ggplot2", "sf", "magrittr")
missing_pkgs <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) install.packages(missing_pkgs, dependencies = TRUE)

library(ecmwfr)
library(terra)
library(dplyr)
library(ggplot2)

# =============================================================================
# USER SETTINGS
# =============================================================================

# Variable + cumulative metric (see header)
variable <- "swe"            # "swe", "snow_depth", "snowfall"
metric   <- "accumulation"   # "accumulation", "sum", "net", "max"

# Years to process (default: 2020 up to the current year).
# A period that wraps the new year (e.g. Oct -> Apr) is labelled by its START
# year, so 2025 = Oct 2025 - Apr 2026. Periods are cut off at the latest date
# ERA5-Land has (about 5-6 days behind today); periods that haven't started
# yet are skipped.
years <- 2020:as.integer(format(Sys.Date(), "%Y"))

# Periods to look at, as month-day "MM-DD". Add as many rows as you like.
# Each row gets its own maps. Periods may cross the new year.
periods <- data.frame(
  name  = c("Oct-Dec",  "Jan-Mar",  "Oct-Apr"),
  start = c("10-01",    "01-01",    "10-01"),
  end   = c("12-31",    "03-31",    "04-30")
)

# Spatial extent
lat_min  <- 51
lat_max  <- 80
long_min <- -140
long_max <- -95

# Map options
clip_to_basin   <- TRUE   # mask to Mackenzie River Basin
basin_outline   <- TRUE
map_multiyear   <- TRUE   # also map the mean over all years for each period
map_each_year   <- TRUE   # facet map of every year for each period
save_outputs    <- TRUE

# CDS API key (https://cds.climate.copernicus.eu/profile).
# Store it once with: usethis::edit_r_environ()  ->  CDS_API_KEY=xxxxxxxx
# You must also have accepted the ERA5-Land licence on the CDS dataset page.
api_key <- Sys.getenv("CDS_API_KEY")  # read from Documents/.Renviron
if (api_key == "") stop("CDS_API_KEY not found: add it to your .Renviron (usethis::edit_r_environ()) and restart R.")
ecmwfr::wf_set_key(key = api_key)

# Folders
dl_dir  <- paste0(user, "/Documents/R_Scripts/Packages/ERA5/data/cumulative_snow/nc")
out_dir <- paste0(user, "/Documents/R_Scripts/Packages/ERA5/data/cumulative_snow/output")
dir.create(dl_dir,  recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

basin_shp <- paste0(user, "/Documents/R_Scripts/Packages/snow/data/Shapefiles/MackenzieRiverBasin_FDA.shp")

# =============================================================================
# SETUP
# =============================================================================

var_info <- switch(variable,
  swe        = list(cds = "snow_depth_water_equivalent", scale = 1000, unit = "mm w.e.", glacier = 10),
  snow_depth = list(cds = "snow_depth",                  scale = 100,  unit = "cm",      glacier = 20),
  snowfall   = list(cds = "snowfall",                    scale = 1000, unit = "mm w.e.", glacier = Inf),
  stop("variable must be 'swe', 'snow_depth' or 'snowfall'")
)
if (variable == "snowfall") metric <- "total"

metric_label <- switch(metric,
  accumulation = "Cumulative gain",
  sum          = paste0("Sum of daily values (", var_info$unit, "-days)"),
  net          = "Net change",
  max          = "Maximum",
  total        = "Total snowfall"
)
var_label <- c(swe = "SWE", snow_depth = "Snow depth", snowfall = "Snowfall")[[variable]]

# Latest date ERA5-Land is likely to have (it runs ~5 days behind real time)
latest_available <- Sys.Date() - 6

period_dates <- function(year, start_md, end_md) {
  start <- as.Date(paste0(year, "-", start_md))
  end   <- as.Date(paste0(year, "-", end_md))
  if (end < start) end <- as.Date(paste0(year + 1, "-", end_md))  # crosses new year
  list(start = start, end = end)
}

# =============================================================================
# DOWNLOAD (ecmwfr) - one file per month, daily 00:00 UTC, cached
# =============================================================================

download_month <- function(month_start) {
  month_end <- seq(month_start, by = "month", length.out = 2)[2] - 1
  last_day  <- min(month_end, latest_available)
  days      <- seq(month_start, last_day, by = "day")
  ym        <- format(month_start, "%Y-%m")

  # File name records the last day, so a partial current month is refreshed
  # automatically once more days become available.
  target <- sprintf("%s_%s_to%s.nc", variable, ym, format(last_day, "%d"))
  fpath  <- file.path(dl_dir, target)

  if (!file.exists(fpath)) {
    # drop any older partial file for this month
    old <- list.files(dl_dir, pattern = paste0("^", variable, "_", ym, "_to"), full.names = TRUE)
    unlink(old)

    message(sprintf("  downloading %s (%d days)", ym, length(days)))
    request <- list(
      dataset_short_name = "reanalysis-era5-land",
      product_type       = "reanalysis",
      variable           = var_info$cds,
      year               = format(month_start, "%Y"),
      month              = format(month_start, "%m"),
      day                = format(days, "%d"),
      time               = "00:00",
      area               = c(lat_max, long_min, lat_min, long_max),  # N, W, S, E
      data_format        = "netcdf",
      download_format    = "unarchived",
      target             = target
    )
    ecmwfr::wf_request(request = request, transfer = TRUE, path = dl_dir, verbose = TRUE)
    if (!file.exists(fpath)) stop("Download finished but file not found: ", fpath)
  } else {
    message(sprintf("  cached %s", target))
  }

  r <- terra::rast(fpath)
  if (terra::nlyr(r) != length(days)) {
    stop(sprintf("%s has %d layers, expected %d days", target, terra::nlyr(r), length(days)))
  }
  terra::time(r) <- days
  r
}

# Daily stack for the dates you want.
#  - swe / snow_depth: 00:00 snapshot of each day.
#  - snowfall: ERA5-Land snowfall is accumulated from 00 UTC, so the 00:00
#    value on day D+1 is the total for day D -> fetch D+1 and shift back a day.
get_daily_stack <- function(dates) {
  fetch <- if (variable == "snowfall") dates + 1 else dates
  months <- unique(as.Date(format(fetch, "%Y-%m-01")))
  r <- terra::rast(lapply(months, download_month))
  r <- r[[which(terra::time(r) %in% fetch)]]
  if (variable == "snowfall") terra::time(r) <- terra::time(r) - 1
  r
}

# =============================================================================
# CUMULATIVE METRIC
# =============================================================================

clean_rast <- function(r) {
  r <- terra::classify(r, cbind(-Inf, -1e30, NA))       # fill values
  r[r < 0 & r > -1e-12] <- 0                            # underflow
  r[r < 0] <- NA
  if (is.finite(var_info$glacier)) {
    glacier <- terra::app(r, max, na.rm = TRUE) >= var_info$glacier
    r <- terra::mask(r, glacier, maskvalues = TRUE)     # drop glacier cells
  }
  r
}

cumulative_metric <- function(r) {
  r <- clean_rast(r)
  n <- terra::nlyr(r)
  out <- switch(metric,
    accumulation = {
      if (n < 2) stop("Need at least 2 days for 'accumulation'")
      dif <- r[[2:n]] - r[[1:(n - 1)]]
      dif <- terra::clamp(dif, lower = 0, values = TRUE)
      terra::app(dif, sum, na.rm = TRUE)
    },
    sum   = terra::app(r, sum, na.rm = TRUE),
    total = terra::app(r, sum, na.rm = TRUE),
    net   = r[[n]] - r[[1]],
    max   = terra::app(r, max, na.rm = TRUE)
  )
  out * var_info$scale
}

# =============================================================================
# RUN
# =============================================================================

results  <- list()   # results[[period name]] = SpatRaster, one layer per year
failures <- list()
notes    <- list()   # periods cut short because they run past available data

last_fetchable <- if (variable == "snowfall") latest_available - 1 else latest_available

for (i in seq_len(nrow(periods))) {
  p <- periods[i, ]
  cat(sprintf("\n=== Period: %s (%s to %s) ===\n", p$name, p$start, p$end))
  layers <- list()

  for (yr in years) {
    d <- period_dates(yr, p$start, p$end)
    if (d$start > last_fetchable) {
      cat(sprintf("Year %d: starts %s - no data yet, skipped\n", yr, d$start))
      next
    }
    end <- min(d$end, last_fetchable)
    if (end < d$end) {
      notes[[paste(p$name, yr)]] <- sprintf("%s %d: partial, %s to %s (data ends %s)",
                                            p$name, yr, d$start, end, end)
    }
    cat(sprintf("Year %d: %s to %s\n", yr, d$start, end))

    tryCatch({
      r  <- get_daily_stack(seq(d$start, end, by = "day"))
      cm <- cumulative_metric(r)
      names(cm) <- if (end < d$end) paste0(yr, " (to ", format(end, "%b %d"), ")") else as.character(yr)
      layers[[as.character(yr)]] <- cm
      terra::tmpFiles(remove = TRUE)
    }, error = function(e) {
      msg <- sprintf("%s %d: %s", p$name, yr, conditionMessage(e))
      message("  ERROR ", msg)
      failures[[length(failures) + 1]] <<- msg
    })
  }

  if (length(layers)) results[[p$name]] <- terra::rast(layers)
}

if (length(notes)) {
  cat("\nPartial periods (cut at the latest available ERA5-Land date):\n")
  cat(paste0("  - ", unlist(notes), collapse = "\n"), "\n")
}
if (length(failures)) {
  cat("\nFAILED downloads/calculations:\n")
  cat(paste0("  - ", unlist(failures), collapse = "\n"), "\n")
}
if (!length(results)) stop("Nothing was processed - see the errors above.")

# =============================================================================
# MAPPING
# =============================================================================

basin <- NULL
if (clip_to_basin || basin_outline) {
  basin <- sf::st_read(basin_shp, quiet = TRUE) %>%
    sf::st_zm() %>%
    sf::st_transform(4326)
}

prep_rast <- function(r) {
  if (clip_to_basin && !is.null(basin)) {
    v <- terra::vect(basin)
    r <- terra::mask(terra::crop(r, v), v)
  }
  r
}

rast_to_df <- function(r) {
  df <- as.data.frame(r, xy = TRUE, na.rm = FALSE)
  tidyr::pivot_longer(df, -c(x, y), names_to = "layer", values_to = "value") %>%
    dplyr::mutate(layer = factor(layer, levels = names(r))) %>%
    dplyr::filter(!is.na(value))
}

snow_map <- function(df, title, subtitle, facet = FALSE) {
  diverging <- metric == "net"
  g <- ggplot(df, aes(x, y, fill = value)) +
    geom_raster() +
    coord_sf(crs = 4326, expand = FALSE) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL,
         fill = paste0(var_label, "\n(", var_info$unit, ")")) +
    theme_minimal(base_size = 11) +
    theme(panel.grid = element_line(colour = "grey90"),
          legend.key.height = unit(1.2, "cm"))

  g <- if (diverging) {
    g + scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", midpoint = 0)
  } else {
    g + scale_fill_viridis_c(option = "mako", direction = -1)
  }

  if (basin_outline && !is.null(basin)) {
    g <- g + geom_sf(data = basin, inherit.aes = FALSE, fill = NA, colour = "black", linewidth = 0.4)
  }
  if (facet) g <- g + facet_wrap(~layer)
  g
}

for (pname in names(results)) {
  r <- prep_rast(results[[pname]])
  p <- periods[periods$name == pname, ]
  sub <- sprintf("ERA5-Land, %s to %s", p$start, p$end)
  tag <- sprintf("%s_%s_%s", variable, metric, gsub("[^A-Za-z0-9]", "", pname))
  yrs <- as.integer(substr(names(r), 1, 4))

  if (map_each_year) {
    g_years <- snow_map(rast_to_df(r),
                        sprintf("%s - %s %s", pname, metric_label, var_label),
                        paste(sub, "| label = start year"), facet = TRUE)
    print(g_years)
    if (save_outputs) ggsave(file.path(out_dir, paste0(tag, "_by_year.png")), g_years,
                             width = 12, height = 9, dpi = 300, bg = "white")
  }

  # Mean uses complete periods only, so a partial current season doesn't drag it down
  complete <- !grepl("\\(to ", names(r))
  if (map_multiyear && sum(complete) > 1) {
    r_mean <- terra::app(r[[which(complete)]], mean, na.rm = TRUE)
    names(r_mean) <- "mean"
    yr_rng <- range(yrs[complete])
    g_mean <- snow_map(rast_to_df(r_mean),
                       sprintf("%s - Mean %s %s", pname, tolower(metric_label), var_label),
                       sprintf("%s | %d-%d (complete periods only)", sub, yr_rng[1], yr_rng[2]))
    print(g_mean)
    if (save_outputs) {
      ggsave(file.path(out_dir, paste0(tag, "_mean_", yr_rng[1], "_", yr_rng[2], ".png")),
             g_mean, width = 8, height = 8, dpi = 300, bg = "white")
      terra::writeRaster(r_mean, file.path(out_dir, paste0(tag, "_mean.tif")), overwrite = TRUE)
    }
  }

  if (save_outputs) {
    terra::writeRaster(r, file.path(out_dir, paste0(tag, "_by_year.tif")), overwrite = TRUE)
    write.csv(rast_to_df(r) %>% dplyr::rename(lon = x, lat = y, year = layer),
              file.path(out_dir, paste0(tag, "_by_year.csv")), row.names = FALSE)
  }
}

cat("\nOutputs written to:", out_dir, "\n")
