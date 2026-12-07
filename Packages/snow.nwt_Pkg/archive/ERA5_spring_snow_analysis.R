# ERA5 Snow Depth Analysis - Spring Maximum (March-May) 1995-2025
#
# WHAT THIS SCRIPT DOES
#   Downloads hourly ERA5-Land snow water equivalent (SWE) for a date window,
#   for every year 1995-2026, and takes the MAXIMUM SWE in that window for each
#   0.1 degree grid point. Output is one wide CSV (one Snow_<year> column per
#   year) that ERA5_snow_mapping.R reads to make the % of normal maps.
#
# OUTLINE  (in RStudio: Ctrl+Shift+O shows these sections)
#   0. Setup ............ user path, packages
#   1. User settings .... extent, API key, output file name  <- EDIT
#   2. Download function  date window for each year           <- EDIT DATES
#   3. Download loop .... one .nc file per year (slow)
#   4. Combine .nc files  per-point max per year -> wide CSV
#   5. Spring only: merge Feb max with Mar-May max  (SKIP for other windows)
#
# TO RUN A NEW WINDOW (e.g. Oct 1-30): change `file` (section 1) and the two
# dates in get_spring_snow() (section 2), then run sections 0-4.
# CDS e-mail + API key are read from Documents/.Renviron (CDS_API_USER=..., CDS_API_KEY=...).

# 0. SETUP ---------------------------------------------------------------------

`%>%` <- magrittr::`%>%`

## 0a. User path ----
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME"))) # PC version

## 0b. Install packages (first time only - leave commented after) ----
#may have to download KrigR manually from here: https://github.com/ErikKusch/KrigR and save locally
#download KrigR dependencies:
#options(download.file.method = "wininet", timeout = 300)
#install.packages(c("ecmwfr", "ncdf4", "automap", "foreach", "doSNOW", "pbapply", "cowplot"),
#                 dependencies = TRUE)
#install.packages(paste0(user, "/Documents/R_Scripts/Packages/github_clones/KrigR-master"), repos = NULL, type = "source")

## 0c. Load libraries ----
library(KrigR)
library(terra)
library(dplyr)
library(ggplot2)
library(magrittr)
library(lubridate)
library(ggrepel)

# 1. USER SETTINGS -------------------------------------------------------------

## 1a. Spatial extent (degrees) ----
lat_min = 51
lat_max = 80
long_min = -140
long_max = -105
interval = 0.1 # so the grid size is 0.1 deg x 0.1 deg (lat/lon) - : At the equator a 0.1° cell is about 11.1 km × 11.1 km, or roughly 124 km².

## 1b. CDS login: email + API key (from .Renviron) ----
# url: https://cds.climate.copernicus.eu/api
# Both are read from Documents/.Renviron. Edit with usethis::edit_r_environ(), then restart R:
#   CDS_API_USER=<email registered with the new CDS>
#   CDS_API_KEY=<API key from your CDS profile page>
# KrigR (new CDS) requires API_User to be the registered e-mail.
api_user <- Sys.getenv("CDS_API_USER")
api_key  <- Sys.getenv("CDS_API_KEY")
if (api_user == "") stop("CDS_API_USER not found: add your CDS e-mail to your .Renviron (usethis::edit_r_environ()) and restart R.")
if (api_key  == "") stop("CDS_API_KEY not found: add it to your .Renviron (usethis::edit_r_environ()) and restart R.")

## 1c. Output file name - change for each date window ----
# Used in the .nc names (snow_depth_<file><year>.nc) and the final CSV name.
file <- "Oct1_April1"

## 1d. Derived objects (no need to edit) ----
# Create extent object for KrigR
study_extent <- terra::ext(c(long_min, long_max, lat_min, lat_max))

# Create empty dataframe to store results
spring_max_snow <- data.frame(
  Year = numeric(),
  Max_Snow_Depth = numeric(),
  Date_of_Max = character()  # Added to track when maximum occurs
)

# 2. DOWNLOAD FUNCTION ---------------------------------------------------------
# Downloads hourly SWE for ONE year. EDIT date_start / date_stop below for the
# window you want (same window is applied to every year).

get_spring_snow <- function(year) {
  # Define date range
  date_start <- paste0(year-1, "-10-01 00:00") #change these each time according to date. default "-02-01 00:00"
  date_stop <- paste0(year,"-04-01 23:00") #change these each time according to date. default "-05-31 23:00"
  
  #date_start <- paste0(year, "-11-01 00:00") #change these each time according to date. default "-02-01 00:00"
  #date_stop <- paste0(year, "-11-13 23:00") #change these each time according to date. default "-05-31 23:00"
  
  #date_start <- paste0(year, "-10-01 00:00") #change these each time according to date. default "-02-01 00:00"
  #date_stop <- paste0(year, "-11-13 23:00") #change these each time according to date. default "-05-31 23:00"
  
  # Download data using CDownloadS
  snow_data <- KrigR::CDownloadS(
    Variable = "snow_depth_water_equivalent",
    DataSet = "reanalysis-era5-land",  # ERA5-Land dataset
    Type = NA,  # Not needed for ERA5-Land
    DateStart = date_start,
    DateStop = date_stop,
    TZone = "UTC",
    TResolution = "day",  # aggregate the hourly download to daily (CDS still sends all 24 hours)
    TStep = 1,  # 1-day steps
    FUN = "max",  # daily MAX - seasonal max is identical to using raw hourly values. Must be a function, "none" fails here
    Extent = study_extent,
    Dir = getwd(),
    FileName = paste0("snow_depth_", file, year),
    FileExtension = ".nc",
    API_User = api_user,  # CDS e-mail, from .Renviron (section 1b)
    API_Key = api_key,    # CDS API key, from .Renviron (section 1b)
    verbose = TRUE
  )
  
  return(snow_data)
}

# 3. DOWNLOAD LOOP (one .nc file per year - slow) ------------------------------
# Files are saved to the working directory: getwd()
#setwd("C:/Users/jad_saade/Desktop/Other Projects and Tasks/MTS presentation - Nov 2026/MTS Plots/Snow Plots")
getwd()

setwd("C:/Users/jad_saade/Desktop/Other Projects and Tasks/MTS presentation - Nov 2026/MTS Plots/downloaded_nc_files/nc - Oct1-April1")

for(year in 1995:2026) {
  tryCatch({
    cat(sprintf("\nProcessing year %d...\n", year))
    
    # Get spring snow data for the year
    snow_data <- get_spring_snow(year)
    
  }, error = function(e) {
    message(sprintf("Error processing year %d: %s", year, e$message))
    # KrigR names every raw download TEMP_<variable>_00001 and re-uses an existing one
    # instead of downloading. Delete it after a failure, otherwise the NEXT year silently
    # loads THIS year's data.
    unlink(list.files(getwd(), pattern = "^TEMP_", full.names = TRUE))
  })
}

# 4. COMBINE .nc FILES -> PER-POINT MAX -> WIDE CSV ----------------------------

combined_max_snow <- NULL

## 4a. Loop over years: extract, clean, take max, join ----
for (year in 1995:2026) {
  tryCatch({
    cat(sprintf("\nProcessing year %d...\n", year))

    nc_file <- sprintf(paste0("snow_depth_", file, "%d.nc"), year)
    if (!file.exists(nc_file)) stop("NetCDF file not found: ", file.path(getwd(), nc_file))
    #if (!file.exists(nc_file)) stop("NetCDF file not found.")

    # loads the whole .nc file as one object holding many layers, 
    # and each time step stays its own separate layer
    snow_data <- terra::rast(nc_file) # So if the file has 365 daily maps, snow_data is a single raster with 365 layers

    # Confirm dimensions
    cat(sprintf("  → Snow data has %d layers (time steps)\n", terra::nlyr(snow_data)))

    # Generate grid of coordinates
    # create evenly-spaced grid points by the lat/lon/interval you specify; overlays this grid over the raster
    lat_seq <- seq(lat_min, lat_max, by = interval)
    lon_seq <- seq(long_min, long_max, by = interval)
    coord_grid <- expand.grid(lon = lon_seq, lat = lat_seq)
    
    points_vect <- terra::vect(coord_grid, geom = c("lon", "lat"), crs = terra::crs(snow_data))

    # extract the snow value of these grid points
    point_values <- terra::extract(snow_data, points_vect)[, -1]  # drop ID col
    
    # Diagnostic check on extraction
    if (ncol(point_values) != terra::nlyr(snow_data)) {
      stop("Mismatch between extracted columns and raster layers.")
    }
    
    cat("Raw range:   ", range(point_values, na.rm = TRUE), "\n")
    
    #filtering values
    FILL <- -1.175494e+38 #.nc file fill value
    vals_clean <- point_values
    vals_clean[vals_clean <= -1e30] <- NA          # remove fill
    vals_clean[vals_clean == 10] <- NA             # glacier flag - https://forum.ecmwf.int/t/runoff-component-of-glaciers-melts-in-era5/1209
    # ERA5-Land specifies 10 m of snow depth for areas where there is snow
    vals_clean[vals_clean < 0 & abs(vals_clean) < 1e-12] <- 0  # clamp underflow
    vals_clean[vals_clean < 0 | vals_clean > 10] <- NA         # physical bounds - subjectively filtered; anything below 0 or above 10, which isn't physically plausible
    
    cat("Clean range: ", range(vals_clean, na.rm = TRUE), "\n")
    
    # Compute per-point max over time
    point_max <- apply(vals_clean, 1, max, na.rm = TRUE)

    # Compute max across time (each row = a point)
    point_max <- apply(vals_clean, 1, max, na.rm = TRUE)

    # Replace Inf values
    inf_count <- sum(is.infinite(point_max))
    if (inf_count > 0) cat(sprintf(" Found %d Inf values. Replacing with NA...\n", inf_count))
    point_max[is.infinite(point_max)] <- NA

    # Check summary of values
    cat("  → Max snow depth summary:\n")
    print(summary(point_max))

    # Sanity check: are all values NA or zero?
    if (all(is.na(point_max))) warning("All point max values are NA for year ", year)
    if (all(point_max == 0, na.rm = TRUE)) warning("All point max values are zero for year ", year)
    if (length(unique(na.omit(point_max))) == 1) warning("All point max values are identical for year ", year)

    # Build tibble for this year
    year_df <- dplyr::tibble(
      lon = coord_grid$lon,
      lat = coord_grid$lat,
      !!paste0("Snow_", year) := point_max
    )

    # Merge into wide format
    if (is.null(combined_max_snow)) {
      combined_max_snow <- year_df
    } else {
      combined_max_snow <- full_join(combined_max_snow, year_df, by = c("lon", "lat"))
    }

    terra::tmpFiles(remove = TRUE)
    gc()

  }, error = function(e) {
    message(sprintf("❌ Error processing year %d: %s", year, e$message))
  })
}

## 4b. Save CSV (input for ERA5_snow_mapping.R) ----
write.csv(combined_max_snow, (paste0(user,"/Desktop/Other Projects and Tasks/MTS presentation - Nov 2026/MTS Plots Oct 1_April1/", file, "_combined_max_snow.csv")))


# ==============================================================================
# 5. SPRING ONLY: MERGE FEB MAX WITH MAR-MAY MAX -------------------------------
#    STOP HERE for any other window (e.g. Oct/Nov). Only run this section when
#    you have both feb_max__combined_max_snow.csv and
#    combined_max_snow_march_may.csv.
# ==============================================================================

#combining february max snow and march 1 - May 31st march snow
#replace max snow values in march 1-may 31 data if the february value is higher

## 5a. Read CSVs ----

combined_max_snow <-  read.csv(paste0(user,"/Desktop/Other Projects and Tasks/MTS presentation - Nov 2026/MTS Plots_Oct310Nov15/", file, "_combined_max_snow.csv"))%>%
  dplyr::select(-c(X))

## 5b. Pivot to long format ----

combined_max_snow <- combined_max_snow %>%
  tidyr::pivot_longer(cols = dplyr::starts_with("Snow_") & !dplyr::matches("Snow_Avg"),
                      names_to = "sd_year",
                      names_prefix = "Snow_",
                      values_to = "sd") %>%
  dplyr::rename(Latitude = lat,
                Longitude = lon) 

combined_max_snow <- combined_max_snow %>%
  dplyr::select(Latitude, Longitude, sd, sd_year)

## 5c. Clip to Mackenzie River Basin ----
proj <- '+proj=longlat +datum=WGS84'

combined_max_snow_sf <- sf::st_as_sf(combined_max_snow, coords = c("Longitude", "Latitude"), crs = proj)

Mack <- sf::st_read(paste0(user, "/Documents/R_Scripts/Packages/snow/data/Shapefiles/MackenzieRiverBasin_FDA.shp"),
                    layer = "MackenzieRiverBasin_FDA")
Mack <- sf::st_transform(Mack, sp::CRS(proj)) # Change the projection
Mack <- sf::st_zm(Mack)
combined_max_snow_sf <- sf::st_intersection(combined_max_snow_sf, Mack)

## 5d. Helper functions ----
#update march_may max where february max is higher

add_coords <- function(x) {
  xy <- sf::st_coordinates(x)
  x %>%
    sf::st_drop_geometry() %>%
    mutate(
      Longitude = xy[, 1],
      Latitude  = xy[, 2]
    )
}

round_key <- function(x, digits = 4) round(x, digits)

# Extract coords + standardize keys

safe_max <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else max(x)
}

## 5e. Extract coordinates + round join keys ----
df <- add_coords(combined_max_snow_sf) %>%
  mutate(
    Longitude = round_key(Longitude, 4),
    Latitude  = round_key(Latitude, 4),
    year      = as.integer(sd_year),
    sd_all    = sd
  ) %>%
  select(Longitude, Latitude, year, sd_all)


## 5f. De-duplicate (st_intersection can replicate boundary points) ----

df <- df %>%
  group_by(Longitude, Latitude, year) %>%
  summarise(sd_all = safe_max(sd_all), .groups = "drop")


## 5g. Join + replace where February is higher ----
# Keep the March–May grid as the "base" and update it.

df_updated <- df %>%
  left_join(df, by = c("Longitude", "Latitude", "year")) %>%
  mutate(
    sd_updated = case_when(
      !is.na(sd_all) & !is.na(sd_mm) & sd_all > sd_mm ~ sd_all,
      TRUE ~ sd_mm
    ),
    was_replaced = !is.na(sd_all) & !is.na(sd_mm) & (sd_all > sd_mm),
    diff_added = if_else(was_replaced, sd_all - sd_mm, 0)
  )

## 5h. QA summaries ----

qa_overall <- mm_updated %>%
  summarise(
    n_total = n(),
    n_matched_all = sum(!is.na(sd_all)),
    n_replaced = sum(was_replaced, na.rm = TRUE),
    replaced_pct_of_total = 100 * n_replaced / n_total,
    added_mean = mean(diff_added[was_replaced], na.rm = TRUE),
    added_median = median(diff_added[was_replaced], na.rm = TRUE),
    added_max = max(diff_added[was_replaced], na.rm = TRUE)
  )

qa_by_year <- mm_updated %>%
  group_by(year) %>%
  summarise(
    n_total = n(),
    n_replaced = sum(was_replaced, na.rm = TRUE),
    replaced_pct = 100 * n_replaced / n_total,
    added_mean = mean(diff_added[was_replaced], na.rm = TRUE),
    added_max = max(diff_added[was_replaced], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year)

print(qa_overall)
print(head(qa_by_year, 10))

## 5i. Save merged spring CSV ----
write.csv(mm_updated, paste0(getwd(), "/ERA5_updatedfeb_may.csv"))
