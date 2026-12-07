# =============================================================================
# 8. WSC GAUGE PHOTOS - NUPOINT CAMERAS
# =============================================================================
# Downloads the newest camera photos for a list of WSC gauges from the NuPoint
# photo viewer (pvs.nupointsystems.com) and keeps an index of every photo
# (time, temperature, battery, trigger, location).
#
# Gauge list = the same gauges as 4_Daily_WL_Status.R / 3_Bulletin_Hydro.R,
# by subbasin (section 2). Each gauge needs its NuPoint "pass" token: the
# viewer does not take the station number, only this token. A gauge with
# pass = NA is skipped (listed at the end of the run), so fill in tokens as
# you find them. To find one: open the gauge's photo viewer in a browser,
# open the developer tools (F12) > Network, and copy the value after
# "pass=" from the "photo-slider-by-nsn" request (keep it URL-encoded).
#
# Run daily, by hand or with Run_8_WSC_Gauge_Photos.bat (Task Scheduler).
# Photos already on disk are not downloaded again, so each run only fetches
# the new ones.
#
# Outputs: Documents/NT_Hydrology/Figures/WSC_Gauge_Photos/
#   <station>/<photo>.jpg     - every photo downloaded so far
#   <station>/<station>_index.csv - one row per photo (new rows appended)
#   latest/<station>_<name>.jpg   - newest photo of each gauge (replaced each run)
#   run_summary_<date>.csv        - per-gauge result of today's run
# =============================================================================

cat("Starting WSC gauge photos...\n")
start_time <- Sys.time()

library(httr2)
library(rvest)
library(stringr)
library(fs)

# 1. SETTINGS ------------------------------------------------------------------

user     <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
out_root <- paste0(user, "NT_Hydrology/Figures/WSC_Gauge_Photos/")

photo_total <- 100  # newest N photos asked for per gauge (daily runs only need a few)
days_back   <- 7    # only download photos from the last N days (NA = all returned)

# Include the gauges outside the Mackenzie Basin (Dubawnt, Coppermine, ...)?
include_outside_basin <- TRUE

# 2. GAUGES --------------------------------------------------------------------
# "station" = "pass token". NA = no token yet (skipped).
# Same order and grouping as 4_Daily_WL_Status.R.

gauges_by_subbasin <- list(
  "Slave River" = c(
    "07KC001" = "%F3uq%2C%F7%85cW%03%08%1DZ%05%00",      # PEACE RIVER AT PEACE POINT [AB]
    "07DA001" = NA,                                      # ATHABASCA RIVER BELOW FORT MCMURRAY [AB]
    "07DD001" = NA,                                      # ATHABASCA RIVER NEAR OLD FORT [AB]
    "07NB001" = "%F3uq%2C%F7%85cW%03%28m%0C%00"          # SLAVE RIVER AT FITZGERALD
  ),
  "Hay River" = c(
    "07OB008" = "%F3uq%2C%F7%85c%D7%2A0%9D%95%5C%01%00", # HAY RIVER NEAR ALBERTA_NWT BOUNDARY
    "07OB001" = "%F3uq%2C%F7%85cW%03%28m%0A%00",         # HAY RIVER NEAR HAY RIVER
    "07OB002" = NA                                       # GREAT SLAVE LAKE AT HAY RIVER
  ),
  "Taltson River" = c(
    "07QC002" = NA,                                      # TAZIN LAKE NEAR OUTLET
    "07QC007" = NA,                                      # TAZIN RIVER NEAR THE MOUTH
    "07QD007" = "%F3uq%2C%F7%85cW%03%08%EDi%00%00"       # TALTSON RIVER BELOW HYDRO DAM
  ),
  "Great Slave Lake tributaries" = c(
    "07RD001" = NA,                                      # LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE
    "07SA002" = NA,                                      # SNARE RIVER BELOW GHOST RIVER
    "07SC004" = NA,                                      # HOARFROST RIVER NEAR THE MOUTH
    "07TA001" = NA                                       # LA MARTRE RIVER BELOW OUTLET OF LAC LA MARTRE
  ),
  "Yellowknife area" = c(
    "07SB010" = NA,                                      # CAMERON RIVER BELOW REID LAKE
    "07SB017" = NA,                                      # PRELUDE LAKE NEAR YELLOWKNIFE
    "07SB014" = NA,                                      # PROSPEROUS LAKE NEAR MCKEEKAN BAY
    "07SB002" = NA,                                      # YELLOWKNIFE RIVER AT OUTLET OF PROSPEROUS LAKE
    "07SB001" = NA                                       # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
  ),
  "Liard River" = c(
    "10EB001" = NA,                                      # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
    "10ED001" = "%F3uq%2C%F7%85cW%03%08%EDi%0C%00",      # LIARD RIVER AT FORT LIARD
    "10ED002" = "%F3uq%2C%F7%85cW%03%08%ED%5B%01%00"     # LIARD RIVER NEAR THE MOUTH
  ),
  "Dehcho tributaries" = c(
    "10GA001" = NA,                                      # ROOT RIVER NEAR THE MOUTH
    "10HA004" = NA,                                      # KEELE RIVER ABOVE TWITYA RIVER
    "10HB005" = NA,                                      # REDSTONE RIVER 63KM ABOVE THE MOUTH
    "10KB001" = NA, # CARCAJOU RIVER BELOW IMPERIAL RIVER
    "10KC001" = NA  # MOUNTAIN RIVER BELOW CAMBRIAN CREEK
  ),
  "Great Bear" = c(
    "10JA002" = NA, # CAMSELL RIVER AT OUTLET OF CLUT LAKE
    "10JD002" = NA, # WHITEFISH RIVER NEAR THE MOUTH
    "10JE002" = NA, # GREAT BEAR LAKE AT HORNBY BAY
    "10JC003" = NA  # GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE
  ),
  "Mackenzie mainstem, Peel and Delta" = c(
    "10FB006" = "%F3uq%2C%F7%85cW%03%08%EDY%05%00", # MACKENZIE RIVER AT STRONG POINT
    "10FB007" = "%F3uq%2C%F7%85c%D7%2A0%5D%15i%02%00", # MACKENZIE RIVER AT JEAN MARIE RIVER
    "10GC001" = "%F3uq%2C%F7%85cW%03%08%EDi%04%00", # MACKENZIE RIVER AT FORT SIMPSON
    "10KA001" = "%F3uq%2C%F7%85cW%03%08%1DZ%0E%00", # MACKENZIE RIVER AT NORMAN WELLS
    "10KD001" = "%F3uq%2C%F7%85c%D7%2A0%9D%15Z%01%00", # MACKENZIE RIVER AT SANS SAULT RAPIDS
    "10LD002" = "%F3uq%2C%F7%85cW%03%08%ED%5B%0E%00", # MACKENZIE RIVER AT FORT GOOD HOPE
    "10LA002" = NA, # ARCTIC RED RIVER NEAR THE MOUTH
    "10LC014" = "%F3uq%2C%F7%85c%D7%2A0%5D%E5X%01%00", # MACKENZIE RIVER AT ARCTIC RED RIVER
    "10MC002" = NA, # PEEL RIVER ABOVE FORT MCPHERSON
    "10LC002" = NA, # MACKENZIE RIVER (EAST CHANNEL) AT INUVIK
    "10ND002" = "%F3uq%2C%F7%85c%D7%2A0%9D%15h%0C%00", # TRAIL VALLEY CREEK NEAR INUVIK
    "10MC003" = "%F3uq%2C%F7%85cW%03%08%EDi%0A%00"  # MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK
    )
)

if (include_outside_basin) {
  gauges_by_subbasin[["Outside the Mackenzie Basin"]] <- c(
    "06KB003" = NA, # DUBAWNT RIVER ABOVE DUBAWNT LAKE
    "10PA001" = "%F3uq%2C%F7%85c%D7%2A0%9D%15j%00%00", # COPPERMINE RIVER BELOW DESTEFFANY LAKE
    "10PB001" = "%F3uq%2C%F7%85c%D7%2A0%9D%95%5C%0E%00", # COPPERMINE RIVER AT OUTLET OF POINT LAKE
    "10PB003" = NA  # POINT LAKE NEAR THE OUTLET
  )
}

# 3. FUNCTIONS -------------------------------------------------------------------

## 3.1 Fetch + parse the photo list for one gauge -----
get_photo_table <- function(pass, nsn, photo_total = 100) {
  url <- sprintf(
    "https://pvs.nupointsystems.com/api/photo-slider-by-nsn?pass=%s&photo_total=%d",
    pass, photo_total
  )
  html <- request(url) |>
    req_user_agent("Mozilla/5.0") |>
    req_retry(max_tries = 3) |>
    req_timeout(60) |>
    req_perform() |>
    resp_body_string()

  a <- read_html(html) |> html_elements('a[data-fancybox="images"]')
  if (!length(a)) return(NULL)

  url_img <- a |> html_attr("href")
  caption <- a |> html_attr("data-caption")
  fname   <- path_file(url_img)

  # timestamp straight from the filename (UTC)
  ts <- str_match(fname, "_(\\d{14})\\.jpg$")[, 2]
  ts <- as.POSIXct(ts, format = "%Y%m%d%H%M%S", tz = "UTC")

  data.frame(
    nsn          = nsn,
    datetime_utc = ts,
    file         = fname,
    url          = url_img,
    temp_c       = as.numeric(str_match(caption, "Temperature:\\s*(-?[\\d.]+)")[, 2]),
    battery_v    = as.numeric(str_match(caption, "Battery\\s*([\\d.]+)V")[, 2]),
    trigger      = str_match(caption, "Trigger:\\s*(\\w+)")[, 2],
    lat          = as.numeric(str_match(caption, "Location:\\s*(-?[\\d.]+),")[, 2]),
    lon          = as.numeric(str_match(caption, "Location:\\s*-?[\\d.]+,\\s*(-?[\\d.]+)")[, 2]),
    stringsAsFactors = FALSE
  )
}

## 3.2 Download photos not already on disk; returns how many were new -----
download_photos <- function(df, dir) {
  dir_create(dir)
  n_new <- 0
  for (i in seq_len(nrow(df))) {
    f <- path(dir, df$file[i])
    if (!file_exists(f)) {
      request(df$url[i]) |> req_user_agent("Mozilla/5.0") |>
        req_retry(max_tries = 3) |> req_timeout(120) |> req_perform(path = f)
      n_new <- n_new + 1
      Sys.sleep(0.3) # polite; these links are often satellite-backed
    }
  }
  n_new
}

## 3.3 Append new rows to the gauge's index (no duplicates) -----
update_index <- function(df, index_file) {
  df$datetime_utc <- format(df$datetime_utc, "%Y-%m-%d %H:%M:%S")
  if (file_exists(index_file)) {
    old <- read.csv(index_file, stringsAsFactors = FALSE, colClasses = "character")
    df  <- rbind(old[, names(df)], df[!df$file %in% old$file, ])
  }
  df <- df[order(df$datetime_utc, decreasing = TRUE), ]
  write.csv(df, index_file, row.names = FALSE)
}

## 3.4 One gauge, start to finish -----
run_gauge <- function(nsn, pass, subbasin) {
  res <- data.frame(station = nsn, subbasin = subbasin, status = "", photos_listed = 0,
                    photos_new = 0, latest_utc = NA_character_, message = "",
                    stringsAsFactors = FALSE)
  if (is.na(pass) || !nzchar(pass)) {
    res$status <- "no token"
    return(res)
  }
  tryCatch({
    df <- get_photo_table(pass, nsn, photo_total)
    if (is.null(df) || !nrow(df)) {
      res$status <- "no photos"
      return(res)
    }
    if (!is.na(days_back)) {
      keep <- !is.na(df$datetime_utc) &
        df$datetime_utc >= as.POSIXct(Sys.time(), tz = "UTC") - days_back * 86400
      df <- df[keep, ]
    }
    res$photos_listed <- nrow(df)
    if (!nrow(df)) {
      res$status <- paste0("no photos in last ", days_back, " days")
      return(res)
    }

    dir <- path(out_root, nsn)
    res$photos_new <- download_photos(df, dir)
    update_index(df, path(dir, paste0(nsn, "_index.csv")))

    newest <- df[which.max(df$datetime_utc), ]
    res$latest_utc <- format(newest$datetime_utc, "%Y-%m-%d %H:%M")
    latest_dir <- path(out_root, "latest"); dir_create(latest_dir)
    old_latest <- dir_ls(latest_dir, regexp = paste0("/", nsn, "_[^/]*$"))
    file_delete(old_latest)
    file_copy(path(dir, newest$file), path(latest_dir, paste0(nsn, "_", newest$file)))

    res$status <- "OK"
    res
  }, error = function(e) {
    res$status  <- "ERROR"
    res$message <- conditionMessage(e)
    cat("ERROR [", nsn, "] :", conditionMessage(e), "\n")
    res
  })
}

# 4. RUN -------------------------------------------------------------------------

dir_create(out_root)
gauges <- unlist(unname(gauges_by_subbasin))
subbasin_of <- rep(names(gauges_by_subbasin), lengths(gauges_by_subbasin))

results <- vector("list", length(gauges))
for (i in seq_along(gauges)) {
  nsn <- names(gauges)[i]
  results[[i]] <- run_gauge(nsn, gauges[[i]], subbasin_of[i])
  r <- results[[i]]
  if (r$status != "no token") {
    cat(sprintf("  %s  %-28s %s  (%d new of %d, latest %s UTC)\n", nsn, r$subbasin, r$status,
                r$photos_new, r$photos_listed, ifelse(is.na(r$latest_utc), "-", r$latest_utc)))
  }
}
results <- do.call(rbind, results)

summary_file <- path(out_root, paste0("run_summary_", Sys.Date(), ".csv"))
write.csv(results, summary_file, row.names = FALSE)

no_token <- results$station[results$status == "no token"]
failed   <- results$station[results$status == "ERROR"]
cat("\nGauges with a token:", sum(results$status != "no token"), "of", nrow(results), "\n")
cat("New photos downloaded:", sum(results$photos_new), "\n")
if (length(no_token)) cat("No token yet (skipped):", paste(no_token, collapse = ", "), "\n")
if (length(failed))   cat("Failed:", paste(failed, collapse = ", "), "\n")
cat("Summary:", summary_file, "\n")

# 5. RUN TIME ------------------------------------------------------------------------
elapsed_secs <- round(as.numeric(Sys.time() - start_time, units = "secs"))
cat(sprintf("WSC gauge photos done in %02d:%02d (MM:SS). Files saved in: %s\n",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60), out_root))

# exit code 1 if every gauge that has a token failed (so Task Scheduler shows it)
tried <- results$status != "no token"
if (!interactive() && any(tried) && all(results$status[tried] == "ERROR")) quit(status = 1)
