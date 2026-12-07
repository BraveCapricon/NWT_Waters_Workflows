# =============================================================================
# 4. DAILY WATER LEVEL STATUS - MACKENZIE RIVER BASIN
# =============================================================================
# Builds the freshet water level status tables and emails them. Columns:
#   Station (ID) | Current Level | Level 1 Day Ago | Level 3 Days Ago |
#   Level 7 Days Ago | Historical Peak (date) | <last year> Level on the Same Date
# Each level is shown with its percentile and range for that calendar date,
# e.g. "3.45 (82nd percentile, Above Average)", blue above / red below average
# (freshet::WL_status_html() / WL_status_flextable() with layout = "levels").
# Percentiles use each station's full period of record up to hist_end (current
# year - 2); the period and record length are shown under each station name.
#
# Summary list at the top of the email: stations by range (well above average
# ... well below average), stations that changed more than 0.5 m and more than
# 10/15/20/25/30 percentiles in 24 h (blue = rising, red = falling), stations
# with no recent reading and stations with no data.
#
#   Table 1 - Basin summary: key gauges, 1-2 per main subbasin
#   Table 2 - Detailed: every Mackenzie Basin gauge from 3_Bulletin_Hydro.R,
#             grouped by subbasin
#
# Independent of workflows 1-3: run daily on its own, by hand or with
# Run_4_Daily_WL_Status.bat (Task Scheduler). Runtime ~5-10 min.
#
# Outputs: Documents/NT_Hydrology/Figures/WL_Status/<today>/
#   WL_Status_<date>_<time>.html  - the email body (opens in any browser)
#   WL_Status_<date>_<time>.docx  - the same tables in Word
#
# Email: sent through Outlook on this computer (freshet::send_outlook_email()).
# Outlook must be installed and the user logged in. Gmail's mail servers are
# blocked on the GNWT network, so SMTP packages (emayili, blastula) do not work.
# =============================================================================

cat("Starting water level status...\n")
start_time <- Sys.time()
if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf

library(freshet) # also installs/loads hydroclim and nwtclimate

# tidyhydat::download_hydat() # use when the HYDAT version needs updating

# 1. SETTINGS ------------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

out_root  <- paste0(user, "NT_Hydrology/Figures/WL_Status/")
save_path <- paste0(out_root, Sys.Date())

# Email
send_email  <- TRUE
email_to    <- c("jad_saade@gov.nt.ca", "nwtwaters@gov.nt.ca") # add more addresses to this vector
email_cc    <- NULL # e.g. c("Anna_Coles@gov.nt.ca", "Benjamin_Fisher@gov.nt.ca")
attach_docx <- TRUE # attach the Word version of the tables
email_on_error <- TRUE # send a short "failed" email if the run stops with an error

# Include the gauges outside the Mackenzie Basin (Dubawnt, Coppermine, ...)?
include_outside_basin <- TRUE

# Historical percentiles: each station's full period of record, ending
# hist_end (final HYDAT data are ~2 years behind the current year)
hist_end <- as.numeric(format(Sys.Date(), "%Y")) - 2

# Percentile-change thresholds (24 h) listed at the top of the email
pct_change_breaks <- c(10, 15, 20, 25, 30)

# 2. STATIONS ------------------------------------------------------------------

## 2.1 Detailed list, by subbasin (same order as 3_Bulletin_Hydro.R) -----
stations_by_subbasin <- list(
  "Slave River" = c(
    "07KC001", # PEACE RIVER AT PEACE POINT [AB]
    "07DA001", # ATHABASCA RIVER BELOW FORT MCMURRAY [AB]
    "07DD001", # ATHABASCA RIVER NEAR OLD FORT [AB]
    "07NB001"  # SLAVE RIVER AT FITZGERALD
  ),
  "Hay River" = c(
    "07OB008", # HAY RIVER NEAR ALBERTA_NWT BOUNDARY
    "07OB001", # HAY RIVER NEAR HAY RIVER
    "07OB002"  # GREAT SLAVE LAKE AT HAY RIVER
  ),
  "Taltson River" = c(
    "07QC002", # TAZIN LAKE NEAR OUTLET
    "07QC007", # TAZIN RIVER NEAR THE MOUTH
    "07QD007"  # TALTSON RIVER BELOW HYDRO DAM
  ),
  "Great Slave Lake tributaries" = c(
    "07RD001", # LOCKHART RIVER AT OUTLET OF ARTILLERY LAKE
    "07SA002", # SNARE RIVER BELOW GHOST RIVER
    "07SC004", # HOARFROST RIVER NEAR THE MOUTH
    "07TA001"  # LA MARTRE RIVER BELOW OUTLET OF LAC LA MARTRE
  ),
  "Yellowknife area" = c(
    "07SB010", # CAMERON RIVER BELOW REID LAKE
    "07SB017", # PRELUDE LAKE NEAR YELLOWKNIFE
    "07SB014", # PROSPEROUS LAKE NEAR MCKEEKAN BAY
    "07SB002", # YELLOWKNIFE RIVER AT OUTLET OF PROSPEROUS LAKE
    "07SB001"  # GREAT SLAVE LAKE AT YELLOWKNIFE BAY
  ),
  "Liard River" = c(
    "10EB001", # SOUTH NAHANNI RIVER ABOVE VIRGINIA FALLS
    "10ED001", # LIARD RIVER AT FORT LIARD
    "10ED002"  # LIARD RIVER NEAR THE MOUTH
  ),
  "Dehcho tributaries" = c(
    "10GA001", # ROOT RIVER NEAR THE MOUTH
    "10HA004", # KEELE RIVER ABOVE TWITYA RIVER
    "10HB005", # REDSTONE RIVER 63KM ABOVE THE MOUTH
    "10KB001", # CARCAJOU RIVER BELOW IMPERIAL RIVER
    "10KC001"  # MOUNTAIN RIVER BELOW CAMBRIAN CREEK
  ),
  "Great Bear" = c(
    "10JA002", # CAMSELL RIVER AT OUTLET OF CLUT LAKE
    "10JD002", # WHITEFISH RIVER NEAR THE MOUTH
    "10JE002", # GREAT BEAR LAKE AT HORNBY BAY
    "10JC003"  # GREAT BEAR RIVER AT OUTLET OF GREAT BEAR LAKE
  ),
  "Mackenzie mainstem, Peel and Delta" = c(
    "10FB006", # MACKENZIE RIVER AT STRONG POINT
    "10GC001", # MACKENZIE RIVER AT FORT SIMPSON
    "10KA001", # MACKENZIE RIVER AT NORMAN WELLS
    "10LD001", # MACKENZIE RIVER AT FORT GOOD HOPE
    "10LA002", # ARCTIC RED RIVER NEAR THE MOUTH
    "10LC014", # MACKENZIE RIVER AT ARCTIC RED RIVER
    "10MC002", # PEEL RIVER ABOVE FORT MCPHERSON
    "10LC002", # MACKENZIE RIVER (EAST CHANNEL) AT INUVIK
    "10MC003"  # MACKENZIE RIVER (PEEL CHANNEL) ABOVE AKLAVIK
  )
)

if (include_outside_basin) {
  stations_by_subbasin[["Outside the Mackenzie Basin"]] <- c(
    "06KB003", # DUBAWNT RIVER ABOVE DUBAWNT LAKE
    "10PA001", # COPPERMINE RIVER BELOW DESTEFFANY LAKE
    "10PA002", # YAMBA RIVER BELOW DARING LAKE
    "10PB003"  # POINT LAKE NEAR THE OUTLET
  )
}

## 2.2 Basin summary: key gauges, 1-2 per main subbasin (moving downstream) -----
summary_stations <- c(
  "07NB001" = "Slave River",                             # Slave River at Fitzgerald
  "07OB001" = "Hay River",                               # Hay River near Hay River
  "07SB001" = "Great Slave Lake at YK",                  # GSL at Yellowknife Bay
  "10ED001" = "Liard River at Fort Liard",               # Liard River at Fort Liard
  "10ED002" = "Liard River near the mouth",              # Liard River near the mouth
  "10GC001" = "Mackenzie mainstem - Ft Simpson",         # Fort Simpson
  "10KA001" = "Mackenzie mainstem - Norman Wells",       # Norman Wells
  "10LD001" = "Mackenzie mainstem at Ft Good Hope",      # Fort Good Hope
  "10JE002" = "Great Bear Lake",                         # Great Bear Lake
  "10MC002" = "Peel River above Ft McPherson",           # Peel River above Fort McPherson
  "10LC014" = "Mackenzie River at Arctic Red",           # Mackenzie at Arctic Red River
  "10LC002" = "Mackenzie Delta - East Channel (Inuvik)", # East Channel at Inuvik
  "10MC003" = "Mackenzie Delta - Peel Channel (Aklavik)" # Peel Channel above Aklavik
)

all_stations <- unique(c(unlist(stations_by_subbasin, use.names = FALSE), names(summary_stations)))

# 3. RUN -------------------------------------------------------------------------

dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
stamp     <- format(Sys.time(), "%Y-%m-%d_%H%M")
html_file <- file.path(save_path, paste0("WL_Status_", stamp, ".html"))
docx_file <- file.path(save_path, paste0("WL_Status_", stamp, ".docx"))

run_wl_status <- function() {

  ## 3.1 Data (downloaded once for every station) -----
  # hist_years = NULL: percentiles from each station's full record up to hist_end
  wl <- freshet::WL_status_data(all_stations, hist_years = NULL, hist_end = hist_end)
  missing <- attr(wl, "missing_stations")

  subbasin_of <- stack(stations_by_subbasin)
  wl_detail <- base::merge(wl, data.frame(STATION_NUMBER = subbasin_of$values,
                                    Subbasin = as.character(subbasin_of$ind)),
                     by = "STATION_NUMBER", sort = FALSE)
  wl_detail <- wl_detail[order(match(wl_detail$STATION_NUMBER, subbasin_of$values)), ]

  wl_summary <- wl[wl$STATION_NUMBER %in% names(summary_stations), ]
  wl_summary$Subbasin <- unname(summary_stations[wl_summary$STATION_NUMBER])
  wl_summary <- wl_summary[order(match(wl_summary$STATION_NUMBER, names(summary_stations))), ]

  # keep the attributes (header labels) after subsetting
  for (a in c("prev_year", "hist_years", "hist_end")) {
    attr(wl_detail, a)  <- attr(wl, a)
    attr(wl_summary, a) <- attr(wl, a)
  }

  ## 3.2 Headline lists -----
  ctx <- wl$Historical_Context
  well_above <- wl$Station[ctx %in% c("High", "Very High", "Record High")]
  above      <- wl$Station[ctx %in% "Above Average"]
  average    <- wl$Station[ctx %in% "Average"]
  below      <- wl$Station[ctx %in% "Below Average"]
  well_below <- wl$Station[ctx %in% c("Low", "Very Low", "Record Low")]
  big   <- wl$Station[!is.na(wl$Change_24hr) & abs(wl$Change_24hr) > 0.5]
  stale <- wl$Station[is.na(wl$Current_Level)]

  # Stations with no data: name (ID) from HYDAT, ID only if not found
  missing_lbl <- missing
  if (length(missing)) {
    nm <- tryCatch(tidyhydat::hy_stations(station_number = missing), error = function(e) NULL)
    if (!is.null(nm) && nrow(nm)) {
      found <- match(missing, nm$STATION_NUMBER)
      missing_lbl <- ifelse(is.na(found), missing,
                            paste0(freshet:::title_case_name(nm$STATION_NAME[found]), " (", missing, ")"))
    }
  }

  # 24 h change in percentile (current percentile - percentile 1 day ago, each
  # against its own calendar date). Each station is listed once, in the
  # highest band it reaches: >30, 25-30, 20-25, 15-20, 10-15 percentiles.
  pct_chg <- wl$Current_Percentile - wl$Percentile_1d_ago
  pct_band <- findInterval(abs(pct_chg), pct_change_breaks, left.open = TRUE)
  pct_item <- function(i) {
    colr <- if (pct_chg[i] > 0) "#1F5FBF" else "#C00000" # blue rising, red falling
    paste0("<span style='color:", colr, ";'>", htmltools::htmlEscape(wl$Station[i]),
           " (", sprintf("%+d", as.integer(round(pct_chg[i]))), ")</span>")
  }

  li <- function(label, x, escape = TRUE) {
    if (escape) x <- htmltools::htmlEscape(x)
    if (length(x)) paste0("<li><b>", htmltools::htmlEscape(label), " (", length(x), "):</b> ",
                          paste(x, collapse = "; "), "</li>")
    else paste0("<li><b>", htmltools::htmlEscape(label), ":</b> none</li>")
  }
  pct_lis <- vapply(rev(seq_along(pct_change_breaks)), function(b) {
    idx <- which(!is.na(pct_band) & pct_band == b)
    idx <- idx[order(-abs(pct_chg[idx]))]
    upper <- if (b < length(pct_change_breaks)) paste0(", up to ", pct_change_breaks[b + 1]) else ""
    li(paste0("Changed more than ", pct_change_breaks[b], " percentiles in 24 h", upper),
       vapply(idx, pct_item, character(1)), escape = FALSE)
  }, character(1))

  headline <- paste0(
    "<ul style='font-family:Segoe UI,Arial,sans-serif;font-size:13px;margin:6px 0 14px 0;'>",
    li("Well Above Average (>90th percentile)", well_above),
    li("Above Average (>75th and <90th percentile)", above),
    li("Average (between 25th and 75th percentiles)", average),
    li("Below Average (<25th and >10th percentile)", below),
    li("Well Below Average (<10th percentile)", well_below),
    li("Changed more than 0.5 m in 24 h", big),
    paste(pct_lis, collapse = ""),
    li("No reading in the last 24 h", stale),
    if (length(missing)) li("No data returned", missing_lbl) else "",
    "</ul>",
    "<div style='font-family:Segoe UI,Arial,sans-serif;font-size:11px;color:#555;margin:-8px 0 14px 0;'>",
    "Percentile change: current percentile minus the percentile 1 day ago; ",
    "<span style='color:#1F5FBF;'>blue = rising</span>, <span style='color:#C00000;'>red = falling</span>.</div>"
  )

  ## 3.3 HTML (email body + saved file) -----
  run_time <- format(Sys.time(), "%B %d, %Y %H:%M")
  html <- paste0(
    "<!DOCTYPE html><html><head><meta charset='utf-8'>",
    "<title>Water Level Status ", Sys.Date(), "</title></head>",
    "<body style='font-family:Segoe UI,Arial,sans-serif;color:#222;'>",
    "<h2 style='margin:0 0 4px 0;'>Mackenzie River Basin - Water Level Status</h2>",
    "<div style='font-size:13px;color:#555;'>Generated ", run_time,
    " &middot; real-time data are provisional (ECCC/WSC)</div>",
    headline,
    freshet::WL_status_html(wl_summary, group_col = "Subbasin",
                   title = "1. Basin summary", subtitle = "Key gauges in each main subbasin",
                   footnote = FALSE, layout = "levels"),
    "<br><br>",
    freshet::WL_status_html(wl_detail, group_col = "Subbasin",
                   title = "2. Detailed status by subbasin",
                   subtitle = "All Mackenzie Basin gauges in the monthly bulletin",
                   layout = "levels"),
    "</body></html>"
  )
  writeLines(enc2utf8(html), html_file, useBytes = TRUE)
  cat("Saved:", html_file, "\n")

  ## 3.4 Word version -----
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, paste("Mackenzie River Basin - Water Level Status,", run_time), style = "heading 1")
  doc <- officer::body_add_par(doc, "1. Basin summary", style = "heading 2")
  doc <- flextable::body_add_flextable(doc, freshet::WL_status_flextable(wl_summary, layout = "levels"))
  doc <- officer::body_add_par(doc, "2. Detailed status by subbasin", style = "heading 2")
  for (sb in names(stations_by_subbasin)) {
    part <- wl_detail[wl_detail$Subbasin == sb, ]
    if (!nrow(part)) next
    for (a in c("prev_year", "hist_years", "hist_end")) attr(part, a) <- attr(wl, a)
    doc <- officer::body_add_par(doc, sb, style = "heading 3")
    doc <- flextable::body_add_flextable(doc, freshet::WL_status_flextable(part, layout = "levels"))
  }
  print(doc, target = docx_file)
  cat("Saved:", docx_file, "\n")

  ## 3.5 Email -----
  if (send_email) {
    freshet::send_outlook_email(
      to = email_to, cc = email_cc,
      subject = paste0("Water Level Status - Mackenzie Basin - ", format(Sys.Date(), "%b %d, %Y"),
                       if (length(well_above)) paste0(" (", length(well_above), " well above average)") else ""),
      html_body = html,
      attachments = if (attach_docx) docx_file else NULL
    )
  }

  invisible(wl)
}

wl <- tryCatch(run_wl_status(), error = function(e) {
  cat("ERROR [ WL status ] :", conditionMessage(e), "\n")
  if (send_email && email_on_error) {
    try(freshet::send_outlook_email(
      to = email_to,
      subject = paste0("FAILED: Water Level Status - ", format(Sys.Date(), "%b %d, %Y")),
      html_body = paste0("<p>The daily water level status run failed on ", Sys.time(), ":</p><pre>",
                         conditionMessage(e), "</pre><p>See the log in Workflows/logs.</p>")
    ))
  }
  if (!interactive()) quit(status = 1)
  NULL
})

# 4. RUN TIME ------------------------------------------------------------------------
elapsed_secs <- round(as.numeric(Sys.time() - start_time, units = "secs"))
cat(sprintf("Water level status done in %02d:%02d (MM:SS). Files saved in: %s\n",
            as.integer(elapsed_secs %/% 60), as.integer(elapsed_secs %% 60), save_path))
