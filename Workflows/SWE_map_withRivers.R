# =============================================================================
# 8a. SWE MAP WITH RIVERS - ERA5-Land SWE % of normal + river lines and names
# =============================================================================
# Same map as "7. SWE_maps.R" (section 4), with the main rivers of the
# Mackenzie River Basin drawn on top and their names on the rivers. Saves the
# .png + .html in the SWE Maps folder and emails them through Outlook.
#
# Reads the per-point SWE table made by "7. SWE_maps.R":
#   Workflows/data/swe maps/<window>/<window>_combined_max_snow.csv (the newest)
# so it does not download anything itself.
#
# RUN
#   Run_8a_SWE_Map_withRivers.bat [date | start end] [auto]
#       = cleans old files, runs "7. SWE_maps.R" (download + table, no email),
#         then this script (map with rivers + email). Same dates as Run_7.
#   Or in RStudio, after a SWE run: run the whole file (map in the Viewer;
#   set send_email <- FALSE to only look at it).
#
# Rivers: Natural Earth 1:10m (rnaturalearth), saved once in
# Workflows/data/naturalearth/. A river in the world layer is taken from there
# (one main line, no Mackenzie Delta channels); the North America layer adds
# the rivers the world layer does not have (Hay, Peel, ...). River names: see
# test_rnaturalearth_rivers.R section 4.
#
# Outputs: Documents/NT_Hydrology/Figures/Monthly_Bulletins/<today>/SWE Maps/
#   map_MRB_<window>_<winter>_rivers.png / .html
# =============================================================================

cat("Starting SWE map with rivers...\n")
start_time <- Sys.time()
if (!interactive()) grDevices::pdf(NULL) # scheduled run: no Rplots.pdf

library(snow.nwt)
library(sf)
library(leaflet)
sf_use_s2(FALSE) # planar geometry: avoids s2 errors when clipping

# 1. SETTINGS ------------------------------------------------------------------

## 1a. Rivers ----
rivers_wanted <- c("Mackenzie", "Slave", "Peace", "Athabasca", "Liard",
                   "Hay", "Peel", "Great Bear", "Arctic Red", "South Nahanni")
river_col     <- "#2b7bba"           # one blue for the river lines and names
river_weight  <- 2                   # line width (pixels)
label_at      <- c(Mackenzie = 0.35) # where each name sits along its river (0-1, default 0.5)

## 1b. Map - same as "7. SWE_maps.R" section 1 ----
normal_start  <- 1995
normal_end    <- 2025
basemap       <- "carto"   # see hydroclim::basemap_options()
show_borders  <- TRUE      # province/territory borders
bounds        <- c(-150, 49, -98, 70)
img_width     <- 1000      # PNG = width x zoom by height x zoom (3000 x 2490)
img_height    <- 830
img_zoom      <- 3
webshot_delay <- 15        # seconds to let basemap tiles load

## 1c. Email (through Outlook on this computer) ----
send_email    <- TRUE
email_to      <- c("jad_saade@gov.nt.ca")  # add more, e.g. "nwtwaters@gov.nt.ca"
email_cc      <- NULL
email_subject <- "Mackenzie River Basin SWE map with rivers"
max_attach_mb <- 15        # if the .png + .html are bigger than this, only the .png is attached

## 1d. Folders ----
user     <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
swe_dir  <- paste0(user, "NWT_Waters_Scripts/Workflows/data/swe maps/")
mrb_file <- paste0(user, "Shapefiles/MackenzieRiverBasin_FDA.shp")
ne_dir   <- paste0(user, "NWT_Waters_Scripts/Workflows/data/naturalearth") # river download cache
map_dir  <- paste0(user, "NT_Hydrology/Figures/Monthly_Bulletins/", Sys.Date(), "/SWE Maps/")

run_map <- function() {

  # 2. SWE TABLE FROM "7. SWE_maps.R" ---------------------------------------------

  csvs <- list.files(swe_dir, pattern = "_combined_max_snow\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(csvs)) stop("No SWE table in ", swe_dir, " - run Run_7_SWE_Maps.bat or Run_8a first.")
  csv_file <- csvs[which.max(file.mtime(csvs))]
  window   <- basename(dirname(csv_file))                    # e.g. Snapshot_Nov26 or Oct1_Nov26
  cat("SWE table:", csv_file, "\n")
  if (as.Date(file.mtime(csv_file)) < Sys.Date()) {
    warning("The SWE table is from ", as.Date(file.mtime(csv_file)), ", not today.", call. = FALSE)
  }
  swe <- read.csv(csv_file)

  current_year <- max(as.integer(sub("Snow_", "", grep("^Snow_\\d{4}$", names(swe), value = TRUE))))
  normal_end   <- min(normal_end, current_year - 1)

  # Dates from the window name: "Snapshot_Nov26" or "Oct1_Nov26"
  # (Oct-Dec = the year before the winter ends)
  md_date <- function(md) {
    mon <- match(substr(md, 1, 3), month.abb)
    as.Date(sprintf("%d-%02d-%02d", if (mon >= 10) current_year - 1 else current_year,
                    mon, as.integer(substring(md, 4))))
  }
  dmy_tag  <- function(d) paste0(format(d, "%d"), toupper(month.abb[as.integer(format(d, "%m"))]), format(d, "%Y"))
  snapshot <- grepl("^Snapshot_", window)
  if (snapshot) {
    date_start <- date_end <- md_date(sub("Snapshot_", "", window))
    legend_title <- paste0("SWE - ", dmy_tag(date_end), "<br>% of normal")
  } else {
    parts <- strsplit(window, "_")[[1]]
    date_start <- md_date(parts[1]); date_end <- md_date(parts[2])
    legend_title <- paste0("Max SWE - ", dmy_tag(date_start), "-", dmy_tag(date_end), "<br>% of normal")
  }
  min_normal_m <- if (format(date_end, "%m") %in% c("10", "11", "12")) 0.005 else 0

  # 3. SWE MAP (as in "7. SWE_maps.R") ---------------------------------------------

  map <- map_swe_wateryear(data = swe, current_year = current_year,
                           normal_start = normal_start, normal_end = normal_end,
                           map_label = window, min_normal_m = min_normal_m,
                           basemap = basemap, borders = show_borders, bounds = bounds,
                           legend_title = legend_title, out_dir = NULL)

  # 4. RIVERS --------------------------------------------------------------------

  ne_layer <- function(type) {
    dir.create(ne_dir, recursive = TRUE, showWarnings = FALSE)
    out <- tryCatch(
      rnaturalearth::ne_load(scale = 10, type = type, category = "physical",
                             destdir = ne_dir, returnclass = "sf"),
      error = function(e) rnaturalearth::ne_download(scale = 10, type = type, category = "physical",
                                                     destdir = ne_dir, load = TRUE, returnclass = "sf"))
    out[, c("name", "featurecla", "scalerank")]
  }
  # A river in the world layer is taken from there only (one main line); the North
  # America layer only adds rivers the world layer does not have (Hay, Peel, ...).
  # This also drops the ~35 Mackenzie Delta channels (North America layer only).
  world <- ne_layer("rivers_lake_centerlines")
  namer <- ne_layer("rivers_north_america")
  riv   <- rbind(world, namer[!namer$name %in% world$name, ])

  mrb <- st_read(mrb_file, quiet = TRUE) |> st_zm() |> st_transform(4326) |> st_make_valid() |> st_union()

  rivers <- riv[riv$name %in% rivers_wanted, ] |> st_intersection(mrb) |> suppressWarnings()
  rivers <- rivers[!st_is_empty(rivers), ]
  rivers <- rivers[st_geometry_type(rivers) %in% c("LINESTRING", "MULTILINESTRING"), ]
  missing <- setdiff(rivers_wanted, rivers$name)
  if (length(missing)) message("Not found inside the basin: ", paste(missing, collapse = ", "))

  # Name label: on the longest piece of each river, rotated to follow it
  label_point <- function(geom, at = 0.5) {
    g <- st_union(geom)
    if (st_geometry_type(g) == "MULTILINESTRING") g <- st_line_merge(g)
    l <- st_transform(st_cast(g, "LINESTRING"), 3857)
    l <- l[which.max(st_length(l))]
    p <- st_coordinates(st_line_sample(l, sample = at + c(-0.05, 0, 0.05)))
    ang <- -atan2(p[3, 2] - p[1, 2], p[3, 1] - p[1, 1]) * 180 / pi
    if (ang > 90)  ang <- ang - 180  # keep the text upright
    if (ang < -90) ang <- ang + 180
    mid <- st_transform(st_sfc(st_point(p[2, 1:2]), crs = 3857), 4326)
    data.frame(lng = st_coordinates(mid)[1], lat = st_coordinates(mid)[2], angle = ang)
  }
  labs <- do.call(rbind, lapply(split(rivers, rivers$name), function(r)
    cbind(name = r$name[1], label_point(st_geometry(r),
                                        at = if (r$name[1] %in% names(label_at)) label_at[[r$name[1]]] else 0.5))))
  labs$html <- sprintf("<span style='display:inline-block; transform:rotate(%.0fdeg); color:%s'>%s</span>",
                       labs$angle, river_col, labs$name)
  label_style <- list("font-size" = "12px", "font-style" = "italic", "font-weight" = "bold",
                      "text-shadow" = "-1px -1px 0 #fff, 1px -1px 0 #fff, -1px 1px 0 #fff, 1px 1px 0 #fff")

  map <- map |>
    addPolylines(data = rivers, color = river_col, weight = river_weight, opacity = 1, label = ~name) |>
    addLabelOnlyMarkers(data = labs, lng = ~lng, lat = ~lat,
                        label = lapply(labs$html, htmltools::HTML),
                        labelOptions = labelOptions(noHide = TRUE, direction = "center",
                                                    textOnly = TRUE, style = label_style))
  if (interactive()) print(map) # preview in the RStudio Viewer

  # 5. SAVE .html + .png -------------------------------------------------------------

  dir.create(map_dir, recursive = TRUE, showWarnings = FALSE)
  map_tag   <- paste0("map_MRB_", window, "_", snow.nwt::water_year_label(current_year), "_rivers")
  html_file <- file.path(map_dir, paste0(map_tag, ".html"))
  png_file  <- file.path(map_dir, paste0(map_tag, ".png"))
  tryCatch(htmlwidgets::saveWidget(map, html_file, selfcontained = TRUE), # one file (needs pandoc)
           error = function(e) htmlwidgets::saveWidget(map, html_file, selfcontained = FALSE))
  webshot2::webshot(html_file, png_file, vwidth = img_width, vheight = img_height,
                    zoom = img_zoom, delay = webshot_delay)
  cat("Saved:", png_file, "\n")

  # 6. EMAIL -----------------------------------------------------------------------

  if (send_email) {
    map_files <- c(png_file, html_file)[file.exists(c(png_file, html_file))]
    if (!length(map_files)) stop("no .png or .html found for ", map_tag, " in ", map_dir)
    size_mb  <- sum(file.size(map_files)) / 1024^2
    attach   <- if (size_mb <= max_attach_mb) map_files else map_files[grepl("[.]png$", map_files)]
    left_out <- setdiff(map_files, attach)

    when <- if (snapshot) format(date_end, "%b %d, %Y") else
      paste0(format(date_start, "%b %d"), " - ", format(date_end, "%b %d, %Y"), " (maximum SWE)")
    body <- paste0(
      "<p>ERA5-Land snow water equivalent (SWE), Mackenzie River Basin, ", when, ", as % of the ",
      snow.nwt::water_year_label(normal_start), " to ", snow.nwt::water_year_label(normal_end),
      " normal, with the main rivers.</p>",
      "<p>Attached: ", paste(basename(attach), collapse = ", "), ".",
      if (any(grepl("[.]html$", attach))) " Open the .html in a browser for the interactive map." else "",
      "</p>",
      if (length(left_out)) paste0("<p>Too large to attach (", round(size_mb, 1), " MB in total), saved here:<br>",
                                   paste(normalizePath(left_out), collapse = "<br>"), "</p>") else "",
      "<p>All outputs: ", normalizePath(map_dir), "</p>")

    freshet::send_outlook_email(to = email_to, cc = email_cc,
                                subject = paste0(email_subject, " - ", when, " - ", format(Sys.Date(), "%b %d, %Y")),
                                html_body = body, attachments = attach)
    cat("Email sent:", paste(basename(attach), collapse = ", "), "\n")
  }
  invisible(map)
}

map <- tryCatch(run_map(), error = function(e) {
  cat("ERROR [ SWE map with rivers ] :", conditionMessage(e), "\n")
  if (!interactive()) quit(status = 1)
  NULL
})

cat(sprintf("SWE map with rivers done in %.1f min. Files saved in: %s\n",
            as.numeric(Sys.time() - start_time, units = "mins"), map_dir))
