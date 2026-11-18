# =============================================================================
# STATION STATUS TABLE GENERATOR
# =============================================================================
# Packages required: flextable, officer
# Install once with:  install.packages(c("flextable", "officer"))
#
# HOW TO USE:
#   1. Call generate_station_table() at the bottom of this script.
#   2. All statuses default to the last known update — change only the ones
#      that differ today by overriding the argument in quotes.
#   3. A .docx file is produced. Open in Word → File → Save As PDF (A3 page).
#
# EXAMPLE — normal day (everything default):
#   generate_station_table()
#
# EXAMPLE — override two failing stations:
#   generate_station_table(
#     report_date = as.Date("2026-05-02"),
#     output_file = "Station_Status_2026-05-02.docx",
#     S_10LD001   = "Telemetry restored; active monitoring.",
#     S_07OB003   = "FAILED — no data received."
#   )
# =============================================================================

# Setup ----

library(flextable)
library(officer)
library(xml2)


# Function Definition ----

generate_station_table <- function(

  output_file  = paste0("Station_Status_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".docx"),
  report_date  = Sys.Date(),
  report_time  = format(Sys.time(), "%H:%M"),
  report_title = "Mackenzie District Hydrometric Station Status",

  # =========================================================================
  # STATION STATUSES
  # Change the text inside the quotes for any station that differs today.
  # Priority level is noted in the comment: [High] [Med] [Low]
  # =========================================================================

  # ----- LIARD SUBBASIN ----------------------------------------------------
  S_10EB001 = "Sensor issue (spikes seen in raw data – but the filtered data doesn’t show spikes)", # South Nahanni R. above Virginia Falls   [Med]
  S_10ED002 = "Inactive; backwater estimated. Visit May 7/8",                                                   # Liard River near the mouth
  S_10ED001 = "Inactive as of May 1. Gauge images 3x daily effective May 2. Dehcho visit week of May 11",                       # Liard River at Fort Liard
  S_10AA006 = "Active monitoring.",                                                                 # Liard River below Scurvy Creek
  S_10AA001 = "Active monitoring.",                                                                            # Liard River at Upper Crossing
  S_10BE001 = "Active monitoring.",                                                                            # Liard River at Lower Crossing
  S_10DA001 = "Inactive. Dehcho group Visit scheduled for May 11.",                                                         # Petitot River below Highway 77

  # ----- HAY SUBBASIN ------------------------------------------------------
  S_07OB003 = "Inactive; visit scheduled for May 11.",                                                         # Hay River near Meander River            [High]
  S_07OB002 = "Active. Intermittent telemetry; signal low.Being managed.",                                     # Great Slave Lake at Hay River
  S_07OB001 = "Active monitoring. Gauge images 6x daily effective May 7",                                                                            # Hay River at Hay River
  S_07OB008 = "Active monitoring. Gauge images 6x daily effective May 7.",                                    # Hay River at the border
  S_07OB004 = "Seasonal station is active. Active monitoring",                                                 # Steen River near Steen River
  S_07OC001 = "Inactive; visit scheduled for May 11.",                                                         # Chinchaga River near High Level         [Med]
  S_07OA001 = "Inactive; visit scheduled for May 11.",                                                         # Sousa Creek near High Level             [Med]
  S_07OB006 = "Inactive; visit scheduled for May 11.",                                                         # Lutose Creek near Steen River           [Med]

  # ----- SLAVE SUBBASIN ----------------------------------------------------
  S_07NB001 = "Active monitoring. Gauge images 3x daily effective May 7.",                                                                            # Slave River at Fitzgerald
  S_07KC001 = "Active monitoring.",                                                                            # Peace River at Peace Point
  S_07DD001 = "Active monitoring.",                                                                            # Athabasca River at Embarras Airport

  # ----- MACKENZIE SUBBASIN ------------------------------------------------
  S_10FB001 = "Active monitoring.",                                                                            # Mackenzie River near Fort Providence    [High]
  S_10FB007 = "Active monitoring. Gauge photos 6x daily",                                                                            # Mackenzie River at JMR                  [High]
  S_10FB006 = "Inactive. No visit until after breakup. Blocked or frozen sensor; freshet progression.",         # Mackenzie River at Strong Point         [High]
  S_10GC001 = "Inactive - No signal since 4 May @ 18:05. Visit May6/7",                                                       # Mackenzie River at Fort Simpson         [High]
  S_10KA001 = "Active monitoring. Discharge suppressed until measurement obtained.Gauge photos 3x daily.",                           # Mackenzie River at Norman Wells         [High]
  S_10KD001 = "Inactive. Seasonal invalid data; requires suppression.",                                        # Mackenzie River at Sans Sault Rapids
  S_10LD001 = "Inactive. Telemetry down; lines frozen. No visit until breakup.Gauge images 3x daily ",                               # Mackenzie River at Fort Good Hope       [High]
  S_10LA002 = "Active monitoring.",                                                                            # Arctic Red River near the mouth         [High]
  S_10LC014 = "Active monitoring.Gauge photos temporarily not working but should be 1x daily",                                                                            # Mackenzie River at Arctic Red River     [Med]
  S_10LC015 = "Invalid data; unable to fix on April 30.",                                                      # Mackenzie R. at Confluence East Channel
  S_10LC002 = "Active monitoring.",                                                                            # Mackenzie R. (East Channel) at Inuvik   [High]
  S_10MC003 = "Active monitoring.Gauge photos 1x daily",                                                                            # Mackenzie R. (Peel Channel) above Aklavik [High]
  S_10LC019 = "Inactive.",                                                                                     # Mackenzie R. (Kumak Channel) below Middle Channel
  S_10MC008 = "Inactive. Blocked or frozen sensor; flood risk.",                                               # Mackenzie R. (Middle Channel) below Raymond Channel  [High]
  S_10MC023 = "Active monitoring.",                                                                            # Mackenzie R. (Napoiak Channel) above Shallow Bay
  S_10LC022 = "Inactive; repair scheduled this summer.",                                                       # Mackenzie R. (East Channel) at Outlet   [Low]

  # ----- PEEL SUBBASIN -----------------------------------------------------
  S_10MC022 = "Inactive; sensor out of water. Visit after breakup in June.",                                   # Peel River at Frog Creek                [Med]
  S_10MC002 = "Active monitoring.Gauge photos 1x daily, gauge photos to be increased.",                                                                            # Peel River above Fort McPherson
  S_10MA001 = "Active monitoring.",                                                                            # Peel River above Canyon Creek
  S_10MC007 = "Inactive; gas leak. Repair after breakup in June."                                              # Rat River near Fort McPherson           [Low]

) {

  # 1. Build station data frame ----
  # Fixed metadata; only the Status column is supplied by function arguments.
  stations <- data.frame(
    Subbasin = c(
      rep("Liard",     7),
      rep("Hay",       8),
      rep("Slave",     3),
      rep("Mackenzie", 16),
      rep("Peel",      4)
    ),
    Gauge_Number = c(
      # Liard
      "10EB001", "10ED002", "10ED001", "10AA006", "10AA001", "10BE001", "10DA001",
      # Hay
      "07OB003", "07OB002", "07OB001", "07OB008", "07OB004", "07OC001", "07OA001", "07OB006",
      # Slave
      "07NB001", "07KC001", "07DD001",
      # Mackenzie
      "10FB001", "10FB007", "10FB006", "10GC001", "10KA001", "10KD001",
      "10LD001", "10LA002", "10LC014", "10LC015", "10LC002", "10MC003",
      "10LC019", "10MC008", "10MC023", "10LC022",
      # Peel
      "10MC022", "10MC002", "10MA001", "10MC007"
    ),
    Gauge_Name = c(
      "South Nahanni River above Virginia Falls",
      "Liard River near the mouth",
      "Liard River at Fort Liard",
      "Liard River below Scurvy Creek",
      "Liard River at Upper Crossing",
      "Liard River at Lower Crossing",
      "Petitot River below Highway 77",
      "Hay River near Meander River",
      "Great Slave Lake at Hay River",
      "Hay River at Hay River",
      "Hay River at the border",
      "Steen River near Steen River",
      "Chinchaga River near High Level",
      "Sousa Creek near High Level",
      "Lutose Creek near Steen River",
      "Slave River at Fitzgerald",
      "Peace River at Peace Point",
      "Athabasca River at Embarras Airport",
      "Mackenzie River near Fort Providence",
      "Mackenzie River at JMR",
      "Mackenzie River at Strong Point",
      "Mackenzie River at Fort Simpson",
      "Mackenzie River at Norman Wells",
      "Mackenzie River at Sans Sault Rapids",
      "Mackenzie River at Fort Good Hope",
      "Arctic Red River near the mouth",
      "Mackenzie River at Arctic Red River",
      "Mackenzie River at Confluence East Channel",
      "Mackenzie River (East Channel) at Inuvik",
      "Mackenzie River (Peel Channel) above Aklavik",
      "Mackenzie River (Kumak Channel) below Middle Channel",
      "Mackenzie River (Middle Channel) below Raymond Channel",
      "Mackenzie River (Napoiak Channel) above Shallow Bay",
      "Mackenzie River (East Channel) at Outlet",
      "Peel River at Frog Creek",
      "Peel River above Fort McPherson",
      "Peel River above Canyon Creek",
      "Rat River near Fort McPherson"
    ),
    Priority = c(
      #### Liard
      "High", "High", "High", "", "", "Med", "Low",
      #### Hay
      "Med", "High", "High", "High", "", "Med", "", "",
      #### Slave
      "", "", "",
      #### Mackenzie
      "High", "High", "High", "High", "High", "", "High", "High",
      "Med", "", "High", "High", "", "High", "", "Low",
      #### Peel 
      "Med", "High", "Med", ""
    ),
    Status = c(
      S_10EB001, S_10ED002, S_10ED001, S_10AA006, S_10AA001, S_10BE001, S_10DA001,
      S_07OB003, S_07OB002, S_07OB001, S_07OB008, S_07OB004, S_07OC001, S_07OA001, S_07OB006,
      S_07NB001, S_07KC001, S_07DD001,
      S_10FB001, S_10FB007, S_10FB006, S_10GC001, S_10KA001, S_10KD001,
      S_10LD001, S_10LA002, S_10LC014, S_10LC015, S_10LC002, S_10MC003,
      S_10LC019, S_10MC008, S_10MC023, S_10LC022,
      S_10MC022, S_10MC002, S_10MA001, S_10MC007
    ),
    stringsAsFactors = FALSE
  )

  n <- nrow(stations)

  ## 1.1 Colour helpers ----
  priority_bg <- function(p) switch(p, High = "#FFCDD2", Med = "#FFE0B2", Low = "#C8E6C9", "#FFFFFF")
  priority_fg <- function(p) switch(p, High = "#B71C1C", Med = "#BF360C", Low = "#1B5E20", "#212121")

  status_bg <- function(s) {
    sl <- tolower(s)
    if (grepl("telemetry|frozen|blocked|invalid|flood|spike|questionable|gas leak|out of water|sensor issue|intermittent|no signal", sl)) return("#FCE4EC")  # pink
    if (grepl("suppress",                                                       sl)) return("#FFFDE7")  # yellow
    if (grepl("seasonal",                                                       sl)) return("#E3F2FD")  # blue
    if (grepl("active monitoring",                                              sl)) return("#E8F5E9")  # green
    if (grepl("inactive",                                                       sl)) return("#FFF3E0")  # orange
    return("#FFFFFF")
  }

  # Alternating light band per subbasin (columns 1–3 only)
  subbasin_bg <- c(
    Liard = "#EEF2F7", Hay = "#F5F5F5", Slave = "#EEF2F7",
    Mackenzie = "#F5F5F5", Peel = "#EEF2F7"
  )

  # 2. Build flextable ----

  ft <- flextable(stations)

  ft <- set_header_labels(ft,
    Subbasin     = "Subbasin",
    Gauge_Number = "Gauge Number",
    Gauge_Name   = "Gauge Name",
    Priority     = "Priority",
    Status       = "Current Status / Notes"
  )

  ## 2.1 Column widths ----
  # Total 22.2" — fits A2 landscape with 0.5" margins (22.39" printable)
  ft <- width(ft, j = "Subbasin",     width = 1.60)
  ft <- width(ft, j = "Gauge_Number", width = 1.50)
  ft <- width(ft, j = "Gauge_Name",   width = 6.00)
  ft <- width(ft, j = "Priority",     width = 1.20)
  ft <- width(ft, j = "Status",       width = 11.90)

  ## 2.2 Font and size ----
  ft <- font(ft, fontname = "Calibri", part = "all")
  ft <- fontsize(ft, size = 13, part = "header")
  ft <- fontsize(ft, size = 12, part = "body")

  ## 2.3 Alignment and row height ----
  ft <- align(ft,  align = "left",   part = "all")
  ft <- valign(ft, valign = "center", part = "all")

  # Row heights — "atleast" allows rows to grow if text wraps
  ft <- hrule(ft, rule = "atleast", part = "body")
  ft <- height(ft, height = 0.32, part = "body")
  ft <- height(ft, height = 0.42, part = "header")

  # Padding
  ft <- padding(ft, padding.top = 4, padding.bottom = 4,
                padding.left = 6, padding.right = 6, part = "body")
  ft <- padding(ft, padding.top = 6, padding.bottom = 6,
                padding.left = 6, padding.right = 6, part = "header")

  ## 2.4 Header style ----
  ft <- bold(ft,  part = "header")
  ft <- bg(ft,    bg = "#1A237E", part = "header")
  ft <- color(ft, color = "white", part = "header")

  ## 2.5 Per-row colours ----
  for (i in seq_len(n)) {
    sb <- stations$Subbasin[i]
    p  <- stations$Priority[i]
    s  <- stations$Status[i]

    ft <- bg(ft, i = i, j = c("Subbasin", "Gauge_Number", "Gauge_Name"),
             bg = subbasin_bg[[sb]])
    ft <- bg(ft,    i = i, j = "Priority", bg = priority_bg(p))
    ft <- color(ft, i = i, j = "Priority", color = priority_fg(p))
    if (nchar(p) > 0) ft <- bold(ft, i = i, j = "Priority")
    ft <- bg(ft, i = i, j = "Status", bg = status_bg(s))
  }

  ## 2.6 Subbasin column — merge and style ----
  ft <- bold(ft, j = "Subbasin")
  ft <- align(ft, j = "Subbasin", align = "center")
  ft <- merge_v(ft, j = "Subbasin")
  ft <- valign(ft, j = "Subbasin", valign = "center")

  ## 2.7 Borders ----
  outer_border <- fp_border(color = "#37474F", width = 1.5)
  inner_h      <- fp_border(color = "#B0BEC5", width = 0.5)
  inner_v      <- fp_border(color = "#78909C", width = 0.75)
  thick_h      <- fp_border(color = "#37474F", width = 1.5)

  ft <- border_outer(ft,  border = outer_border, part = "all")
  ft <- border_inner_h(ft, border = inner_h,     part = "body")
  ft <- border_inner_v(ft, border = inner_v,     part = "body")
  ft <- hline(ft, border = thick_h, part = "header")

  # Thick line at every subbasin boundary
  # Rows: Liard 1–7 | Hay 8–15 | Slave 16–18 | Mackenzie 19–34 | Peel 35–38
  ft <- hline(ft, i = c(7, 15, 18, 34), border = thick_h, part = "body")

  # 3. Assemble Word document ----

  ## 3.1 Page setup — A2 landscape ----
  # A2 = 594 mm × 420 mm = 23.386" × 16.535"
  sect_prop <- prop_section(
    page_size    = page_size(width = 23.39, height = 16.54),
    page_margins = page_mar(top = 0.5, bottom = 0.5, left = 0.5, right = 0.5,
                            header = 0.3, footer = 0.3)
  )

  ## 3.2 Text formatting ----
  title_fmt  <- fp_text(bold = TRUE,  font.size = 18, font.family = "Calibri", color = "#1A237E")
  date_fmt   <- fp_text(bold = FALSE, font.size = 13, font.family = "Calibri", color = "#546E7A")
  legend_fmt <- fp_text(bold = FALSE, font.size = 11, font.family = "Calibri", color = "#546E7A")

  legend_text <- paste0(
    "Status colours:  ",
    "Green = Active monitoring   |   ",
    "Orange = Inactive   |   ",
    "Yellow = Suppressed   |   ",
    "Blue = Seasonal   |   ",
    "Pink = Issue / concern / questionable   |   ",
    "White = Other          ",
    "Priority:  Red = High   |   Orange = Med   |   Green = Low"
  )

  ## 3.3 Build and save document ----
  doc <- read_docx() |>
    body_set_default_section(sect_prop) |>
    body_add_fpar(fpar(ftext(report_title, title_fmt)), style = "Normal") |>
    body_add_fpar(fpar(ftext(
      paste("Report date:", format(report_date, "%B %d, %Y"), " |  Time:", report_time), date_fmt
    )), style = "Normal") |>
    body_add_par("", style = "Normal") |>
    body_add_flextable(ft) |>
    body_add_par("", style = "Normal") |>
    body_add_fpar(fpar(ftext(legend_text, legend_fmt)), style = "Normal")

  # Set Word's default view to "Page Width" so the A2 page fits the screen on open
  tryCatch({
    settings_file <- file.path(doc$doc_obj$path(), "word", "settings.xml")
    if (file.exists(settings_file)) {
      sx  <- xml2::read_xml(settings_file)
      ns  <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"
      old <- xml2::xml_find_all(sx, "//w:zoom", xml2::xml_ns(sx))
      if (length(old) > 0) xml2::xml_remove(old)
      xml2::xml_add_child(
        xml2::xml_root(sx),
        xml2::read_xml(sprintf('<w:zoom xmlns:w="%s" w:type="pageWidth"/>', ns)),
        .where = 0
      )
      xml2::write_xml(sx, settings_file)
    }
  }, error = function(e) NULL)

  print(doc, target = output_file)

  message("Saved: ", normalizePath(output_file, mustWork = FALSE))
  message("The document is set to A2 landscape and will open fitted to page width.")
  message("To export PDF: File -> Save As -> PDF in Word.")
  invisible(output_file)
}


# Run ----
# edit when there is a change from above
generate_station_table(
  report_date = Sys.Date(),
  report_time = format(Sys.time(), "%H:%M")
)
