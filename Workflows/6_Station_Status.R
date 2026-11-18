# =============================================================================
# 6. HYDROMETRIC STATION STATUS TABLE (freshet)
# =============================================================================
# Builds the "Mackenzie District Hydrometric Station Status" table (Word + PDF):
# one row per gauge, grouped by subbasin, colour-coded priority and status.
#
# The statuses are kept in  Workflows/data/station_status.csv  (columns
# Subbasin, Gauge_Number, Gauge_Name, Priority, Status). Each run:
#   1. reads the CSV (= the last known status of every gauge)
#   2. applies today's changes from section 1 (status_updates / priority_updates)
#   3. saves them back to the CSV, so they carry over to the next run
#   4. writes the table, and optionally emails it
# So you only type what changed today. To add/remove a gauge or rename a
# subbasin, edit the CSV directly (Excel is fine - keep the column names).
#
# Run it in RStudio, or double-click Run_6_Station_Status.bat after saving your
# changes. 5_Freshet_Bulletin.R uses the same CSV for its station status table.
#
# Outputs: Documents/NT_Hydrology/Figures/Breakup/<year>/<date>/
#   Station_Status_<date>_<time>.docx / .pdf
# =============================================================================

library(freshet)

# 1. TODAY'S CHANGES (edit, run, then clear) --------------------------------------
# One gauge per line:  station number | new text
# Only list gauges that changed. Lines starting with # are ignored.
status_updates <- "
# 10LD001 | Telemetry restored; active monitoring.
# 07OB003 | Inactive; visit scheduled for May 11.
"

# One gauge per line:  station number | High / Med / Low / none
priority_updates <- "
# 10LC015 | Low
"

# 2. SETTINGS ---------------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

status_csv <- paste0(user, "NWT_Waters_Scripts/Workflows/data/station_status.csv")
save_path  <- paste0(user, "NT_Hydrology/Figures/Breakup/", lubridate::year(Sys.Date()), "/", Sys.Date())

page             <- "A2"   # "A2", "A3" or "tabloid" (11 x 17), always landscape
sort_by_priority <- FALSE  # TRUE = High / Med / Low first within each subbasin
make_pdf         <- TRUE   # also save a PDF (uses Word)

send_email <- TRUE        # email the PDF (through Outlook)
email_to   <- c("jad_saade@gov.nt.ca", "nwtwaters@gov.nt.ca")

# 3. APPLY CHANGES AND SAVE THE CSV --------------------------------------------------

stations <- freshet::read_station_status(status_csv)
stations[is.na(stations)] <- "" # blank cells stay blank (not NA)

# "10LD001 | text" lines -> named vector c("10LD001" = "text")
parse_updates <- function(txt) {
  lines <- trimws(strsplit(txt, "\n")[[1]])
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  bad <- lines[!grepl("|", lines, fixed = TRUE)]
  if (length(bad)) stop("Missing '|' in: ", paste(bad, collapse = " / "))
  key <- toupper(trimws(sub("\\|.*$", "", lines)))
  val <- trimws(sub("^[^|]*\\|", "", lines))
  stats::setNames(val, key)
}
status_updates   <- parse_updates(status_updates)
priority_updates <- parse_updates(priority_updates)
priority_updates[tolower(priority_updates) %in% c("none", "-", "")] <- ""
bad_p <- priority_updates[!priority_updates %in% c("High", "Med", "Low", "")]
if (length(bad_p)) stop("Priority must be High, Med, Low or none: ", paste(names(bad_p), bad_p, collapse = ", "))

apply_updates <- function(stations, updates, column) {
  unknown <- setdiff(names(updates), stations$Gauge_Number)
  if (length(unknown)) stop("Not in ", basename(status_csv), ": ", paste(unknown, collapse = ", "),
                            " - add the gauge to the CSV first.")
  for (g in names(updates)) {
    old <- stations[[column]][stations$Gauge_Number == g]
    stations[[column]][stations$Gauge_Number == g] <- updates[[g]]
    cat(sprintf("%s %-8s: '%s' -> '%s'\n", column, g, old, updates[[g]]))
  }
  stations
}
stations <- apply_updates(stations, status_updates, "Status")
stations <- apply_updates(stations, priority_updates, "Priority")

if (length(status_updates) || length(priority_updates)) {
  file.copy(status_csv, sub("\\.csv$", "_previous.csv", status_csv), overwrite = TRUE) # one-step undo
  utils::write.csv(stations, status_csv, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cat("Saved changes to", status_csv, "(previous version: station_status_previous.csv)\n")
} else {
  cat("No changes today - table uses the statuses in", basename(status_csv), "\n")
}

# 4. BUILD THE TABLE ---------------------------------------------------------------------

dir.create(save_path, recursive = TRUE, showWarnings = FALSE)
stamp <- format(lubridate::with_tz(Sys.time(), "America/Edmonton"), "%Y-%m-%d_%H%M")

out <- freshet::generate_station_table(
  stations         = stations,
  output_file      = file.path(save_path, paste0("Station_Status_", stamp, ".docx")),
  report_date      = Sys.Date(),
  report_time      = format(lubridate::with_tz(Sys.time(), "America/Edmonton"), "%H:%M"),
  page             = page,
  sort_by_priority = sort_by_priority,
  pdf              = make_pdf
)

# Quick summary in the console
cat("\nGauges by status colour:\n")
print(table(Status = ifelse(grepl("telemetry|frozen|blocked|invalid|flood|spike|questionable|gas leak|out of water|sensor issue|intermittent|no signal", tolower(stations$Status)), "Issue",
                         ifelse(grepl("inactive", tolower(stations$Status)), "Inactive",
                         ifelse(grepl("active monitoring", tolower(stations$Status)), "Active", "Other")))))

# 5. EMAIL (optional) ----------------------------------------------------------------------

if (send_email) {
  pdf_file <- attr(out, "pdf")
  freshet::send_outlook_email(
    to = email_to,
    subject = paste0("Hydrometric Station Status - ", format(Sys.Date(), "%b %d, %Y")),
    html_body = paste0("<p>Station status table attached.</p>",
                       if (length(status_updates)) paste0("<p>Changes today:</p><ul>",
                         paste0("<li><b>", names(status_updates), "</b>: ", status_updates, "</li>", collapse = ""), "</ul>")),
    attachments = if (!is.null(pdf_file)) pdf_file else as.character(out)
  )
}
