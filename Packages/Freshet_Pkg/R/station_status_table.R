# Station status table ----------------------------------------------------

#' Generate the station status Word table
#'
#' One row per gauge, grouped by subbasin, with colour-coded priority and
#' status (see the legend printed under the table).
#'
#' @param stations Data frame with columns `Subbasin`, `Gauge_Number`,
#'   `Gauge_Name`, `Priority` (High / Med / Low / blank) and `Status`, grouped
#'   by subbasin in display order. Default: [read_station_status()].
#' @param output_file Path of the .docx to write.
#' @param report_date,report_time Shown under the title.
#' @param report_title Title above the table.
#' @param page Page size, always landscape: `"A2"` (default), `"A3"` or
#'   `"tabloid"` (11 x 17 in). Column widths and fonts are scaled to fit.
#' @param sort_by_priority Within each subbasin, list High, then Med, then
#'   Low, then unranked gauges.
#' @param pdf Also save a PDF next to the .docx (uses Microsoft Word).
#' @return The .docx path (and the PDF path as attribute `"pdf"`), invisibly.
#' @export
generate_station_table <- function(
  stations     = read_station_status(),
  output_file  = paste0("Station_Status_", format(Sys.time(), "%Y-%m-%d_%H%M"), ".docx"),
  report_date  = Sys.Date(),
  report_time  = format(Sys.time(), "%H:%M"),
  report_title = "Mackenzie District Hydrometric Station Status",
  page         = c("A2", "A3", "tabloid"),
  sort_by_priority = FALSE,
  pdf          = FALSE
) {
  page <- match.arg(page)
  # landscape width x height (in), printable width with 0.5" margins, font scale
  page_dims <- list(A2 = c(23.39, 16.54), A3 = c(16.54, 11.69), tabloid = c(17, 11))[[page]]
  scale <- (page_dims[1] - 1) / 22.2   # column widths below are for A2 (22.2")
  fs <- function(size) max(7, round(size * min(1, scale + 0.25)))

  # 1. Validate station data frame ----
  # One row per gauge: Subbasin, Gauge_Number, Gauge_Name, Priority, Status.
  # Rows are expected to be grouped by Subbasin (in display order).
  required <- c("Subbasin", "Gauge_Number", "Gauge_Name", "Priority", "Status")
  missing_cols <- setdiff(required, names(stations))
  if (length(missing_cols) > 0) {
    stop("stations is missing column(s): ", paste(missing_cols, collapse = ", "))
  }
  stations <- as.data.frame(stations[, required], stringsAsFactors = FALSE)
  stations$Priority[is.na(stations$Priority)] <- ""
  stations$Status[is.na(stations$Status)]     <- ""

  if (isTRUE(sort_by_priority)) {
    rank <- match(stations$Priority, c("High", "Med", "Low"), nomatch = 4)
    sb   <- match(stations$Subbasin, unique(stations$Subbasin))
    stations <- stations[order(sb, rank, seq_len(nrow(stations))), ]
    rownames(stations) <- NULL
  }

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
  # (computed from the subbasins present, in order of appearance)
  subbasin_order <- unique(stations$Subbasin)
  subbasin_bg <- stats::setNames(
    rep(c("#EEF2F7", "#F5F5F5"), length.out = length(subbasin_order)),
    subbasin_order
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
  # Total 22.2" on A2 landscape with 0.5" margins (22.39" printable); scaled for smaller pages
  ft <- width(ft, j = "Subbasin",     width = 1.60 * scale)
  ft <- width(ft, j = "Gauge_Number", width = 1.50 * scale)
  ft <- width(ft, j = "Gauge_Name",   width = 6.00 * scale)
  ft <- width(ft, j = "Priority",     width = 1.20 * scale)
  ft <- width(ft, j = "Status",       width = 11.90 * scale)

  ## 2.2 Font and size ----
  ft <- font(ft, fontname = "Calibri", part = "all")
  ft <- fontsize(ft, size = fs(13), part = "header")
  ft <- fontsize(ft, size = fs(12), part = "body")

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
  boundaries <- which(utils::head(stations$Subbasin, -1) != utils::tail(stations$Subbasin, -1))
  if (length(boundaries) > 0) ft <- hline(ft, i = boundaries, border = thick_h, part = "body")

  # 3. Assemble Word document ----

  ## 3.1 Page setup — landscape ----
  # A2 = 594 x 420 mm = 23.39 x 16.54"; A3 = 16.54 x 11.69"; tabloid = 17 x 11"
  # (orient must be set: page_size() otherwise swaps width/height to portrait)
  sect_prop <- prop_section(
    page_size    = page_size(width = page_dims[1], height = page_dims[2], orient = "landscape"),
    page_margins = page_mar(top = 0.5, bottom = 0.5, left = 0.5, right = 0.5,
                            header = 0.3, footer = 0.3)
  )

  ## 3.2 Text formatting ----
  title_fmt  <- fp_text(bold = TRUE,  font.size = fs(18), font.family = "Calibri", color = "#1A237E")
  date_fmt   <- fp_text(bold = FALSE, font.size = fs(13), font.family = "Calibri", color = "#546E7A")
  legend_fmt <- fp_text(bold = FALSE, font.size = fs(11), font.family = "Calibri", color = "#546E7A")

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
  message("Saved: ", normalizePath(output_file, mustWork = FALSE),
          " (", page, " landscape, opens fitted to page width)")

  out <- output_file
  if (isTRUE(pdf)) {
    attr(out, "pdf") <- tryCatch(docx_to_pdf(output_file), error = function(e) {
      message("PDF not created: ", conditionMessage(e))
      NULL
    })
  }
  invisible(out)
}

#' Convert a Word document to PDF
#'
#' Uses Microsoft Word on this computer (through PowerShell), so the PDF looks
#' exactly like the document does in Word. Windows only.
#'
#' @param docx Path of the .docx.
#' @param pdf Path of the PDF to write (default: same name, .pdf).
#' @return The PDF path, invisibly.
#' @export
docx_to_pdf <- function(docx, pdf = sub("\\.docx$", ".pdf", docx, ignore.case = TRUE)) {
  if (.Platform$OS.type != "windows") stop("docx_to_pdf() needs Microsoft Word on Windows.")
  docx <- normalizePath(docx, mustWork = TRUE)
  pdf  <- normalizePath(pdf, mustWork = FALSE)
  ps1  <- tempfile(fileext = ".ps1")
  on.exit(unlink(ps1), add = TRUE)
  writeLines(c(
    "param([string]$In, [string]$Out)",
    "$ErrorActionPreference = 'Stop'",
    "$word = New-Object -ComObject Word.Application",
    "$word.Visible = $false",
    "try {",
    "  $d = $word.Documents.Open($In, $false, $true)",
    "  $d.ExportAsFixedFormat($Out, 17)",   # 17 = wdExportFormatPDF
    "  $d.Close($false)",
    "  Write-Output 'OK'",
    "} catch { Write-Output ('WORD ERROR: ' + $_.Exception.Message); exit 1 }",
    "finally { $word.Quit() }"
  ), ps1)
  q <- function(x) shQuote(x, type = "cmd")
  res <- suppressWarnings(system2("powershell",
    c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass", "-File", q(ps1), "-In", q(docx), "-Out", q(pdf)),
    stdout = TRUE, stderr = TRUE))
  if (!file.exists(pdf)) stop("PDF not created: ", paste(res, collapse = " "))
  message("Saved: ", pdf)
  invisible(pdf)
}

