# Paths and bundled data ---------------------------------------------------

#' Path to a file shipped with freshet
#'
#' Locates templates, maps and reference data installed in the package's
#' `inst/` folder. Replaces the old `freshet_path` global.
#'
#' @param ... Path components below `inst/`, e.g. `"templates", "Template_BreakUpReport.docx"`.
#' @return Full path to the file. Errors if it does not exist.
#' @export
#' @examples
#' freshet_file("templates", "Template_BreakUpReport.docx")
freshet_file <- function(...) {
  system.file(..., package = "freshet", mustWork = TRUE)
}

#' Default folder for saved plots
#'
#' Reads `getOption("freshet.save_path")`, falling back to a temporary folder.
#' Replaces the old `save_path` / `savepath_Hydrometric` globals.
#'
#' @return A folder path (created if needed).
#' @export
freshet_save_path <- function() {
  path <- getOption("freshet.save_path", file.path(tempdir(), "freshet_plots"))
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  path
}

#' Read historic peak water levels
#'
#' Reads the historic peaks table used for the "record peak" columns in
#' [WL_change_table()]. Defaults to the copy bundled with the package.
#'
#' @param file Path to an xlsx with columns `STATION_NUMBER`, `peak_value`,
#'   `peak_date`.
#' @return A data frame.
#' @export
read_historic_peaks <- function(file = freshet_file("extdata", "Historic_Peaks_rough.xlsx")) {
  readxl::read_excel(file)
}

#' Read the merged ECCC climate data
#'
#' @param dir Folder holding `ECCC_Climate_Data_Merged.rds`. Defaults to
#'   `getOption("freshet.climate_data_dir")`.
#' @param file File name inside `dir`.
#' @return A data frame of daily climate data.
#' @export
read_climate_data <- function(dir = getOption("freshet.climate_data_dir"),
                              file = "ECCC_Climate_Data_Merged.rds") {
  if (is.null(dir)) {
    stop("Climate data folder not set. Use options(freshet.climate_data_dir = \"...\") ",
         "or pass climate_data = read_climate_data(\"<folder>\").")
  }
  readRDS(file.path(dir, file))
}

#' Read the station status sheet
#'
#' Reads the CSV used by [generate_station_table()]. Copy the bundled template
#' (`freshet_file("extdata", "station_status.csv")`) into your project folder,
#' edit the `Status` column each day, and pass its path here.
#'
#' @param file Path to a CSV with columns `Subbasin`, `Gauge_Number`,
#'   `Gauge_Name`, `Priority`, `Status`.
#' @return A data frame.
#' @export
read_station_status <- function(file = freshet_file("extdata", "station_status.csv")) {
  utils::read.csv(file, stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
}
