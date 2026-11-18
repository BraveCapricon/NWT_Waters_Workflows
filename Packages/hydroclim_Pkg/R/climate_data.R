#' Set the merged climate data file used by the clim_* functions
#'
#' All `clim_*` functions read daily climate data from the merged ECCC
#' climate dataset written by `nwtclimate::nt_merge()` (normally
#' `ECCC_Climate_Data_Merged.rds`). Call this once per session, after the
#' climate update, to tell hydroclim where that file is.
#'
#' The file is read once and cached in memory; it is re-read automatically if
#' the file changes on disk (e.g. after re-running `1_Bulletin_Update_Climate.R`).
#'
#' For backwards compatibility with the old sourced-scripts workflow, if no
#' file has been set, hydroclim falls back to the global variables
#' `data_path` and `merged_data` (i.e. `paste0(data_path, merged_data, ".rds")`).
#'
#' @param file Path to the merged climate `.rds` file.
#' @return The normalized file path (invisibly).
#' @examples
#' \dontrun{
#' hydroclim_set_climate_data(
#'   "C:/Users/<you>/Documents/NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/ECCC_Climate_Data_Merged.rds"
#' )
#' }
#' @export
hydroclim_set_climate_data <- function(file) {
  if (!file.exists(file)) {
    stop("Climate data file not found: ", file, call. = FALSE)
  }
  file <- normalizePath(file, winslash = "/")
  options(hydroclim.climate_file = file)
  message("hydroclim climate data: ", file,
          " (last modified ", format(file.mtime(file), "%Y-%m-%d %H:%M"), ")")
  invisible(file)
}

#' Get the merged climate data file used by the clim_* functions
#'
#' @return The path set with [hydroclim_set_climate_data()], or the legacy
#'   `paste0(data_path, merged_data, ".rds")` from the global environment.
#' @export
hydroclim_climate_file <- function() {
  file <- getOption("hydroclim.climate_file")
  if (is.null(file)) {
    genv <- globalenv()
    if (exists("data_path", envir = genv) && exists("merged_data", envir = genv)) {
      file <- paste0(get("data_path", envir = genv),
                     get("merged_data", envir = genv), ".rds")
    } else {
      stop("No climate data file set. Run hydroclim_set_climate_data(\"path/to/",
           "ECCC_Climate_Data_Merged.rds\") first.", call. = FALSE)
    }
  }
  file
}

# Internal cache so the large climate file is only read once per session
.hydroclim_cache <- new.env(parent = emptyenv())

# Read (or return cached) merged climate data
read_climate_data <- function(file = hydroclim_climate_file()) {
  if (!file.exists(file)) {
    stop("Climate data file not found: ", file, call. = FALSE)
  }
  mtime <- file.mtime(file)
  if (!identical(.hydroclim_cache$file, file) ||
      !identical(.hydroclim_cache$mtime, mtime)) {
    .hydroclim_cache$data  <- readRDS(file)
    .hydroclim_cache$file  <- file
    .hydroclim_cache$mtime <- mtime
  }
  .hydroclim_cache$data
}
