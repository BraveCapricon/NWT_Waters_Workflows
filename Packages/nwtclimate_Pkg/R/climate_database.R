# Functions used to pull and reshape data from the ECC climate database
# (see scripts/get_climate_database.R for the workflow that uses them)

#' Pivot long climate database data to wide format
#'
#' Filters the long-format climate database table to the parameters of
#' interest and pivots it so that each parameter becomes a column, with a
#' matching `<parameter>_flag` column.
#'
#' @param merged_data Long-format data frame from the climate database, joined
#'   with station names (`STATION_NAME`), data type names (`DATA_TYPE_SH`) and
#'   flags (`DATA_FLAG`).
#'
#' @return A wide-format data frame.
#' @examples
#' \dontrun{
#' wide_data <- create_wide_data(merged_data)
#' }
#' @export
create_wide_data <- function(merged_data) {

  # Parameters of interest
  climate_params <- c(
    "RH_HIGH_PER", "RH_LOW_PER", "WIND_SP_MS", "WIND_DIR_DEG",
    "RAIN_MM", "SR50_CM", "SW_IN_WM2", "NET_SW_WM2", "NET_LW_WM2",
    "RN_WM2", "T_AIR_HIGH_C", "T_AIR_LOW_C", "T_WATER_C",
    "T_WATER_2_C", "WATER_DEPTH_M", "WATER_DEPTH_CORR_M",
    "T_SOIL_1_C", "T_SOIL_2_C", "T_SOIL_3_C", "T_SOIL_4_C",
    "T_SOIL_5_C", "T_SOIL_6_C"
  )

  # ID columns that define a unique time step at a station
  id_cols <- c(
    "STATION_ID", "CD_YEAR", "CD_MONTH", "CD_DAY",
    "CD_TIME", "CD_TIME_SEC_FR_MIDNIGHT", "STATION_NAME"
  )

  # Work only with parameters of interest
  long_filtered <- merged_data %>%
    dplyr::filter(DATA_TYPE_SH %in% climate_params) %>%
    # keep only what we need
    dplyr::select(dplyr::all_of(id_cols),
                  DATA_TYPE_SH, DATA_VALUE, DATA_FLAG)

  cat("Long data dimensions (filtered):", dim(long_filtered), "\n")

  # If you may have multiple rows per ID + DATA_TYPE_SH, you can
  # collapse here (for now we assume uniqueness)

  wide_data <- long_filtered %>%
    # Make sure flags are not factors
    dplyr::mutate(DATA_FLAG = as.character(DATA_FLAG)) %>%
    tidyr::pivot_wider(
      id_cols   = dplyr::all_of(id_cols),
      names_from  = DATA_TYPE_SH,
      values_from = c(DATA_VALUE, DATA_FLAG),
      names_glue  = "{DATA_TYPE_SH}{ifelse(.value == 'DATA_FLAG', '_flag', '')}"
    )

  cat("Wide data dimensions:", dim(wide_data), "\n")

  return(wide_data)
}

#' Summarize missing key values in wide climate data
#'
#' Counts `NA` values in the key ID/time columns (`JD` is excluded on purpose)
#' and the number of rows where any key column is `NA`.
#'
#' @param wide_data Wide-format data frame from [create_wide_data()].
#'
#' @return A one-row summary data frame.
#' @examples
#' \dontrun{
#' summarize_missing_keys_wide(wide_data)
#' }
#' @export
summarize_missing_keys_wide <- function(wide_data) {
  # Key ID/time columns to check (exclude JD on purpose)
  key_cols <- c(
    "STATION_ID",
    "STATION_NAME",
    "CD_YEAR",
    "CD_MONTH",
    "CD_DAY",
    "CD_TIME",
    "CD_TIME_SEC_FR_MIDNIGHT"
  )

  # Safety check: warn if any expected columns are missing
  existing_key_cols <- intersect(key_cols, names(wide_data))
  missing_key_cols  <- setdiff(key_cols, names(wide_data))

  if (length(missing_key_cols) > 0) {
    warning(
      "These expected columns are missing in wide_data: ",
      paste(missing_key_cols, collapse = ", ")
    )
  }

  wide_data %>%
    dplyr::summarise(
      n_rows = dplyr::n(),
      # count NAs per key column
      dplyr::across(
        dplyr::all_of(existing_key_cols),
        ~ sum(is.na(.x)),
        .names = "n_na_{.col}"
      ),
      # count rows where ANY key column is NA
      n_rows_with_any_na_key = sum(
        dplyr::if_any(dplyr::all_of(existing_key_cols), is.na)
      )
    )
}

#' Clean flag columns
#'
#' Replaces character `"NA"` values with real `NA` in all columns ending in
#' `_flag`.
#'
#' @param wide_data Wide-format data frame from [create_wide_data()].
#'
#' @return The data frame with cleaned flag columns.
#' @examples
#' \dontrun{
#' wide_data <- clean_flag_columns(wide_data)
#' }
#' @export
clean_flag_columns <- function(wide_data) {

  # Identify all flag columns (those ending in "_flag")
  flag_cols <- grep("_flag$", names(wide_data), value = TRUE)

  if (length(flag_cols) == 0) {
    message("No flag columns found.")
    return(wide_data)
  }

  # Replace any character "NA" with actual NA
  wide_data <- wide_data %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(flag_cols),
        ~ dplyr::na_if(.x, "NA")
      )
    )

  return(wide_data)
}

#' Remove flagged data
#'
#' Sets values to `NA` where their flag is one of `"UQ"`, `"QC_CT"`, `"QC"`,
#' `"QC_SSM"` or `"QC_SS"`. Values flagged `"QC_PSM"` are kept and should be
#' evaluated manually.
#'
#' @param wide_data Wide-format data frame from [create_wide_data()].
#' @param cd_data_types Data types lookup table from the climate database
#'   (`ECC_CLIMATE.CD_DATA_TYPES_LUT`), with a `DATA_TYPE_SH` column.
#'
#' @return The cleaned data frame.
#' @examples
#' \dontrun{
#' cleaned_data <- remove_flagged_data(wide_data, cd_data_types)
#' }
#' @export
remove_flagged_data <- function(wide_data, cd_data_types) {

  remove_flags <- c("UQ", "QC_CT", "QC", "QC_SSM", "QC_SS")

  data_cols <- cd_data_types$DATA_TYPE_SH[cd_data_types$DATA_TYPE_SH %in% names(wide_data)]

  clean_data <- wide_data

  for (i in data_cols) {

    data_flag <- i %>%
      stringr::str_c("_flag")

    if (!data_flag %in% names(clean_data)) next

    clean_data[[i]] <- ifelse(clean_data[[data_flag]] %in% remove_flags, NA, clean_data[[i]])
  }

  clean_data
}

#' Save wide climate data as one file per site
#'
#' @param wide_data Wide-format data frame.
#' @param id_col Character. Station ID column.
#' @param name_col Character. Station name column.
#' @param output_dir Character. Directory where the files are saved (created
#'   if needed).
#'
#' @return The station IDs (invisibly).
#' @examples
#' \dontrun{
#' save_wide_data_per_site(wide_data, output_dir = save_path)
#' }
#' @export
save_wide_data_per_site <- function(wide_data,
                                    id_col = "STATION_ID",
                                    name_col = "STATION_NAME",
                                    output_dir = getwd()) {
  # Ensure required columns exist
  if (!id_col %in% names(wide_data)) {
    stop("Column ", id_col, " not found in wide_data.")
  }
  if (!name_col %in% names(wide_data)) {
    stop("Column ", name_col, " not found in wide_data.")
  }

  # Create output directory if needed
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Get unique station IDs
  station_ids <- unique(wide_data[[id_col]])

  for (sid in station_ids) {
    # Subset data for this site
    site_data <- wide_data[wide_data[[id_col]] == sid, ]

    # Get the (first) station name for nicer filenames
    site_name <- unique(site_data[[name_col]])[1]

    # Build a safe file name: replace spaces and problematic characters
    safe_name <- gsub("[^A-Za-z0-9_]+", "_", site_name)
    safe_id   <- gsub("[^A-Za-z0-9_]+", "_", as.character(sid))

    file_name <- paste0(safe_id, "_", safe_name, ".rds")
    file_path <- file.path(output_dir, file_name)

    # Save this site's data
    saveRDS(site_data, file_path)
  }

  message("Saved ", length(station_ids), " site files to: ", normalizePath(output_dir))

  invisible(station_ids)
}
