# function to merge ECC and ECCC data together
# note: all data needs to be saved in wd ("allstations_raw.rds", "ECCC_Climate_Data_Merged.rds","sites.csv", OPTIONAL: scotty_clean_daily.rds", "scotty_raw_daily.rds", "FTS_othersites_clean_daily.rds", "FTS_othersites_raw_daly.rds", )

# wd = "C:/Users/maucl/Documents/R_Scripts/Packages/nwtclimate/data"
# filepath = "C:/Users/maucl/Documents/R_Scripts/Packages/nwtclimate/data"

# main function

#' Merge ECC (GNWT) and ECCC climate data
#'
#' Imports the local ECC (GNWT) hourly data and the merged ECCC daily data,
#' flags, cleans and summarizes the ECC data to daily values, then binds it
#' with the ECCC data (plus Scotty Creek and FTS data) and optionally saves
#' clean and raw merged files to `filepath`.
#'
#' @note `scotty_clean_daily`, `scotty_raw_daily`, `FTS_clean_daily` and
#'   `FTS_raw_daily` are currently read from the calling (global) environment -
#'   the code that loads them from `filepath2` / `filepath_name4`-`7` is
#'   commented out. Load these objects before calling the function.
#'
#' @param filepath Character. Directory with the input files; output is saved here.
#' @param filepath2 Character. Directory with the Scotty Creek files.
#' @param filepath_name1 Character. ECC hourly data file (e.g. `"allstations_raw.rds"`).
#' @param filepath_name2 Character. Merged ECCC daily data file
#'   (e.g. `"ECCC_Climate_Data_Merged.rds"`).
#' @param filepath_name4,filepath_name5 Character. Scotty Creek clean/raw daily files.
#' @param filepath_name6,filepath_name7 Character. FTS clean/raw daily files.
#' @param save_files Logical. Save the clean merged file.
#' @param save_files_raw Logical. Save the raw merged file.
#'
#' @return Called for its side effect of saving files.
#' @export
StationMerge<-function(
    filepath,
    filepath2, # Added Feb 18 by MA
    filepath_name1,
    filepath_name2,
    filepath_name4, # Added Feb 18 by MA
    filepath_name5, # Added Feb 18 by MA
    filepath_name6, # Added Mar 12 by MA
    filepath_name7, # Add Mar 12 by MA
    save_files,
    save_files_raw
)



{# Import climate data locally (ECC & ECCC) and ECC sites metadata

  data_ECC <- readRDS(paste0(filepath, "/", filepath_name1))
  data_ECCC <- readRDS(paste0(filepath, "/", filepath_name2))

  data_ECC <- data_ECC %>%
    dplyr::filter((is.na(hour)==FALSE & is.na(date) == FALSE))

  data_ECC$date <- as.Date(data_ECC$date)
  colnames(data_ECCC) <- names_ECCC_daily
  data_ECCC$date <- as.Date(data_ECCC$date)

  data_ECCC <- replace_coordinates(data_ECCC, "Fort McPherson", 67.45, -134.88)
  data_ECCC <- replace_coordinates(data_ECCC, "Tulita", 64.90, -125.57)

  # data_ECC$time <- lubridate::ymd_hms(base::paste(data_ECC$date,base::sprintf("%02d:00:00",data_ECC$hour)))
  # data_ECC$hour <- base::sprintf("%02d:00", data_ECC$hour)

  data_ECC$merged_name <- data_ECC$station_name

  data_ECC_flagged <- flag_data(data_ECC)

  data_ECC_cleaned <-clean_data(data_ECC_flagged)

  data_ECC_cleaned_daily <- summarize_data(data_ECC_cleaned)
  data_ECC_raw_daily <- summarize_data(data_ECC)

  data_ECC_cleaned_daily$day <- as.numeric(data_ECC_cleaned_daily$day)
  data_ECC_raw_daily$day <- as.numeric(data_ECC_raw_daily$day)

  # scotty_clean_daily <- readRDS(paste0(filepath2, "/", filepath_name4))
  # scotty_raw_daily <- readRDS(paste0(filepath2, "/", filepath_name5))
  # scotty_clean_daily$merged_name <- "Scotty Creek"
  # scotty_raw_daily$merged_name <- "Scotty Creek"

  # FTS_clean_daily <- readRDS(paste0(filepath, "/", filepath_name6))
  # FTS_raw_daily <- readRDS(paste0(filepath, "/", filepath_name7))

  newdata_clean <- dplyr::bind_rows(data_ECC_cleaned_daily, scotty_clean_daily)
  data_ECCC_FTS <- dplyr::bind_rows(data_ECCC, FTS_clean_daily)
  merged_data_cleaned <- dplyr::bind_rows(newdata_clean, data_ECCC_FTS)

  newdata_raw <- dplyr::bind_rows(data_ECC_raw_daily, scotty_raw_daily)
  data_ECCC_FTS_raw <- dplyr::bind_rows(data_ECCC, FTS_raw_daily)
  merged_data_raw <- dplyr::bind_rows(newdata_raw, data_ECCC_FTS_raw)

  waterssites = c("Blueberry",
                  "BDL",
                  "Colomac",
                  "Daring FTS",
                  "Daring Lake",
                  "Dempster515",
                  "Dempster85",
                  "Discovery",
                  "Giant Mine",
                  "Harry FTS",
                  "Harry",
                  "Hoarfrost FTS",
                  "ITH FTS",
                  "Lupin",
                  "Mile222",
                  "Nanisivik",
                  "Peel FTS",
                  "Peel",
                  "Pocket",
                  "Salmita",
                  "Silver Bear",
                  "Snare Rapids",
                  "Taglu",
                  "Tibbitt",
                  "Tibbitt Pine",
                  "Tuktoyaktuk",
                  "Walker Bay",
                  "Winter Lake",
                  "YK Ski Club",
                  "Scotty Creek",
                  "Powder Lake",
                  "Yaltea Lake",
                  "Ninelin Lake",
                  "Forestry Lake",
                  "Wrigley")

  `%!in%` = Negate(`%in%`)

  merged_ECCC <- merged_data_cleaned %>%
    dplyr::filter(merged_name %!in% waterssites) %>%
    dplyr::relocate(water_year, .before = year)

  merged_data <- merged_data_cleaned %>%
    dplyr::filter(merged_name %in% waterssites) %>%
    dplyr::relocate(water_year, .before = year)

  data <- rbind(merged_ECCC, merged_data)

  if (save_files) {
    saveRDS(data, file.path(filepath, "Climate_data_clean_merged.rds"))
  } else {
    print("Dataframe not saved to wd")
  }
  if (save_files_raw) {
    saveRDS(merged_data_raw, file.path(filepath, "Climate_data_raw_merged.rds"))
  } else {
    print("raw dataframe not saved to wd")
  }

}
