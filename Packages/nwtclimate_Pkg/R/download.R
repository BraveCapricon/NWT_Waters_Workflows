#' Download ECCC climate data for all stations
#'
#' Generic function to download all ECCC climate data (via \pkg{weathercan})
#' for a province/territory and save it as an `.rds` file. Only necessary to
#' do once; this can take multiple hours for large data sets.
#'
#' @param prov_terr Character. Capitalized two-letter abbreviation for a
#'   Canadian province or territory (e.g. `"NT"`). `NULL` downloads all.
#' @param timestep Character. Timestep of the data, one of `"hour"`, `"day"`,
#'   `"month"`.
#' @param start_date Date/Character. Start date (`YYYY-MM-DD`). Defaults to
#'   the start of the record.
#' @param end_date Date/Character. End date (`YYYY-MM-DD`). Defaults to the
#'   end of the record.
#' @param filepath Character. Directory where the file is saved.
#' @param filename Character. File name prefix; the date is appended.
#' @param quiet Logical. Suppress all messages.
#'
#' @return Called for its side effect of saving an `.rds` file.
#' @export
download <- function(
    prov_terr = NULL, # Character. Capitalized two letter abbreviation for province or territory in Canada. 
    timestep = "day", # Character. Timestep of the data, one of "hour", "day", "month"
    start_date = NULL, # Date/Character. The start date of the data in YYYY-MM-DD format. Defaults to start of range.
    end_date = NULL, # Date/Character. The end date of the data in YYYY-MM-DD format. Defaults to end of range.
    filepath = paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/NT_Hydrology/Climate/ECCC_downloaded_data/"),
    filename = "ECCC_Master_Climate_List_Original_Data_", 
    quiet = FALSE # Logical. Suppress all messages
  )
  
{

# Download station list for all stations in selected jurisdiction  
df_stations <- weathercan::stations() %>%
  dplyr::filter(interval == timestep)

if(!is.null(prov_terr)) {
  df_stations <- dplyr::filter(df_stations, prov == prov_terr) 
}

if(!is.null(start_date)) {
  df_stations <- dplyr::filter(df_stations, end >= lubridate::year(start_date))
}

if(!is.null(end_date)) {
  df_stations <- dplyr::filter(df_stations, start <= lubridate::year(end_date))
}

df <- NULL

for(i in seq_along(df_stations$station_id)) {
  df_single <- weathercan::weather_dl(start = start_date,
                                      end = end_date,
                                      station_id = df_stations$station_id[i], 
                                      interval = timestep,
                                      quiet = quiet)
  
  if(quiet == FALSE) {
  print(paste0(df_stations$station_name[i], " successfully downloaded"))
  }
  
  df <- dplyr::bind_rows(df, df_single)
}

file_date = paste0(filename, 
                  lubridate::year(Sys.Date()), "_",
                  round(lubridate::month(Sys.Date()), 1), "_",
                  lubridate::day(Sys.Date()),
                  ".rds")

saveRDS(df, file = paste0(filepath, file_date))

}
