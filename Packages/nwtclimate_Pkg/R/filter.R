#' Filter out known bad data for specific stations
#'
#' Step 2 of the update workflow. Removes:
#' * bad quality snow data at 51058 (Yellowknife A), 2019-09-01 to
#'   2022-04-30 - erroneously low data from the Lambrecht heated tipping bucket;
#' * bad precipitation data at 43004 (Norman Wells Climate), 2015-07-12 to
#'   2016-04-05 - grossly inflated values.
#'
#' @note This function masks [stats::filter()] and `dplyr::filter()` when the
#'   package is attached. Inside other code, use `dplyr::filter()` explicitly.
#'
#' @param filepath Character. Directory of the input and output files.
#' @param input_file Character. Input file name (without extension).
#' @param output_file Character. Output file name (without extension).
#' @param extension Character. File extension.
#'
#' @return Called for its side effect of saving the filtered file.
#' @examples
#' \dontrun{
#' filter(filepath = data_path,
#'        input_file = "ECCC_Climate_Data_Updated",
#'        output_file = "ECCC_Climate_Data_Filtered")
#' }
#' @export
filter <- function(
    filepath,
    input_file,
    output_file,
    extension = ".rds"
  )
  
{
  
  # Read in current data
  
  data <- readRDS(paste0(filepath, input_file, extension))
  
  # Create list of data to filter
  
  # Remove bad quality snow data at 51058 (Yellowknife A)
  # These are erroneously low data from Lambrecht heated tipping bucket
  
  snow_start_51058 <- "2019-09-01"
  snow_stop_51058 <- "2022-04-30"
  
  df <- dplyr::mutate(data, total_precip = ifelse(station_id == 51058 & 
                                                    date >= snow_start_51058 &
                                                    date <= snow_stop_51058 &
                                                    mean_temp < 0,
                                                  NA,
                                                  total_precip))
  
  # Remove bad precipitation data at 43004 (Norman Wells Climate)
  # These are grossly inflated values and do not appear to be accurate
  
  precip_start_43004 <- "2015-07-12"
  precip_stop_43004 <- "2016-04-05"
  
  df <-  dplyr::mutate(df, total_precip = ifelse(station_id == 43004 &
                                                   date >= precip_start_43004 &
                                                   date <= precip_stop_43004,
                                                 NA,
                                                 total_precip))

  
  saveRDS(df, file = paste0(filepath, output_file, extension))
  print(paste0("Congratulations! Climate datafile has been succesfully filtered to ", max(df$date)))
  
}

