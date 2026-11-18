#' Stitch station records together end to end
#'
#' Step 3 of the update workflow. Extends each community's record backwards
#' in time: for each community it takes the full record of the priority
#' station, then adds data from each backup station that is strictly older
#' than the earliest date already in the record. It does **not** gap-fill
#' within the record - that is done by [nt_merge()].
#'
#' Communities and station priority come from the internal objects
#' `locations` and `df_locations`.
#'
#' @param filepath Character. Directory of the input and output files.
#' @param input_file Character. Input file name (without extension).
#' @param output_file Character. Output file name (without extension).
#' @param extension Character. File extension.
#'
#' @return Called for its side effect of saving the stitched file.
#' @examples
#' \dontrun{
#' stitch(filepath = data_path,
#'        input_file = "ECCC_Climate_Data_Filtered",
#'        output_file = "ECCC_Climate_Data_Stitched")
#' }
#' @export
stitch <- function(
    filepath,
    input_file,
    output_file,
    extension = ".rds"
)
  
{
  # Read in current data
  # Run the data_update() function to read in most current data if necessary

  # 1st, load big climate data file -----
  data <- readRDS(paste0(filepath, input_file, extension))
  
  # Change class of all columns

  data[,11] <- as.Date(unlist(data[,11]))
  data[,12] <- as.numeric(unlist(data[,12]))
  data[,13] <- as.numeric(unlist(data[,13]))
  data[,14] <- as.numeric(unlist(data[,14]))

  df <- NULL
  
  # 2nd, Start 1st loop (community loop) ---
  for(i in seq_along(unique(locations))) { # Object 'locations' is required from dependencies_data.R
    
    station_id <- df_locations %>% # Dataframe 'df_locations' is required from dependencies_data.R
      dplyr::filter(location == unique(locations)[i]) 
    
    id <- station_id$station_id
    
      df_1 <- NULL
      
      # 3rd, start 2nd loop (station loop)
      for(j in seq_along(id)) {

        current_id <- id[j]
        # 4th, get all data from priority 1 station ID's
        if(j == 1) { # if its the first station j=1, grab ALLL record for this ID
          df_2 <- data %>%
            dplyr::filter(station_id == current_id)
        #
          } else if(j > 1) { # if its the secondary (or later station, j>1), look at df_1 (which currently holds the data from priority 1 stations)
          prev_min_date <- df_1 %>%
            dplyr::slice(min(which(!is.na(mean_temp)))) # 5th, Find the very first row in df1 where mean_temp (a parameter in rds is empty)
          df_2 <- data %>%
            dplyr::filter(station_id == current_id,
                          date < min(df_1$date)) # 6th, this is where the stitch happens - only give me data from this backup station that is TRICTLY older than the earlier date we have in our master_list (which is the rds file, which is now df1)
        }
        # 7th, now bind these older data to the bottom
        df_1 <- dplyr::bind_rows(df_1, df_2) %>%
          dplyr::arrange(date)
        
      }
      
      df_1 <- df_1 %>%
        dplyr::mutate(merged_name = unique(locations)[i])
      
      df <- dplyr::bind_rows(df, df_1) 
      
    }
  
  df$merged_name <- as.character(df$merged_name)
  
  saveRDS(df, file = paste0(filepath, output_file, extension))
  print(paste0("Congratulations! Climate datafile has been succesfully stitched to ", max(df$date)))
  
}
