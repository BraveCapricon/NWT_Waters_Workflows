#' Split merged climate data into one file per site
#'
#' Renames the columns of the merged ECCC data, corrects the coordinates of
#' Fort McPherson and Tulita, then saves one `<site>.rds` file per
#' `merged_name` in `data_path`.
#'
#' @param df Merged climate data frame (output of [nt_merge()]).
#' @param data_path Character. Directory where the site files are saved.
#'
#' @return A named list of data frames, one per site.
#' @examples
#' \dontrun{
#' df <- readRDS(paste0(data_path, "ECCC_Climate_Data_Merged.rds"))
#' split_dfs <- split_sites(df, data_path = data_path)
#' }
#' @export
split_sites <- function(df, data_path = "./") {

  merged_names <- unique(df$merged_name)

  # rename cols
  {
    names_ECCC_daily <- c(
      "station_name",
      "station_id",
      "station_operator",
      "prov",
      "lat",
      "lon",
      "elev",
      "climate_id",
      "wmo_id",
      "tc_id",
      "date",
      "year",
      "month",
      "day",
      "qual",
      "cool_deg_days",
      "cool_deg_days_flag",
      "dir_max_gust",
      "dir_max_gust_flag",
      "heat_deg_days",
      "heat_deg_days_flag",
      "t_air_max",
      "t_air_max_flag",
      "t_air",
      "t_air_flag",
      "t_air_min",
      "t_air_min_flag",
      "snow_grnd",
      "snow_grnd_flag",
      "spd_max_gust",
      "spd_max_gust_flag",
      "total_precip",
      "total_precip_flag",
      "total_rain",
      "total_rain_flag",
      "total_snow",
      "total_snow_flag",
      "merged_name"
    )
  }
  colnames(df) <- names_ECCC_daily
  df$date <- as.Date(df$date)

  # replace_coordinates function from dependencies_functions
  df <- replace_coordinates(df, "Fort McPherson", 67.45, -134.88)
  df <- replace_coordinates(df, "Tulita", 64.90, -125.57)

  split_dfs <- list() # list to store split df

  for (name in merged_names) {

    subset_df <- df[df$merged_name == name, ]

    split_dfs[[name]] <- subset_df

    filename <- file.path(data_path, paste0(name, ".rds"))

    saveRDS(subset_df, file = filename)
  }

  return(split_dfs)
}

#' Import site files
#'
#' Same as [import_site_data()]: reads one `<site>.rds` file per site from
#' `data_path` and binds them together.
#'
#' @inheritParams import_site_data
#'
#' @return A data frame containing the imported data.
#' @examples
#' \dontrun{
#' site <- c("Wrigley", "Fort Simpson", "Scotty Creek", "Fort Liard", "Sambaa Ke")
#' data <- import_site_files(site, data_path)
#' }
#' @export
import_site_files <- function(site, data_path = "./") {
  data_list <- list()
  for (i in site) {

    filename <- paste0(data_path, i, ".rds")

    data <- readRDS(filename)

    data_list[[i]] <- data

    data <- dplyr::bind_rows(data_list)
  }
  return(data)
}
