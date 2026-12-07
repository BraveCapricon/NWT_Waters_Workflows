#' clim_calc_daily
#'
#' Returns daily time series values of selected climate data in a tibble suitable to calculate monthly and annual summary data
#'
#' @inheritParams clim_compile_daily
#' @param water_year_start Integer month (1-12) the water year starts in
#'   (default `1`, i.e. calendar years). Sets the `WaterYear` and `DayofYear`
#'   columns: `DayofYear` counts from day 1 on the 1st of this month.
#'   A water year is named by the calendar year it **ends** in: with
#'   `water_year_start = 10`, water year 2027 runs 2026-10-01 to 2027-09-30.
#' @return A tibble of daily climate data
#' @export

# Function to produce daily climate data to be summarized

clim_calc_daily <- function(
    site,
    parameter,
    start_year,
    end_year,
    select_year = NA,
    water_year_start = 1
)

{
  # Define variables
  parameter <- clim_parameter(parameter = parameter)[[1]]
  param_operator <- clim_parameter(parameter = parameter)[[5]]

  # Create blank summary data frame
  summary_data <- data.frame()

  # Run a for loop to calculate data for each site and bind rows together
    for(i in site) {
      data <- clim_compile_daily(
        site = i,
        parameter = parameter,
        start_year = start_year,
        end_year = end_year,
        select_year = select_year
      )

      analysis_data <- analysis_prep(data = data,
                                     water_year_start = water_year_start)
      analysis_data <- dplyr::select(analysis_data, -year)
      analysis_data <- dplyr::mutate(analysis_data, Parameter = parameter)

      # Infill Site NA values with Site name
      analysis_data <- dplyr::filter(analysis_data, lubridate::year(Date) >= start_year)
      analysis_data$Site <- i

      # Code in missing days with 0 or 1
      analysis_data <- dplyr::mutate(analysis_data, Count = ifelse(is.na(Value), 1, 0))

      # Write to the summary_data dataframe
      summary_data <- dplyr::bind_rows(summary_data, analysis_data)

    }



  #  OPTIONAL Daily edit
  # # use the line below to manually edit values for empty/NA values from ECCC stations
  #
  if ("Fort Chipewyan" %in% site && grepl("precip", parameter, ignore.case = TRUE)) {
    summary_data$Value[summary_data$Date == "2026-11-02"] <- 1.1
  #  summary_data$Value[summary_data$Date == "2026-07-04"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-05"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-06"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-07"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-08"] <- 2
  #   summary_data$Value[summary_data$Date == "2026-07-09"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-10"] <- 0.5
  #   summary_data$Value[summary_data$Date == "2026-07-11"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-12"] <- 0
  #   summary_data$Value[summary_data$Date == "2026-07-13"] <- 0
   }

  # # -----------------

  dplyr::as_tibble(summary_data)
}


# # Example ----
# Ft_Simp <-clim_calc_daily( site = "Fort Simpson",
#                                 parameter = "precip",
#                                 start_year = 1950,
#                                 end_year = 2025,
#                                 select_year = 2026,
#                                 water_year_start = 1)
#
#
# Ft_Simp
