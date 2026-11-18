#' clim_plot_timeseries
#'
#' Plot daily climate data and compare sites (bars for precipitation-type
#' parameters, lines otherwise).
#'
#' @param site Character vector of community names.
#' @param parameter Character. Climate parameter (see [clim_parameter()]).
#' @param start_year,end_year Period to plot.
#' @param select_year Optional extra year to include.
#' @param water_year_start Integer month (1-12) the water year starts in.
#' @param save Logical. Save the plot? Saved to `save_path` if that variable
#'   exists (e.g. in the global environment), otherwise the working directory.
#' @param plot_width,plot_height Plot size in cm.
#' @param dpi Resolution.
#' @param file_name File name without extension.
#' @param extension File extension / device, e.g. `"png"`.
#' @param zoom_x Optional `c(start, end)` Dates to zoom the x-axis.
#' @param zoom_y Optional `c(min, max)` to zoom the y-axis.
#' @return A tibble of the plotted data (the plot is printed).
#' @export

# Function to plot daily climate data and compare sites

clim_plot_timeseries <- function(
    site,
    parameter,
    start_year,
    end_year,
    select_year,
    water_year_start,
    save = FALSE,### Added by JS on July 2026
    plot_width = 16,### Added by JS on July 2026
    plot_height = 10,### Added by JS on July 2026
    dpi = 900,### Added by JS on July 2026
    file_name = "timeseries_plot",### Added by JS on July 2026
    extension = "png",### Added by JS on July 2026
    zoom_x = NULL,
    zoom_y = NULL
    )


 {    # Define variables
      parameter_list <- clim_parameter(parameter = parameter)[[1]]
      plot_title <- clim_parameter(parameter = parameter)[[2]]
      y_axis_title <- clim_parameter(parameter = parameter)[[3]]
      date_range <- paste(start_year, "to", end_year)


  # Gather data
  plot_data <- clim_calc_daily(
    site = site,
    parameter = parameter,
    start_year = start_year,
    end_year = end_year,
    select_year = select_year,
    water_year_start = water_year_start
    )

  dplyr::as_tibble(plot_data)

  plot_data$Site <- ordered(plot_data$Site, site)

    # # Filter data based on site and date range
    # filtered_data <- subset_data(plot_data, site, start_year, end_year)
    #
    # # Select specified parameter from the filtered data
    # selected_data <- filtered_data[, c("Site", "Date", parameter)]

      # Site name for plot title
      plot_site <- ifelse(length(site) == 1, site, paste(site, collapse = " and ", sep = ", "))

      for (i in seq_along(parameter)) {
        # Check if the parameter is one of the specified parameters for geom_bar
        if (parameter[i] %in% c("total_precip", "rain", "total_snow")) {
          # Create a ggplot for the current parameter with geom_bar
          plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Date, y = Value, fill = as.factor(Site))) +
            ggplot2::geom_bar(stat = "identity", position = "stack") +
            ggplot2::labs(title = paste0(plot_site, " ", plot_title),
                          subtitle = paste0(date_range),
                          x = "Date",
                          y = y_axis_title, fill = NULL) +
            ggplot2::scale_x_date() +
            ggplot2::theme_classic() +
            ggplot2::theme(legend.position = ifelse(length(site) > 1, "top", "none"))
        } else {
          # Create a ggplot for the current parameter with geom_line
          plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = Date, y = Value, color = as.factor(Site))) +
            ggplot2::geom_line(linewidth = 0.5) +
            ggplot2::labs(title = paste0(plot_site, " ", plot_title),
                          subtitle = paste0(date_range),
                          x = "Date",
                          y = y_axis_title, color = NULL) +
            ggplot2::scale_x_date() +
            ggplot2::theme_classic() +
            ggplot2::theme(legend.position = ifelse(length(site) > 1, "top", "none"))
        }
        if (!is.null(zoom_x) || !is.null(zoom_y)) {
          plot <- plot +
            ggplot2::coord_cartesian(
              xlim = zoom_x,
              ylim = zoom_y
            )
        }

        print(plot)
        print(zoom_x)
        print(zoom_y)

        ##############
        # --- NEW: SAVE LOGIC ---
        if(save == TRUE) {
          # If multiple parameters, append param name to avoid overwriting files
          suffix <- ifelse(length(parameter_list) > 1, paste0("_", current_param), "")
          full_file_name <- paste0(file_name, suffix, ".", extension)

          ggplot2::ggsave(
            filename = full_file_name,
            plot = plot,
            device = extension,
            path = ifelse(exists("save_path"), save_path, getwd()),
            scale = 1,
            width = plot_width,
            height = plot_height,
            units = "cm",
            dpi = dpi
          )
        }
          ############################
      cat("One plot is output per parameter. See previous plot panes if multiple parameters were input.\n")
    }
    # Create a tibble of data
    selected_data_tibble <- tibble::as_tibble(plot_data)



    return(selected_data_tibble)
  }

#
# clim_plot_timeseries(
#   site = c("Hay River", "Yellowknife", "Fort Simpson"),   # Comparing two sites
#   parameter = "temp",              # Climate parameter to plot
#   start_year = 2020,                      # Start of historical period
#   end_year = 2024,                        # End of historical period
#   select_year = 2024,                     # Target year to focus on/analyze
#   water_year_start = 10,                  # Water year starting in October
#   zoom_x = c(as.Date("2024-06-01"), as.Date("2024-08-31")),
#   zoom_y = c(-10, 35),                    # Zoom y-axis to focus on warm temps
#
#   # Saving parameters:
#   save = TRUE,
#   file_name = "HayRiver_vs_Yellowknife_vs_FortSimpson_Summer2020-2024",
#   extension = "png",
#   plot_width = 18,
#   plot_height = 10,
#   dpi = 600
# )
