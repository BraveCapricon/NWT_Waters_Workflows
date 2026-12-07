#' Summary table of snow survey SWE by site
#'
#' Filters manual snow survey data by surface, flags, density and activity,
#' then summarizes yearly SWE per site and computes percent of normal for the
#' current year.
#'
#' @param data Manual snow survey data (e.g. `md_3`). Needs columns region,
#'   site, year, swe_cm, snow_depth_cm, density, surface_type, activity,
#'   data_flag_1, data_flag_2, longitude, latitude.
#' @param surface Surface type to keep (e.g. "upland").
#' @param minyear,maxyear Normal period bounds (exclusive), e.g. 2000 and 2021.
#' @param flags Data flags to exclude, e.g. `c("Y", "HS")`.
#' @param curmaxyear Current year.
#' @param act Activity code to keep (e.g. "A").
#' @param write Logical; write the table to CSV.
#' @param hdensity Unused; the upper density bound is computed as mean + 3 SD.
#' @param ldensity Lower density threshold.
#' @param file Output CSV path when `write = TRUE`. Defaults to
#'   `~/SummaryTable<curmaxyear>.csv` (your Documents folder on Windows).
#' @return Summary data frame (one row per region/site).
#' @export
SWEsummary <- function(data,
                       surface,
                       minyear,
                       flags,
                       maxyear,
                       curmaxyear,
                       act,
                       write = FALSE,
                       hdensity = NULL,
                       ldensity,
                       file = NULL) {
  densityrange <- data %>%
    dplyr::filter(surface_type == surface,
                  data_flag_1 %!in% flags,
                  data_flag_2 %!in% flags) %>%
    dplyr::select(density)

  meanD <- mean(densityrange$density, na.rm = TRUE)
  SDD <- sd(densityrange$density, na.rm = TRUE)
  upper_bound <- meanD + (3 * SDD)

  df <- data %>%
    dplyr::filter(surface_type == surface,
                  data_flag_1 %!in% flags,
                  data_flag_2 %!in% flags,
                  is.na(density) | density < upper_bound,
                  is.na(density) | density > ldensity,
                  activity == act) %>%
    dplyr::group_by(region, site, year) %>%
    dplyr::summarize(yearlySWE = mean(swe_cm, na.rm = TRUE),
                     yearlydepth = mean(snow_depth_cm, na.rm = TRUE),
                     long = mean(longitude),
                     lat = mean(latitude)) %>%
    dplyr::mutate(rank = dplyr::dense_rank(dplyr::desc(yearlySWE)))

  Table <- df %>%
    dplyr::group_by(region, site) %>%
    dplyr::summarize(yrs = dplyr::n_distinct(year, na.rm = TRUE),
                     yrs2 = dplyr::n_distinct(year[year > minyear & year < maxyear], na.rm = TRUE),
                     meanSWE01_20 = round(mean(yearlySWE[year > minyear & year < maxyear], na.rm = TRUE) * 10, 4),
                     meandepth_cur = round(mean(yearlydepth[year == curmaxyear], na.rm = TRUE), 4),
                     meanSWE_cur = round(mean(yearlySWE[year == curmaxyear], na.rm = TRUE) * 10, 6),
                     meanSWE01_cur = round(mean(yearlySWE[year > minyear], na.rm = TRUE) * 10, 2),
                     meanSWE_allyears = round(mean(yearlySWE[year < curmaxyear], na.rm = TRUE) * 10, 2),
                     pernorm = ((meanSWE_cur / meanSWE01_20) * 100),
                     pernorm_allyrs = ((meanSWE_cur / meanSWE_allyears) * 100),
                     # NA if the site was not surveyed in curmaxyear
                     rank_current = dplyr::first(rank[year == curmaxyear], default = NA),
                     Long = mean(long),
                     Lat = mean(lat)) %>%
    # drop sites with no survey in curmaxyear (older dplyr did this silently)
    dplyr::filter(!is.na(rank_current))

  if (isTRUE(write)) {
    if (is.null(file)) {
      file <- file.path(path.expand("~"), paste0("SummaryTable", curmaxyear, ".csv"))
    }
    utils::write.csv(Table, file = file)
  }

  Table
}

#' Regional boxplot of yearly mean SWE
#'
#' Yearly mean SWE by region, with the selected year highlighted in blue.
#'
#' @param data Manual snow survey data (e.g. `md_3`).
#' @param surface Surface type to keep (e.g. "upland").
#' @param flags Data flags to exclude.
#' @param curyear Year to highlight.
#' @param act Activity code to keep.
#' @param save_path Folder to save the PNG in (defaults to working directory).
#' @param plot_name File name (without extension) for the saved PNG.
#' @param select_year_point_size,historic_point_size Point sizes.
#' @param legend_position Legend position passed to ggplot2.
#' @param save Logical; save the plot as PNG.
#' @param plot_width,plot_height Saved plot size in cm.
#' @param y_min,y_max Optional y-axis limits.
#' @param numbersites Minimum number of sites per region-year.
#' @return ggplot object.
#' @export
regional_boxplot <- function(data,
                             surface,
                             flags,
                             curyear,
                             act,
                             save_path = getwd(),
                             plot_name = "Regional_boxplot",
                             select_year_point_size = 2,
                             historic_point_size = 1,
                             legend_position = c(0.1, 0.95),
                             save = FALSE,
                             plot_width = 16,
                             plot_height = 10,
                             y_min = NA,
                             y_max = NA,
                             numbersites = 1) {
  df <- data %>%
    dplyr::filter(surface_type == surface,
                  data_flag_1 %!in% flags,
                  data_flag_2 %!in% flags,
                  activity == act) %>%
    dplyr::group_by(region, year) %>%
    dplyr::summarize(yearlySWE = mean(swe_cm * 10, na.rm = TRUE),
                     yearlydepth = mean(snow_depth_cm, na.rm = TRUE),
                     no_sites = dplyr::n_distinct(site)) %>%
    dplyr::filter(no_sites >= numbersites)

  df$region[df$region == "Gwich'in"] <- "Inuvialuit-Gwich'in"

  plot <- ggplot2::ggplot(df, ggplot2::aes(x = region, y = yearlySWE, group = region)) +
    ggplot2::geom_boxplot(notch = FALSE, outlier.shape = NA, outlier.colour = NA) +
    ggplot2::geom_jitter(data = df[df$year != curyear, ], colour = "grey", alpha = 0.75,
                         size = historic_point_size) +
    ggplot2::geom_point(data = df[df$year == curyear, ], ggplot2::aes(colour = "blue"),
                        alpha = 1, size = select_year_point_size) +
    ggplot2::theme_classic() +
    ggplot2::scale_colour_manual("", labels = paste(curyear), values = "blue") +
    ggplot2::theme(legend.position = legend_position) +
    ggplot2::labs(title = "", x = "Region", y = "Mean annual SWE (mm)")

  if (!is.na(y_min)) {
    plot <- plot + ggplot2::ylim(y_min, y_max)
  }

  if (isTRUE(save)) {
    ggplot2::ggsave(paste0(plot_name, ".png"), plot = plot, device = "png",
                    path = save_path, scale = 1,
                    width = plot_width, height = plot_height, units = "cm")
  }

  plot
}
