#' @keywords internal
"_PACKAGE"

#' @importFrom magrittr %>%
#' @importFrom rlang .data := !!
#' @importFrom stats acf Box.test qnorm sd
NULL

# Column names used inside dplyr/ggplot2 non-standard evaluation
utils::globalVariables(c(
  "year", "site", "region", "swe_cm", "snow_depth_cm", "density",
  "data_flag_1", "data_flag_2", "surface_type", "activity", "meanswe",
  "n_years", "acf_result", "lb_lag", "p_value", "no_years", "yearlySWE",
  "yearlydepth", "longitude", "latitude", "long", "lat", "meanSWE_cur",
  "meanSWE01_20", "meanSWE_allyears", "no_sites", "basin", "geometry", "Bin"
))
