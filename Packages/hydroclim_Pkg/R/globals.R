# Column names used inside dplyr/ggplot2 (non-standard evaluation), plus the
# optional user-level `save_path` / `station_number` variables some functions
# look up. Declared here so R CMD check does not report them as undefined.
utils::globalVariables(c(
  ".", "CalendarYear", "Count", "Date", "Date_Time", "DayofYear", "Max", "Min",
  "Missing", "MissingDays", "Month", "MonthName", "P10", "P25", "P75", "P90",
  "P_value", "Parameter", "Q10", "Q25", "Q75", "Q90", "QP10", "QP25", "QP75",
  "QP90", "STATION_NUMBER", "Sen_slope", "Site", "Station", "Value",
  "WaterYear", "Year", "clean_name", "cum_value", "current_param", "day",
  "dayofyear", "lat", "lon", "m3_per_year", "mean_temp", "merged_name",
  "month", "new_day", "prov", "record_length", "save_path", "station_name",
  "station_number", "t_air", "total_precip", "total_snow", "value_monthly",
  "value_normal", "value_percent_normal", "value_rank", "value_select_year",
  "year"
))
