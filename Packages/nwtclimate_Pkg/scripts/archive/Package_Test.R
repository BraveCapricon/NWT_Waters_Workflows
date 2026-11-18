setwd("C:/Users/Ryan_Connon/Documents/R_Scripts/Packages/hydroclim")
roxygen2::roxygenise("C:/Users/Ryan_Connon/Documents/R_Scripts/Packages/hydroclim");  

library(hydroclim)
?hydro_plot_daily

devtools::load_all("C:/Users/Ryan_Connon/Documents/R_Scripts/Packages/hydroclim")

hydroclim::hydro_plot_daily(station_number = "07SB001", after_bennett = TRUE, save = T)
hydroclim::hydro_calc_daily(station_number = "07SB001", after_bennett = TRUE)


devtools::install_github("ryanconnon/hydroclim")



getwd()
