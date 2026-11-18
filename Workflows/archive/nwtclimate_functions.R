# this sources all the external R script files (32 in total)

# 1 - Setup  ----

# Define Directory
user <- "C:/Users/jad_saade/"
wf_path <- paste0(user, "Documents/R_Scripts/Functions/Workflows/") # directory for workflow scripts

package_path     <- paste0(user, "Documents/R_Scripts/Packages/")
nwtclimate_path  <- paste0(package_path, "nwtclimate/") # Climate processing functions
hydroclim_path   <- paste0(package_path, "hydroclim/")  # Hydro/clim-related processing functions
R_path           <- paste0("R/")
data_path        <- paste0(nwtclimate_path, "data/")     # Directory to story climate data

# 2- File names for the processed climate data files ----

original_data <- "ECCC_Climate_Data"
updated_data  <- paste0(original_data, "_Updated")
filtered_data <- paste0(original_data, "_Filtered")
stitched_data <- paste0(original_data, "_Stitched")
merged_data   <- paste0(original_data, "_Merged")
#merged_data_clean = paste0("Climate_data_clean_merged") # newly added MA

# Define file extension
extension <- ".rds" # used to save only 1 object

# 3- nwtclimate R Package ----
## 3.1 Utility Functions ----
# Functions and data - Load Data Dependencies & Climate Processing Functions (2 dependencies)
# These scripts prepare dependencies and contain hydro/climate functions 
# These are foundational files that typically prepare and standardize the environment for the rest of your workflow. 
source(paste0(nwtclimate_path, R_path, "dependencies_data.R"))
source(paste0(nwtclimate_path, R_path, "dependencies_functions.R"))

## 3.2 Load Old and Update climate ----
# 4 steps to update climate
source(paste0(nwtclimate_path, R_path, "update.R")) # checks last date of ECCC_climate data rds avaialable and adds more recent data since the last date
source(paste0(nwtclimate_path, R_path, "filter.R")) # filter know errors in record 
source(paste0(nwtclimate_path, R_path, "stitch.R")) # adds years to the start - it glues data end to end (makes timeline longer) - it looks for data BEFORE the first day of your primary station'
source(paste0(nwtclimate_path, R_path, "nt_merge.R")) # # it gap fills from different stations (other than priority station) - glues data on top of existing dates making data more complete 
# e.g., finds a week gap in 2010 in the dataset (record 1990-2023), and gap fills it so we have a complete dataset
source(paste0(nwtclimate_path, R_path, "split_sites.R")) # Added on 23 April 2026

## 3.3 FTS Supplementary Climate -----
source(paste0(nwtclimate_path, R_path, "FTS_download_function.R"))

# 4- hydroclim R package -----
## 4.1 - Hydro Functions -----
### 4.1.1 - Load/Download and Compile ----
source(paste0(hydroclim_path, R_path, "hydro_compile_daily.R")) # initial download from tidyhydat (RAW DATA)

### 4.1.2 Utility functions -----
source(paste0(hydroclim_path, R_path, "hydroclim_load.R")) # (Script of several FUNCTIONS) calls certain "utility" functions (used for plots/data download)
source(paste0(hydroclim_path, R_path, "hydro_filter.R")) # - ER added - Filters out bad data (station-specific for outliers in data)

### 4.1.3 - Calculations -----
source(paste0(hydroclim_path, R_path, "hydro_calc_daily.R")) # applies the analysis_prep() function on the hydro_compile_daily results (no longer raw - NOT 100% yet ready to be analyzed)
source(paste0(hydroclim_path, R_path, "hydro_calc_dayofyear.R")) # applies nwt_specific cleanups before analyzing: filters such as hydro_filter (outlier filters) and after_bennett (dates) and adds stats columns to data

### 4.1.4 - Hydro Plots  -----
source(paste0(hydroclim_path, R_path, "hydro_plot_dayofyear.R")) #  Plots daily values of hydrometric data relative to historic values for each day of year

## 4.2 Climate Functions -----
### 4.2.1 - Load and Compile from nwtclimate ----
source(paste0(hydroclim_path, R_path, "clim_compile_daily.R")) #' reads the "ECCC_Climate_Data.merged.rds" data file and Returns daily values of selected climate data

### 4.2.2 Climate Calculations -----
# source(paste0(nwtclimate_path, R_path, "merge_ECC_ECCC.R")) ## to be added - MA
source(paste0(hydroclim_path, R_path, "clim_calc_daily.R"))
source(paste0(hydroclim_path, R_path, "clim_calc_monthly.R")) #  Returns a boxplot of monthly climate data
source(paste0(hydroclim_path, R_path, "clim_calc_annual.R"))

## 4.2.5 Climate Plotting Functions (9 climate plotting functions)
source(paste0(hydroclim_path, R_path, "clim_plot_monthly.R")) # Returns a boxplot of monthly climate data
source(paste0(hydroclim_path, R_path, "clim_plot_annual.R"))
source(paste0(hydroclim_path, R_path, "clim_plot_timeseries.R")) # Plot daily climate data and compare sites
source(paste0(hydroclim_path, R_path, "clim_plot_dayofyear.R"))
source(paste0(hydroclim_path, R_path, "clim_plot_to_date_JS.R")) # - JS added (stopped hardcoding title/subtitle in function, but now in argument and more automatic)

## 4.3 Mapping Functions (TO CLEAN/CHECK) -----
# source(paste0(hydroclim_path, R_path, "hydro_map_basins.R"))
# source(paste0(hydroclim_path, R_path, "hydro_map_basins_working.R"))
# source(paste0(hydroclim_path, R_path, "hydro_map_cum_flows.R"))

## 4.4 GSL Lake Levels Functions -----
source(paste0(hydroclim_path, R_path, "GSL_Timeseries.R"))
source(paste0(hydroclim_path, R_path, "GBL_Timeseries.R")) # added by JS

