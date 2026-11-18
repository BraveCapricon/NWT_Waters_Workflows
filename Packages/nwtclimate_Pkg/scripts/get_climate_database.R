#Script to get climate database files - MEMORY EFFICIENT VERSION
# The functions used here (create_wide_data(), clean_flag_columns(), etc.) live in the nwtclimate package
library(nwtclimate)
library(magrittr)
library(dplyr)
library(tidyr)

connection <- odbc::dbConnect(drv = odbc::odbc(), dsn = "", uid = "", pwd = "")
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")
save_path <- paste0(user, "R_Scripts/Packages/nwtclimate/data/")

#stations table
cd_stations<-odbc::dbGetQuery(connection, "SELECT * FROM ECC_CLIMATE.CD_STATIONS")

#data flags table
cd_data_flags<-odbc::dbGetQuery(connection, "SELECT * FROM ECC_CLIMATE.CD_DATA_FLAGS_LUT")

#data types table
cd_data_types<-odbc::dbGetQuery(connection, "SELECT * FROM ECC_CLIMATE.CD_DATA_TYPES_LUT")

#data tables
Table0<-odbc::dbGetQuery(connection, "SELECT * FROM ECC_CLIMATE.CD_CLIMATE_DATA_0") #this step takes awhile, could filter down based on station here 
Table3<-odbc::dbGetQuery(connection, "SELECT * FROM ECC_CLIMATE.CD_CLIMATE_DATA_3")
Table1<-odbc::dbGetQuery(connection, "SELECT * FROM ECC_CLIMATE.CD_CLIMATE_DATA_1")

#optional save
#change paths as needed
saveRDS(Table0, paste0(save_path, "PROD_Table0", Sys.Date(), ".rds"))
saveRDS(Table1, paste0(save_path, "PROD_Table1", Sys.Date(), ".rds"))
saveRDS(Table3, paste0(save_path, "PROD_Table3", Sys.Date(), ".rds"))

merged_data <- rbind(Table0, Table1, Table3)

#left join station_id using station name
merged_data <- merged_data %>%
  dplyr::left_join(cd_stations %>% dplyr::select(STATION_NAME, STATION_ID), by = c("STATION_ID"))

#left join variable name using data type list
merged_data <- merged_data %>%
  dplyr::left_join(cd_data_types %>% dplyr::select(DATA_TYPE_SH, DATA_TYPE_ID), by = c("DATA_TYPE_ID"))

#left join flag flag_col based on flag list
merged_data <- merged_data %>%
  dplyr::left_join(cd_data_flags %>% dplyr::select(DATA_FLAG, DATA_FLAG_ID), by = c("DATA_FLAG_ID"))

# function using pivot wider

# create_wide_data() - see nwtclimate package

wide_data <- create_wide_data(merged_data)

#check data for NA values
# summarize_missing_keys_wide() - see nwtclimate package
summarize_missing_keys_wide(wide_data)

# Clean up the data
# clean_flag_columns() - see nwtclimate package
wide_data <- clean_flag_columns(wide_data)

# Remove flagged data from dataset
# remove_flagged_data() - see nwtclimate package

cleaned_data <- remove_flagged_data(wide_data, cd_data_types)

# Save the data
saveRDS(wide_data, paste0(save_path, "wide_data.RDS"))

# Save the cleaned version - note that QC flag QC_PSM still remains and should be evaluated manually within excel by the user
saveRDS(cleaned_data, paste0(save_path, "cleaned_data.RDS"))

# Save the data - as individual sites

# save_wide_data_per_site() - see nwtclimate package

save_wide_data_per_site(
  wide_data   = wide_data,
  id_col      = "STATION_ID",
  name_col    = "STATION_NAME",
  output_dir  = paste0(save_path)
)

#or for cleaned data

save_wide_data_per_site(
  wide_data   = cleaned_data,
  id_col      = "STATION_ID",
  name_col    = "STATION_NAME",
  output_dir  = paste0(save_path)
)

# Test the output
cat("Final data dimensions:", dim(wide_data), "\n")
cat("Column names:\n")
print(names(wide_data))
cat("First few rows:\n")
print(head(wide_data)) 


