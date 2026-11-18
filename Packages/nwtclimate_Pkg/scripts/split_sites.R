# Split updated homogenized data into an rds file for each site
# (split_sites() and import_site_files() are functions in the nwtclimate package)

library(nwtclimate)

# Set file pathways
user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/")
package_path <- paste0(user, "Documents/R_Scripts/Packages/")
nwtclimate_path <- paste0(package_path, "nwtclimate/")
data_path <- paste0(nwtclimate_path, "data/")
savepath <- data_path

original_data = "ECCC_Climate_Data"
merged_data = paste0(original_data, "_Merged")
extension <- ".rds"

df <- readRDS(paste0(data_path, merged_data, extension))

split_dfs <- split_sites(df, data_path = data_path)

## example usage of import_site_files():
# site <- c("Wrigley","Fort Simpson","Scotty Creek","Fort Liard","Sambaa Ke")
# data <- import_site_files(site, data_path)
# test <- import_site_files("Yellowknife", data_path)
