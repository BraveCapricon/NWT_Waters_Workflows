# Update the NWT climate dataset in one go: update -> filter -> stitch -> nt_merge
#
# Run the whole file (Ctrl+Shift+S / Ctrl+Shift+Enter in RStudio).
# Outputs (in data_path): 4 .rds files + 1 .rda file, plus the per-site files
# written by nt_merge().

library(nwtclimate)

# 1 - Setup ---------------------------------------------------------------

# Folder holding the climate data files. Must end with "/".
data_path <- "C:/Users/jad_saade/Documents/NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/"

# File names (no extension)
original_data <- "ECCC_Climate_Data"
updated_data  <- paste0(original_data, "_Updated")
filtered_data <- paste0(original_data, "_Filtered")
stitched_data <- paste0(original_data, "_Stitched")
merged_data   <- paste0(original_data, "_Merged")

stopifnot(file.exists(paste0(data_path, updated_data, ".rds")))

# 2 - Run the workflow ----------------------------------------------------
# nwtclimate:: is used explicitly because update()/filter()/merge() share
# names with base/stats/dplyr functions.

step <- function(name, expr) {
  message("\n== ", name, " ==")
  t0 <- Sys.time()
  force(expr)
  message("   done in ", format(round(Sys.time() - t0, 1)))
}

# Step 1 - download new ECCC data and append it to the master file
step("1/4 update", nwtclimate::update(
  filepath    = data_path,
  input_file  = updated_data,
  output_file = updated_data
))

# Step 2 - remove known bad data
step("2/4 filter", nwtclimate::filter(
  filepath    = data_path,
  input_file  = updated_data,
  output_file = filtered_data
))

# Step 3 - stitch station records end to end
step("3/4 stitch", nwtclimate::stitch(
  filepath    = data_path,
  input_file  = filtered_data,
  output_file = stitched_data
))

# Step 4 - gap-fill from backup stations and save the final merged dataset
step("4/4 nt_merge", nwtclimate::nt_merge(
  filepath          = data_path,
  stitch_input_file = stitched_data,
  orig_input_file   = updated_data,
  output_file       = merged_data
))

message("\nClimate update complete. Files saved in: ", data_path)
