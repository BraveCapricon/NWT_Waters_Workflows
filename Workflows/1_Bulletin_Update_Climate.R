# =============================================================================
# 1. BULLETIN - UPDATE CLIMATE DATA (nwtclimate)
# =============================================================================
# Update the NWT climate dataset in one go: update -> filter -> stitch -> nt_merge
#
# Run order:  1_Bulletin_Update_Climate.R -> 2_Bulletin_Climate.R -> 3_Bulletin_Hydro.R
# (Run_1_2_3_Monthly_Bulletin.bat runs all three automatically and writes a log to logs/)
#
# Run the whole file (Ctrl+Shift+S / Ctrl+Shift+Enter in RStudio), or:
#   Rscript 1_Bulletin_Update_Climate.R
#
# Outputs (in data_path): 4 .rds files + 1 .rda file, plus the per-site files
# written by nt_merge(). 2_Bulletin_Climate.R reads ECCC_Climate_Data_Merged.rds.
# Runtime ~10-15 min.
# =============================================================================

library(nwtclimate)

# 1 - Setup ---------------------------------------------------------------

user <- paste0("C:/Users/", tolower(Sys.getenv("USERNAME")), "/Documents/")

# Folder holding the climate data files (the nwtclimate package folder). Must end with "/".
data_path <- paste0(user, "NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/")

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

start_time <- Sys.time()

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

# 3 - Check ---------------------------------------------------------------
# Make sure the merged file was really rewritten by this run (otherwise the
# climate plots would silently use old data). An error here makes
# Run_1_2_3_Monthly_Bulletin.bat skip 2_Bulletin_Climate.R.

merged_file <- paste0(data_path, merged_data, ".rds")
if (!file.exists(merged_file) || file.mtime(merged_file) < start_time) {
  stop("The merged climate file was not updated by this run: ", merged_file)
}

message("\nClimate update complete. Files saved in: ", data_path)
