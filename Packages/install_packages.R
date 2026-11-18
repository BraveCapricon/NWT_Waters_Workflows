# =============================================================================
# Install / re-install the NWT Waters packages from this folder
# =============================================================================
# Dependency chain:  freshet -> hydroclim -> nwtclimate
#   (each package lists the next one in Imports + Remotes, so
#    remotes::install_local("Freshet_Pkg") alone also installs hydroclim and
#    nwtclimate if they are missing - but the Remotes paths point to
#    C:/Users/jad_saade/Documents/NWT_Waters_Scripts/Packages/.)
#
# This script works from any location / user: it installs the three packages
# in dependency order from the folder this script is in. Run it with
#   Rscript install_packages.R          (from this folder), or
#   source("install_packages.R")         in RStudio with this folder as wd.
# Installing with dependencies = NA also installs any missing CRAN/GitHub
# packages (weathercan, gt, ...).
# =============================================================================

pkg_dir <- tryCatch(dirname(normalizePath(sys.frame(1)$ofile)), error = function(e) NULL)
if (is.null(pkg_dir)) {
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grepl("^--file=", args)])
  pkg_dir <- if (length(f)) dirname(normalizePath(f)) else getwd()
}

if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")

for (p in c("nwtclimate_Pkg", "hydroclim_Pkg", "Freshet_Pkg")) {
  message("\n== Installing ", p, " ==")
  remotes::install_local(file.path(pkg_dir, p), dependencies = NA,
                         upgrade = "never", force = TRUE, build_vignettes = FALSE)
}

message("\nInstalled versions:")
for (p in c("nwtclimate", "hydroclim", "freshet")) message("  ", p, " ", packageVersion(p))
