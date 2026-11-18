# hydroclim

Calculate and plot hydroclimate data for the Northwest Territories: the
hydrographs, lake-level time series, monthly climate boxplots and cumulative
precipitation plots in the NWT monthly water bulletin.

hydroclim reads climate data from the merged ECCC dataset built by the
**nwtclimate** package (`1_Bulletin_Update_Climate.R`). Hydrometric data come from HYDAT
and the ECCC real-time web service through **tidyhydat**.

## Install

```r
# install.packages("remotes")
remotes::install_local("path/to/hydroclim_Pkg", build_vignettes = TRUE)
# or, in RStudio with hydroclim.Rproj open: Build > Install
```

After editing any roxygen (`#'`) comments, regenerate the docs with:

```r
roxygen2::roxygenise()   # or devtools::document()
```

## Use

```r
library(nwtclimate)
library(hydroclim)

# 1. Point hydroclim at the merged climate file written by 1_Bulletin_Update_Climate.R
hydroclim_set_climate_data(
  "C:/Users/<you>/Documents/NWT_Waters_Scripts/Packages/nwtclimate_Pkg/data-raw/ECCC_Climate_Data_Merged.rds"
)

# 2. Plot
hydro_plot_dayofyear("07OB001", "flow", select_years = c(2025, 2026))
GSL_Timeseries(save = FALSE)
clim_plot_monthly("Yellowknife", "precip", select_year = 2026, water_year = FALSE,
                  water_year_start = 4, water_year_end = 9)
```

The monthly bulletin is three scripts in `NWT_Waters_Scripts/Workflows/`
(`1_Bulletin_Update_Climate.R`, `2_Bulletin_Climate.R`, `3_Bulletin_Hydro.R`),
run in order by `Run_1_2_3_Monthly_Bulletin.bat`. All dates/years come from
`bulletin_settings()`. The workflow is described in:

```r
vignette("monthly-bulletin", package = "hydroclim")
```

## Folder layout

| Folder | Contents |
|---|---|
| `R/` | Package functions |
| `vignettes/` | Monthly bulletin workflow |
| `data-raw/` | Old data files (not part of the built package) |
| `dev/to_delete/` | Old/working copies of functions, not built into the package |
