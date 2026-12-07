# Builds inst/extdata/shapefiles/nwt_basins.gpkg: the sub-basins used by the
# April 1 snow maps, plus the NWT border, simplified to keep the package small.
# Source: WSC drainage basins (Documents/Shapefiles/<07|10>/<id>/) and the
# ENR NWT boundary, as used in snow_Emma/R/Snow_Mapping_April1_2027.R.
# Run from the package folder:  Rscript data-raw/nwt_basins.R

shp_dir <- file.path(Sys.getenv("USERPROFILE"), "Documents", "Shapefiles")
out     <- "inst/extdata/shapefiles/nwt_basins.gpkg"
tol_m   <- 250 # simplification tolerance (metres)

ids <- c(Hay = "07OB001", Liard = "10ED002", Yellowknife = "07SB002",
         Snare = "07SA002", Slave = "07NC003", Taltson = "07QA001",
         GB = "10JC003", GSL = "10FB004", Peel = "10MC022", Nahanni = "10EB001")

read_one <- function(path) {
  x <- sf::st_read(path, quiet = TRUE)
  x <- sf::st_make_valid(sf::st_zm(x))
  g <- sf::st_union(sf::st_transform(x, 3978))
  # light pre-simplification keeps the differences and buffers below fast
  sf::st_sf(geometry = sf::st_simplify(g, preserveTopology = TRUE, dTolerance = 100))
}
wsc <- lapply(ids, function(id) read_one(file.path(
  shp_dir, substr(id, 1, 2), id, paste0(id, "_DrainageBasin_BassinDeDrainage.shp"))))
mrb <- read_one(system.file("extdata", "shapefiles", "MackenzieRiverBasin_FDA.shp",
                            package = "snow.nwt", mustWork = TRUE))
nwt <- read_one(file.path(shp_dir, "NWT_Boundary", "NWT_ENR_BND_FND.shp"))

# Remove `others` from x. WSC basin edges don't line up exactly, so the
# difference leaves thin slivers along shared borders: shrink by 2 km and
# grow back to drop them.
diff_all <- function(x, others, sliver_m = 2000) {
  g <- sf::st_geometry(x)
  for (o in others) g <- sf::st_difference(g, sf::st_geometry(o))
  g <- sf::st_buffer(sf::st_buffer(g, -sliver_m), sliver_m)
  sf::st_sf(geometry = sf::st_union(g))
}

basins <- list(
  # Mackenzie mainstem: the MRB minus the large tributary basins (as in the April 1 script)
  "Mackenzie Basin"        = diff_all(mrb, wsc[c("Peel", "GB", "Liard")]),
  "Hay Basin"              = wsc$Hay,
  "Liard Basin"            = wsc$Liard,
  "Nahanni Basin"          = wsc$Nahanni,
  "Great Bear Basin"       = wsc$GB,
  # Great Slave Lake local area: GSL minus Slave, Hay and Taltson
  "Great Slave Lake Basin" = diff_all(wsc$GSL, wsc[c("Slave", "Hay", "Taltson")]),
  "Peel Basin"             = wsc$Peel,
  "Taltson Basin"          = wsc$Taltson,
  "Slave River Basin"      = wsc$Slave,
  "Snare Basin"            = wsc$Snare,
  "Yellowknife Basin"      = wsc$Yellowknife,
  "NWT Border"             = nwt
)

wsc_id <- c("Mackenzie Basin" = NA, "Hay Basin" = ids[["Hay"]], "Liard Basin" = ids[["Liard"]],
            "Nahanni Basin" = ids[["Nahanni"]], "Great Bear Basin" = ids[["GB"]],
            "Great Slave Lake Basin" = ids[["GSL"]], "Peel Basin" = ids[["Peel"]],
            "Taltson Basin" = ids[["Taltson"]], "Slave River Basin" = ids[["Slave"]],
            "Snare Basin" = ids[["Snare"]], "Yellowknife Basin" = ids[["Yellowknife"]],
            "NWT Border" = NA)

all <- do.call(rbind, Map(function(nm, x) {
  g <- sf::st_simplify(sf::st_geometry(x), preserveTopology = TRUE, dTolerance = tol_m)
  sf::st_sf(name = nm, wsc_id = unname(wsc_id[nm]), geometry = sf::st_cast(g, "MULTIPOLYGON"))
}, names(basins), basins))
all <- sf::st_make_valid(sf::st_transform(all, 4326))

if (file.exists(out)) file.remove(out)
sf::st_write(all, out, layer = "basins", quiet = TRUE)
message("Wrote ", out, " (", round(file.size(out) / 1e6, 2), " MB)")
