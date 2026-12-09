# ------------------------------------------------------------------
# Build the standard elevation raster `inst/extdata/world_elevation.tif`
# (read with world_elevation()) from ETOPO 2022 (60 arc-second version).
#
#   surface : ETOPO 2022 surface elevation (top of the ice sheets)
#   bed     : ETOPO 2022 bedrock elevation (below the ice)
#
# Steps
# 1. Project surface and bed to an 8 km Spilhaus grid with
#    spilhaus_project() (bilinear) and average 3 x 3 cells to 24 km.
#    24 km divides the side of the square exactly (1391 x 1391 cells).
# 2. Split land and sea with the package data world_land / world_ocean
#    (cell centres), so the raster matches the vector layers without gaps:
#      sea  : bed, at most 0 m (bed also gives the sea floor below the
#             ice shelves)
#      land : surface
# 3. Ice thickness = surface - bed, where it is more than 10 m and the
#    surface is above sea level (ice sheets, glaciers and ice shelves).
#    Ice surface = surface there.
#
# The file has four layers (16-bit integers, metres):
#   elevation, ice_thickness, ice_surface, land (1 = land, 0 = sea)
# Cells in the undefined corners of the square are NA.
#
# Original data: NOAA National Centers for Environmental Information
#   (2022). ETOPO 2022 15 Arc-Second Global Relief Model.
#   https://doi.org/10.25921/fd45-gt74
#
# Run from the package root after data-raw/world_regions.R:
#   source("data-raw/world_elevation.R")
# ------------------------------------------------------------------

library(terra)
devtools::load_all()

in_dir <- file.path("..", "data_input", "ETOPO")
surface_ll <- rast(file.path(in_dir, "ETOPO_2022_v1_60s_N90W180_surface.tif"))
bed_ll     <- rast(file.path(in_dir, "ETOPO_2022_v1_60s_N90W180_bed.tif"))

# ---- 1. project and average -----------------------------------------
fine <- spilhaus_project(c(surface_ll, bed_ll), res = 8000, method = "bilinear")
stopifnot(nrow(fine) == 4173)
x <- aggregate(fine, fact = 3, fun = "mean", na.rm = TRUE)
names(x) <- c("surface", "bed")
stopifnot(nrow(x) == 1391, all(abs(res(x) - 24000) < 1e-6))

# ---- 2. land and sea -------------------------------------------------
land  <- rasterize(vect(world_land), x, field = 1)
ocean <- rasterize(vect(world_ocean), x, field = 1)
inside <- !is.na(land) | !is.na(ocean)

# fill single empty cells (e.g. along the date line) from their neighbours
fill <- function(r) {
  for (i in 1:5) {
    if (global(is.na(r) & inside, "sum", na.rm = TRUE)[[1]] == 0) break
    r <- focal(r, w = 3, fun = "mean", na.policy = "only", na.rm = TRUE)
  }
  r
}
surface <- fill(x[["surface"]])
bed     <- fill(x[["bed"]])

elevation <- ifel(!is.na(land), surface, ifel(!is.na(ocean), min(bed, 0), NA))

# ---- 3. ice ------------------------------------------------------------
thickness <- surface - bed
# ice lies above sea level; deeper differences between surface and bed are
# artefacts of averaging along the coasts
ice <- inside & thickness > 10 & surface > 0
ice_thickness <- ifel(ice, thickness, NA)
ice_surface   <- ifel(ice, surface, NA)

land_layer <- ifel(!is.na(land), 1, ifel(!is.na(ocean), 0, NA))

out <- round(c(elevation, ice_thickness, ice_surface, land_layer))
names(out) <- c("elevation", "ice_thickness", "ice_surface", "land")

# checks: no gaps on land or sea, sea at most 0 m
stopifnot(global(is.na(out[["elevation"]]) & inside, "sum", na.rm = TRUE)[[1]] == 0)
stopifnot(global(ifel(out[["land"]] == 0, out[["elevation"]], NA), "max",
                 na.rm = TRUE)[[1]] <= 0)

# ---- save ----------------------------------------------------------------
dir.create(file.path("inst", "extdata"), showWarnings = FALSE)
writeRaster(out, file.path("inst", "extdata", "world_elevation.tif"),
            datatype = "INT2S", overwrite = TRUE,
            gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9"))
