#' Standard elevation raster: topography, bathymetry and ice
#'
#' `world_elevation()` returns the standard elevation raster of islemapR: land
#' elevation, ocean depth and ice of the whole Earth in the Spilhaus
#' projection (`ESRI:54099`), with 24 km cells. It is made from ETOPO 2022 and
#' matches the colour scales [scale_fill_islemap()] and the vector layers
#' [world_land] and [world_ocean]: every land cell has a topography
#' value and every sea cell a bathymetry value, without gaps along the coast.
#'
#' The layers (all in metres):
#'
#' * `"topobathy"`: land and sea in one raster. Use
#'   `scale_fill_islemap("topobathy")`.
#' * `"bathymetry"`: depth of the sea floor, sea cells only (at most 0 m).
#'   Below the ice shelves of Antarctica it is the sea floor under the ice.
#'   Use `scale_fill_islemap("bathymetry")`.
#' * `"topography"`: elevation of the land, land cells only. On ice sheets
#'   (Greenland, Antarctica) it is the top of the ice. A few land cells lie
#'   below sea level, e.g. the Caspian Sea (-28 m). Use
#'   `scale_fill_islemap("topography")`.
#' * `"ice_thickness"`: thickness of the ice sheets, glaciers and ice shelves
#'   (more than 10 m).
#' * `"ice_surface"`: elevation of the top of the ice, where there is ice.
#'   Draw it on top of the topography with `scale_fill_islemap("ice")`.
#'
#' Cells outside the selected layer and in the undefined corners of the
#' square are `NA` (transparent in the map).
#'
#' @section How the raster was made:
#' The ETOPO 2022 surface and bed elevation (60 arc-seconds) were projected
#' to an 8 km Spilhaus grid and averaged to 24 km cells. Land and sea were
#' split with [world_land] and [world_ocean]: sea cells take the bed
#' elevation (at most 0 m), land cells the surface elevation. See
#' `data-raw/world_elevation.R` for the full workflow. For more detail, e.g.
#' in zoomed maps, project the original ETOPO 2022 files yourself with
#' [spilhaus_project()].
#'
#' @param layer The layer to return: `"topobathy"` (default),
#'   `"bathymetry"`, `"topography"`, `"ice_thickness"` or `"ice_surface"`.
#'
#' @return A `terra::SpatRaster` with one layer, 1391 x 1391 cells of 24 km,
#'   in `ESRI:54099`.
#' @source NOAA National Centers for Environmental Information (2022). ETOPO
#'   2022 15 Arc-Second Global Relief Model. \doi{10.25921/fd45-gt74},
#'   processed for islemapR.
#' @seealso [scale_fill_islemap()], [geom_spilhaus()], [world_land]
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # land and sea in one raster
#' ggplot() +
#'   geom_spilhaus(data = world_elevation()) +
#'   scale_fill_islemap("topobathy")
#'
#' # only the sea floor, land as polygons
#' ggplot() +
#'   geom_spilhaus(data = world_elevation("bathymetry")) +
#'   scale_fill_islemap("bathymetry") +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA)
#' }
world_elevation <- function(layer = c("topobathy", "bathymetry", "topography",
                                      "ice_thickness", "ice_surface")) {
  layer <- match.arg(layer)
  path <- system.file("extdata", "world_elevation.tif", package = "islemapR")
  if (!nzchar(path)) {
    stop("The file world_elevation.tif is missing. Please reinstall islemapR.",
         call. = FALSE)
  }
  r <- terra::rast(path)
  land <- r[["land"]]
  out <- switch(layer,
    topobathy     = r[["elevation"]],
    bathymetry    = terra::mask(r[["elevation"]], land, maskvalues = c(1, NA)),
    topography    = terra::mask(r[["elevation"]], land, maskvalues = c(0, NA)),
    ice_thickness = r[["ice_thickness"]],
    ice_surface   = r[["ice_surface"]]
  )
  names(out) <- layer
  out
}
