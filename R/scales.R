#' Standard colour scales for topography, bathymetry and ice
#'
#' Continuous ggplot2 colour scales based on the standard colour ramps of
#' islemapR (see [islemap_palette()]). Each colour stands for a fixed value in
#' metres, so maps with different data ranges remain comparable. Values
#' outside `limits` get the colour of the nearest end of the ramp; `NA` cells
#' are transparent, so topography and bathymetry can be layered.
#'
#' * `scale_*_topography()`: land elevation, -1500 to 9000 m
#' * `scale_*_bathymetry()`: ocean depth, -11000 to 0 m
#' * `scale_*_ice()`: ice surface elevation, 0 to 5000 m
#' * `scale_*_topobathy()`: one raster covering land and sea, -11000 to
#'   9000 m (bathymetry up to 0 m, topography from 1 m)
#'
#' Use the `fill` versions for rasters ([geom_spilhaus()], `geom_raster()`)
#' and the `colour` versions for points and lines.
#'
#' @section Several rasters in one map:
#' ggplot2 allows only one fill scale per plot. To combine layers with
#' different ramps, e.g. topography, bathymetry and ice, either
#' * put `ggnewscale::new_scale_fill()` between the layers (see examples), or
#' * merge topography and bathymetry into one raster and use
#'   `scale_fill_topobathy()`.
#'
#' `scale_fill_ice()` is meant for the *ice surface elevation*, drawn on top
#' of the topography where there is ice, e.g.
#' `terra::mask(topography, ice_thickness)`.
#'
#' @param name Title of the legend.
#' @param limits Value range of the scale in metres. Defaults to the full
#'   range of the ramp. Smaller limits zoom into the ramp; the colours stay
#'   attached to the same values.
#' @param na.value Colour for missing values. Defaults to transparent.
#' @param oob Function handling values outside `limits`. Defaults to
#'   [scales::squish()].
#' @param guide Legend type, see [ggplot2::guides()].
#' @param ... Other arguments passed to [ggplot2::scale_fill_gradientn()],
#'   e.g. `breaks` or `labels`.
#'
#' @return A ggplot2 continuous scale.
#' @seealso [islemap_palette()], [geom_spilhaus()]
#' @name scale_topography
#' @examples
#' \dontrun{
#' library(ggplot2)
#' # rasters in ESRI:54099, e.g. the prepared ETOPO 2022 standard rasters
#' topography <- terra::rast("ETOPO_2022_v1_topography_ESRI54099_res10000.tif")
#' bathymetry <- terra::rast("ETOPO_2022_v1_bathymetry_ESRI54099_res10000.tif")
#' ice_thickness <- terra::rast("ETOPO_2022_v1_ice_ESRI54099_res10000.tif")
#'
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_bathymetry()
#'
#' # one elevation raster for land and sea
#' elevation <- terra::cover(bathymetry, topography)
#' ggplot() +
#'   geom_spilhaus(data = elevation) +
#'   scale_fill_topobathy()
#'
#' # topography, bathymetry and ice surface with their own scales
#' ice_surface <- terra::mask(topography, ice_thickness)
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_bathymetry() +
#'   ggnewscale::new_scale_fill() +
#'   geom_spilhaus(data = topography) +
#'   scale_fill_topography() +
#'   ggnewscale::new_scale_fill() +
#'   geom_spilhaus(data = ice_surface) +
#'   scale_fill_ice()
#'
#' # point data coloured by elevation
#' sites <- sf::st_as_sf(
#'   data.frame(name = c("Azores", "Galapagos", "Hawaii", "Mauritius"),
#'              lon  = c(-28.0, -90.5, -155.5, 57.6),
#'              lat  = c(38.5, -0.6, 19.6, -20.3)),
#'   coords = c("lon", "lat"), crs = 4326
#' )
#' sites$elevation <- c(2351, 1707, 4205, 828)  # highest peak, m
#' ggplot() +
#'   geom_spilhaus(data = world_land, fill = "grey90", colour = NA) +
#'   geom_spilhaus(aes(colour = elevation), data = sites, size = 3) +
#'   scale_colour_topography()
#' }
NULL

# Builds a continuous scale from a named standard ramp for any aesthetic.
islemap_scale <- function(palette, aesthetics, name, limits, na.value, oob,
                          guide, ...) {
  pal <- islemap_palettes[[palette]]
  if (is.null(limits)) {
    limits <- range(pal$value)
  }
  if (length(limits) != 2L || !is.numeric(limits) ||
      any(!is.finite(limits)) || limits[1] >= limits[2]) {
    stop("`limits` must be two increasing finite numbers.", call. = FALSE)
  }
  ggplot2::scale_colour_gradientn(
    name = name,
    colours = pal$color,
    values = scales::rescale(pal$value, from = limits),
    limits = limits,
    na.value = na.value,
    oob = oob,
    guide = guide,
    aesthetics = aesthetics,
    ...
  )
}

# fill ------------------------------------------------------------------------

#' @rdname scale_topography
#' @export
scale_fill_topography <- function(name = "Elevation (m)", limits = NULL,
                                  na.value = NA, oob = scales::squish,
                                  guide = "colourbar", ...) {
  islemap_scale("topography", "fill", name, limits, na.value, oob, guide, ...)
}

#' @rdname scale_topography
#' @export
scale_fill_bathymetry <- function(name = "Depth (m)", limits = NULL,
                                  na.value = NA, oob = scales::squish,
                                  guide = "colourbar", ...) {
  islemap_scale("bathymetry", "fill", name, limits, na.value, oob, guide, ...)
}

#' @rdname scale_topography
#' @export
scale_fill_ice <- function(name = "Ice surface (m)", limits = NULL,
                           na.value = NA, oob = scales::squish,
                           guide = "colourbar", ...) {
  islemap_scale("ice", "fill", name, limits, na.value, oob, guide, ...)
}

#' @rdname scale_topography
#' @export
scale_fill_topobathy <- function(name = "Elevation (m)", limits = NULL,
                                 na.value = NA, oob = scales::squish,
                                 guide = "colourbar", ...) {
  islemap_scale("topobathy", "fill", name, limits, na.value, oob, guide, ...)
}

# colour ----------------------------------------------------------------------

#' @rdname scale_topography
#' @export
scale_colour_topography <- function(name = "Elevation (m)", limits = NULL,
                                    na.value = NA, oob = scales::squish,
                                    guide = "colourbar", ...) {
  islemap_scale("topography", "colour", name, limits, na.value, oob, guide, ...)
}

#' @rdname scale_topography
#' @export
scale_colour_bathymetry <- function(name = "Depth (m)", limits = NULL,
                                    na.value = NA, oob = scales::squish,
                                    guide = "colourbar", ...) {
  islemap_scale("bathymetry", "colour", name, limits, na.value, oob, guide, ...)
}

#' @rdname scale_topography
#' @export
scale_colour_ice <- function(name = "Ice surface (m)", limits = NULL,
                             na.value = NA, oob = scales::squish,
                             guide = "colourbar", ...) {
  islemap_scale("ice", "colour", name, limits, na.value, oob, guide, ...)
}

#' @rdname scale_topography
#' @export
scale_colour_topobathy <- function(name = "Elevation (m)", limits = NULL,
                                   na.value = NA, oob = scales::squish,
                                   guide = "colourbar", ...) {
  islemap_scale("topobathy", "colour", name, limits, na.value, oob, guide, ...)
}

# American spelling aliases, as in ggplot2 ------------------------------------

#' @rdname scale_topography
#' @export
scale_color_topography <- scale_colour_topography

#' @rdname scale_topography
#' @export
scale_color_bathymetry <- scale_colour_bathymetry

#' @rdname scale_topography
#' @export
scale_color_ice <- scale_colour_ice

#' @rdname scale_topography
#' @export
scale_color_topobathy <- scale_colour_topobathy
