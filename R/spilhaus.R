#' Check the runtime requirement for islemapR
#'
#' @param libname, pkgname Reserved for R's package loading mechanism.
#' @noRd
.onLoad <- function(libname, pkgname) {
  proj_version <- sf::sf_extSoftVersion()[["PROJ"]]
  if (is.na(proj_version) || !nzchar(proj_version) ||
      utils::compareVersion(proj_version, "9.6.2") < 0) {
    stop(
      "islemapR requires PROJ >= 9.6.2, but the linked PROJ version is ",
      proj_version, ". Please update PROJ and reinstall or reload islemapR.",
      call. = FALSE
    )
  }
}

#' Use the Spilhaus projection in ggplot2
#'
#' This is a thin wrapper around [ggplot2::coord_sf()] using the standard
#' `ESRI:54099` WGS 1984 Spilhaus Ocean Map in Square CRS. Spatial layers
#' should retain their source CRS; `coord_sf()` delegates transformation to
#' `sf` and PROJ.
#'
#' @param default_crs The CRS used for non-sf layers and coordinate limits.
#'   Defaults to WGS84 longitude/latitude.
#' @param expand Whether to expand the axes beyond the limits of the plotted
#'   geometries.
#' @param ... Additional arguments passed to [ggplot2::coord_sf()].
#'
#' @return A `CoordSf` ggplot2 coordinate object.
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(world) +
#'   geom_sf() +
#'   coord_spilhaus()
#' }
coord_spilhaus <- function(
  default_crs = sf::st_crs("EPSG:4326"),
  expand = TRUE,
  ...) {
  ggplot2::coord_sf(
    crs = sf::st_crs("ESRI:54099"),
    default_crs = default_crs,
    expand = expand,
    ...
  )
}

#' Create a regular square grid in Spilhaus coordinates
#'
#' The grid is intended for raster reprojection by sampling a source raster at
#' the longitude/latitude locations used internally by [spilhaus_raster()].
#'
#' @param resolution Number of cells along each side of the square grid.
#' @param extent Half the side length of the square, in metres.
#'
#' @return A data frame with `x` and `y` Spilhaus coordinates.
#' @export
spilhaus_grid <- function(resolution = 1000, extent = 16692000) {
  if (length(resolution) != 1L || !is.numeric(resolution) ||
      !is.finite(resolution) || resolution < 2 || resolution != as.integer(resolution)) {
    stop("`resolution` must be an integer of at least 2.", call. = FALSE)
  }
  if (length(extent) != 1L || !is.numeric(extent) ||
      !is.finite(extent) || extent <= 0) {
    stop("`extent` must be a positive finite number.", call. = FALSE)
  }

  axis <- seq(-extent, extent, length.out = as.integer(resolution))
  expand.grid(x = axis, y = axis)
}

# Convert Spilhaus square coordinates to longitude and latitude.
spilhaus_inverse <- function(x, y) {
  if (length(x) != length(y) || !is.numeric(x) || !is.numeric(y)) {
    stop("`x` and `y` must be numeric vectors of equal length.", call. = FALSE)
  }

  lonlat <- sf::sf_project(
    from = sf::st_crs("ESRI:54099"),
    to = sf::st_crs("EPSG:4326"),
    pts = cbind(x, y),
    keep = TRUE,
    warn = FALSE
  )
  lonlat[, 1] <- ((lonlat[, 1] + 180) %% 360) - 180
  lonlat
}

#' Convert a longitude/latitude raster to a Spilhaus raster
#'
#' The source raster is sampled at the inverse-projected centres of a regular
#' `ESRI:54099` grid. This avoids asking GDAL to warp a global raster through
#' the interrupted projection while retaining the same CRS as
#' [coord_spilhaus()].
#'
#' @param x A `terra::SpatRaster` with a longitude/latitude CRS.
#' @param resolution Number of cells along each base tile side.
#' @param extent Half the side length of the base tile, in metres.
#'
#' @return A data frame with `x`, `y`, and one column per raster layer.
#' @export
#' @examples
#' \dontrun{
#' sampled <- spilhaus_raster(bathymetry, resolution = 1000)
#' ggplot(sampled, aes(x, y, fill = bathymetry)) + geom_tile()
#' }
spilhaus_raster <- function(
    x,
    resolution = 1000,
    extent = 16692000) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("Package 'terra' is required for raster conversion.", call. = FALSE)
  }
  if (!inherits(x, "SpatRaster")) {
    stop("`x` must be a terra::SpatRaster.", call. = FALSE)
  }

  grid <- spilhaus_grid(resolution = resolution, extent = extent)
  lonlat <- spilhaus_inverse(grid$x, grid$y)
  valid <- stats::complete.cases(lonlat)
  values <- matrix(
    NA_real_,
    nrow = nrow(grid),
    ncol = terra::nlyr(x),
    dimnames = list(NULL, names(x))
  )
  if (any(valid)) {
    points <- terra::vect(
      data.frame(longitude = lonlat[valid, 1], latitude = lonlat[valid, 2]),
      geom = c("longitude", "latitude"),
      crs = "EPSG:4326"
    )
    extracted <- terra::extract(x, points, ID = FALSE)
    values[valid, ] <- as.matrix(extracted)
  }

  output <- data.frame(
    x = grid$x,
    y = grid$y
  )
  for (i in seq_len(ncol(values))) {
    output[[names(x)[i]]] <- values[, i]
  }
  output
}
