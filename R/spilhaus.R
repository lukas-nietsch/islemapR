#' Check whether the linked PROJ library supports the Spilhaus projection
#'
#' The Spilhaus projection was added to PROJ in version 9.6.2. This function
#' checks the PROJ version used by the installed `sf` package.
#'
#' @return A logical scalar.
#' @export
is_spilhaus_available <- function() {
  proj_version <- sf::sf_extSoftVersion()[["PROJ"]]
  if (is.na(proj_version) || !nzchar(proj_version)) {
    return(FALSE)
  }
  utils::compareVersion(proj_version, "9.6.2") >= 0
}

#' Create the Spilhaus coordinate reference system
#'
#' @return An object of class `crs` from [sf::st_crs()].
#' @export
spilhaus_crs <- function() {
  if (!is_spilhaus_available()) {
    proj_version <- sf::sf_extSoftVersion()[["PROJ"]]
    stop(
      "The Spilhaus projection requires PROJ >= 9.6.2; ",
      "the linked PROJ version is ", proj_version, ".",
      call. = FALSE
    )
  }

  sf::st_crs("+proj=spilhaus +datum=WGS84")
}

#' Use the Spilhaus projection in ggplot2
#'
#' This is a thin wrapper around [ggplot2::coord_sf()]. Spatial layers should
#' retain their source CRS; `coord_sf()` delegates transformation to `sf` and
#' PROJ. This avoids manually transforming geometries before plotting and
#' preserves curved geometry boundaries during reprojection.
#'
#' @param crs The target coordinate reference system. Defaults to
#'   [spilhaus_crs()].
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
  crs = spilhaus_crs(),
  default_crs = sf::st_crs("EPSG:4326"),
  expand = TRUE,
  ...) {
  ggplot2::coord_sf(
    crs = crs,
    default_crs = default_crs,
    expand = expand,
    ...
  )
}
