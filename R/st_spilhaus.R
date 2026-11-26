#' Transform spatial data to the Spilhaus projection
#'
#' Transforms vector data to `ESRI:54099` (WGS 1984 Spilhaus Ocean Map in
#' Square). Transforming once before plotting is faster than letting
#' [coord_spilhaus()] reproject the layer every time the plot is drawn.
#'
#' Currently only point geometries (`POINT`, `MULTIPOINT`) are supported.
#' Lines and polygons can cross the interruptions of the projection and need
#' to be split there first; this will be added in a later version. Until
#' then, keep lines and polygons in their source CRS and let
#' [coord_spilhaus()] transform them, or use the pre-projected standard
#' layers of this package.
#'
#' @param x An `sf` or `sfc` object, or a `terra::SpatVector`, with a defined
#'   CRS.
#'
#' @return An object of the same class as `x` (a `SpatVector` is returned as
#'   `sf`) in `ESRI:54099`. Data already in `ESRI:54099` is returned
#'   unchanged.
#' @seealso [geom_spilhaus()], [coord_spilhaus()]
#' @export
#' @examples
#' \dontrun{
#' sites <- sf::st_as_sf(
#'   data.frame(name = c("Azores", "Galapagos", "Hawaii", "Mauritius"),
#'              lon  = c(-28.0, -90.5, -155.5, 57.6),
#'              lat  = c(38.5, -0.6, 19.6, -20.3)),
#'   coords = c("lon", "lat"), crs = 4326
#' )
#' st_spilhaus(sites)
#' }
st_spilhaus <- function(x) {
  if (!inherits(x, c("sf", "sfc", "SpatVector"))) {
    stop("`x` must be an sf, sfc or terra::SpatVector object.", call. = FALSE)
  }
  if (!has_crs(x)) {
    stop("`x` has no CRS. Set it with `sf::st_set_crs()` or `terra::crs()` ",
         "first.", call. = FALSE)
  }
  check_proj()

  # cheap checks first: converting a large SpatVector to sf can take long
  in_spilhaus <- if (inherits(x, "SpatVector")) {
    terra::same.crs(x, spilhaus_crs_code)
  } else {
    sf::st_crs(x) == sf::st_crs(spilhaus_crs_code)
  }
  if (!in_spilhaus) {
    types <- geometry_types(x)
    unsupported <- setdiff(types, supported_geometry_types)
    if (length(unsupported) > 0) {
      stop(
        "`st_spilhaus()` currently supports only ",
        paste(supported_geometry_types, collapse = " and "),
        " geometries, but `x` contains: ", paste(unsupported, collapse = ", "),
        ".\nKeep lines and polygons in their source CRS and let ",
        "`coord_spilhaus()` transform them.",
        call. = FALSE
      )
    }
  }

  if (inherits(x, "SpatVector")) {
    x <- sf::st_as_sf(x)
  }
  if (in_spilhaus) {
    return(x)
  }

  out <- sf::st_transform(x, sf::st_crs(spilhaus_crs_code))

  coords <- sf::st_coordinates(out)
  bad <- !is.finite(coords[, "X"]) | !is.finite(coords[, "Y"])
  if (any(bad)) {
    warning(
      sum(bad), " point(s) could not be projected to ", spilhaus_crs_code,
      " and have non-finite coordinates.",
      call. = FALSE
    )
  }
  out
}

# Geometry types st_spilhaus() can transform safely.
supported_geometry_types <- c("POINT", "MULTIPOINT")

# TRUE if `x` (sf, sfc or SpatVector) has a CRS.
has_crs <- function(x) {
  if (inherits(x, "SpatVector")) {
    return(nzchar(terra::crs(x)))
  }
  !is.na(sf::st_crs(x))
}

# Geometry types of sf, sfc or SpatVector data, e.g. "POINT", "POLYGON".
# Fast: uses the type of the whole column where possible and only looks at
# single geometries for mixed (GEOMETRY) columns.
geometry_types <- function(x) {
  if (inherits(x, "SpatVector")) {
    type <- terra::geomtype(x)
    return(switch(type, points = "POINT", lines = "LINESTRING",
                  polygons = "POLYGON", toupper(type)))
  }
  type <- sub("^sfc_", "", class(sf::st_geometry(x))[1])
  if (type %in% c("GEOMETRY", "GEOMETRYCOLLECTION")) {
    return(unique(as.character(sf::st_geometry_type(x, by_geometry = TRUE))))
  }
  type
}

# TRUE if all geometries are supported by st_spilhaus().
is_point_data <- function(x) {
  types <- geometry_types(x)
  length(types) > 0 && all(types %in% supported_geometry_types)
}
