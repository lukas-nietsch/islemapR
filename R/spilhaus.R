#' Create a regular grid in the Spilhaus square
#'
#' Creates a regular grid of square cells covering the Spilhaus square, as
#' points, lines or a raster. Use it for example to sample values at regular
#' locations (`"points"`), to draw or cut along a reference grid
#' (`"lines"`), or as a template for your own rasters (`"raster"`).
#'
#' All three types describe the same cells: the points are the cell centres,
#' the lines are the cell borders, and the `cell` numbers of the points match
#' the cell numbers of the raster.
#'
#' @param res Cell size in metres, e.g. `100000` (100 km). It is adjusted
#'   slightly so the square holds a whole number of cells.
#' @param type What to return: `"points"` (default), `"lines"` or
#'   `"raster"`.
#' @param extent Half the side length of the grid, in metres. The default
#'   covers the whole Spilhaus square; smaller values give a grid around the
#'   centre of the map.
#'
#' @return All in `ESRI:54099`:
#' * `"points"`: an `sf` object with the cell centres as points and the
#'   columns `cell` (cell number), `x` and `y` (coordinates in metres).
#' * `"lines"`: an `sf` object with straight lines along the cell borders and
#'   the columns `direction` (`"vertical"` or `"horizontal"`) and `position`
#'   (x of vertical, y of horizontal lines, in metres).
#' * `"raster"`: a `terra::SpatRaster` with one layer `cell` holding the cell
#'   numbers.
#'
#' The corners of the Spilhaus square lie outside the projected world, so
#' points there have no longitude/latitude.
#' @seealso [spilhaus_project()] to project rasters to the Spilhaus square.
#' @export
#' @examples
#' # about 1 000 km cells: 33 x 33 cells
#' pts <- spilhaus_grid(res = 1000000)
#' head(pts)
#'
#' lines <- spilhaus_grid(res = 1000000, type = "lines")
#' r <- spilhaus_grid(res = 1000000, type = "raster")
#' r
#'
#' \dontrun{
#' library(ggplot2)
#' ggplot() +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA) +
#'   geom_spilhaus(data = lines, colour = "grey50", linewidth = 0.2) +
#'   geom_spilhaus(data = pts, size = 0.3)
#' }
spilhaus_grid <- function(res = 100000,
                          type = c("points", "lines", "raster"),
                          extent = spilhaus_half_side) {
  type <- match.arg(type)
  check_number(extent, "extent", min = 1)
  check_number(res, "res", min = 1)
  if (res > 2 * extent) {
    stop("`res` (", res, " m) is larger than the grid (", 2 * extent,
         " m). Use a smaller `res` or a larger `extent`.", call. = FALSE)
  }

  n <- max(1L, as.integer(round(2 * extent / res)))
  if (type != "lines" && as.numeric(n)^2 > 1e7) {
    stop("`res = ", res, "` gives ", format(as.numeric(n)^2, big.mark = " "),
         " cells, too many for a grid. `res` is the cell size in metres, ",
         "e.g. `res = 100000` for 100 km.", call. = FALSE)
  }
  r <- terra::rast(terra::ext(-extent, extent, -extent, extent),
                  nrows = n, ncols = n, crs = spilhaus_crs_code)
  crs <- sf::st_crs(spilhaus_crs_code)

  if (type == "raster") {
    terra::values(r) <- seq_len(terra::ncell(r))
    names(r) <- "cell"
    return(r)
  }

  if (type == "points") {
    cells <- seq_len(terra::ncell(r))
    xy <- terra::xyFromCell(r, cells)
    df <- data.frame(cell = cells, x = xy[, 1], y = xy[, 2])
    return(sf::st_as_sf(df, coords = c("x", "y"), crs = crs, remove = FALSE))
  }

  pos <- seq(-extent, extent, length.out = n + 1)
  vertical <- lapply(pos, function(p) sf::st_linestring(rbind(c(p, -extent), c(p, extent))))
  horizontal <- lapply(pos, function(p) sf::st_linestring(rbind(c(-extent, p), c(extent, p))))
  sf::st_sf(
    direction = rep(c("vertical", "horizontal"), each = n + 1),
    position = c(pos, pos),
    geometry = sf::st_sfc(c(vertical, horizontal), crs = crs)
  )
}

#' Project a raster to the Spilhaus square
#'
#' `spilhaus_project()` projects a raster in any CRS (e.g. longitude/latitude)
#' to the Spilhaus projection (`ESRI:54099`). The result covers exactly the
#' Spilhaus square with square cells of about `res` metres, so rasters
#' projected with the same `res` line up cell by cell.
#'
#' It is a shortcut for [terra::project()] with a matching template raster.
#' Source rasters that are much finer than `res` are first averaged to about
#' half the cell size, which is faster and gives smoother results.
#' Without a template, `terra::project(x, "ESRI:54099")` chooses its own,
#' often very fine and slightly shifted grid, which is much slower.
#'
#' [geom_spilhaus()] calls this function automatically for rasters that are
#' not in `ESRI:54099`, so you only need it to save or analyse the projected
#' raster, or to choose the method yourself.
#'
#' @param x A `terra::SpatRaster` with a defined CRS.
#' @param res Cell size in metres, e.g. `10000` (10 km). It is adjusted
#'   slightly so the square holds a whole number of cells.
#' @param method How the new cell values are computed, see
#'   [terra::project()]. `NULL` (default) uses `"near"` (value of the nearest
#'   cell) for categorical rasters and `"bilinear"` (smooth interpolation)
#'   for all others, e.g. elevation or temperature.
#'
#' @return A `terra::SpatRaster` in `ESRI:54099`. Cells outside the area of
#'   the source raster are `NA`.
#' @seealso [geom_spilhaus()], [spilhaus_extend()], [spilhaus_grid()]
#' @export
#' @examples
#' \donttest{
#' # a global raster in longitude/latitude: the value is the latitude
#' r <- terra::rast(ncols = 360, nrows = 180)
#' r <- terra::init(r, "y")
#'
#' r_spilhaus <- spilhaus_project(r, res = 100000)  # 100 km cells
#' r_spilhaus
#' terra::plot(r_spilhaus)
#'
#' library(ggplot2)
#' ggplot() +
#'   geom_spilhaus(data = r_spilhaus) +
#'   scale_fill_viridis_c(name = "Latitude")
#' }
spilhaus_project <- function(x, res = 10000, method = NULL) {
  if (!inherits(x, "SpatRaster")) {
    stop("`x` must be a terra::SpatRaster, not ", describe_value(x), ".",
         call. = FALSE)
  }
  if (is.na(terra::crs(x)) || !nzchar(terra::crs(x))) {
    stop("The raster has no CRS. Set it with `terra::crs()` first.", call. = FALSE)
  }
  check_number(res, "res", min = 1)
  if (is.null(method)) {
    method <- if (any(terra::is.factor(x))) "near" else "bilinear"
  }
  check_proj()
  x <- reduce_before_project(x, res, method)
  # GDAL also transforms the empty corners of the square (and estimates the
  # area from them), where the projection is not defined. These cells stay
  # NA and all other values are correct, so these warnings are muted.
  harmless <- c("produced no valid coordinates",
                "GeographicBoundingBox::create() does not accept NaN",
                "Point outside of projection domain",
                "Reprojection failed, err = 2050")
  withCallingHandlers(
    terra::project(x, spilhaus_template_raster(res), method = method),
    warning = function(w) {
      if (any(vapply(harmless, grepl, logical(1), x = conditionMessage(w),
                     fixed = TRUE))) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# Empty raster covering exactly the Spilhaus square (plus a band of
# `width`, as fraction of the side) with square cells of about `res` metres.
spilhaus_template_raster <- function(res, width = 0) {
  h <- spilhaus_half_side * (1 + 2 * width)
  n <- max(2L, as.integer(round(2 * h / res)))
  # the code, not sf's WKT: GDAL cannot derive the area of the square from
  # that WKT and terra::project() then fails
  terra::rast(terra::ext(-h, h, -h, h), nrows = n, ncols = n,
              crs = spilhaus_crs_code)
}

# Average a source raster that is much finer than the target cells (`res`
# metres) to about half the target cell size. terra::project() would
# otherwise read every fine cell, which is slow and, with "bilinear" or
# "near", picks single cells instead of averaging them.
reduce_before_project <- function(x, res, method) {
  src_res <- terra::res(x)
  if (terra::is.lonlat(x)) {
    src_res <- src_res * 111320  # metres per degree at the equator
  } else if (!isTRUE(terra::linearUnits(x) > 0)) {
    return(x)
  } else {
    src_res <- src_res * terra::linearUnits(x)
  }
  fact <- floor(res / (2 * src_res))
  if (all(fact < 2)) {
    return(x)
  }
  fun <- if (any(terra::is.factor(x)) || method == "near") "modal" else "mean"
  terra::aggregate(x, fact = pmax(fact, 1), fun = fun, na.rm = TRUE)
}
