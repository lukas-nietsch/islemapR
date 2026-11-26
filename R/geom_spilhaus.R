#' Plot spatial data in the Spilhaus projection
#'
#' `geom_spilhaus()` adds `sf`, `terra::SpatVector` and `terra::SpatRaster`
#' data to a ggplot in the Spilhaus projection (`ESRI:54099`). Like
#' [ggplot2::geom_sf()] it adds a coordinate system automatically, here
#' [coord_spilhaus()]. To change its settings, add `coord_spilhaus(...)`
#' **after** the layer.
#'
#' @section Data types:
#' * **`sf`, `sfc`, `SpatVector` with points** are transformed once with
#'   [st_spilhaus()] and drawn with [ggplot2::geom_sf()].
#' * **`sf`, `sfc`, `SpatVector` with lines or polygons** are drawn with
#'   [ggplot2::geom_sf()] in their source CRS; [coord_spilhaus()] transforms
#'   them when the plot is drawn.
#' * **`SpatRaster`** is converted to a data frame and drawn with
#'   [ggplot2::geom_raster()] (using the exact cell size of the raster, so
#'   rasters with many empty cells, e.g. sea ice, are drawn correctly).
#'   `x`, `y` and `fill` (the selected layer) are
#'   mapped automatically and can be overridden in `mapping`.
#'   * Rasters in any other CRS (e.g. longitude/latitude) are projected to
#'     the Spilhaus square with [spilhaus_project()], with about `maxcell`
#'     cells.
#'   * Rasters already in `ESRI:54099` are aggregated to about `maxcell`
#'     cells (mean, or most frequent value for categorical rasters).
#'
#' If `data` is `NULL`, the layer uses the plot data like `geom_sf()`.
#'
#' @inheritParams ggplot2::geom_sf
#' @param data Spatial data: an `sf` or `sfc` object, a `terra::SpatVector` or
#'   a `terra::SpatRaster`. If `NULL`, the plot data is used.
#' @param maxcell Approximate maximum number of raster cells to draw. Large
#'   rasters are reduced to this size before plotting. Ignored for vector data.
#' @param layer Raster layer to draw, by index or name. Ignored for vector
#'   data.
#' @param ... Other arguments passed to the underlying layer
#'   ([ggplot2::geom_sf()] or [ggplot2::geom_raster()]), e.g. fixed
#'   aesthetics such as `colour = "grey30"` or `interpolate = TRUE`.
#'
#' @return A list with a ggplot2 layer and a default [coord_spilhaus()].
#' @seealso [coord_spilhaus()], [st_spilhaus()], [spilhaus_project()]
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # vector data: polygons in ESRI:54099, points in longitude/latitude
#' sites <- sf::st_as_sf(
#'   data.frame(name = c("Azores", "Galapagos", "Hawaii", "Mauritius"),
#'              lon  = c(-28.0, -90.5, -155.5, 57.6),
#'              lat  = c(38.5, -0.6, 19.6, -20.3)),
#'   coords = c("lon", "lat"), crs = 4326
#' )
#' ggplot() +
#'   geom_spilhaus(data = world_land, fill = "grey80", colour = NA) +
#'   geom_spilhaus(aes(colour = name), data = sites)
#'
#' # raster data with own colour scale and zoom
#' # rasters in ESRI:54099, e.g. the prepared ETOPO 2022 standard rasters
#' topography <- terra::rast("ETOPO_2022_v1_topography_ESRI54099_res10000.tif")
#' bathymetry <- terra::rast("ETOPO_2022_v1_bathymetry_ESRI54099_res10000.tif")
#' ggplot() +
#'   geom_spilhaus(data = topography, maxcell = 1e6) +
#'   scale_fill_viridis_c(na.value = NA) +
#'   coord_spilhaus(xlim = c(-5e6, 5e6), ylim = c(-5e6, 5e6))
#' }
geom_spilhaus <- function(mapping = ggplot2::aes(),
                          data = NULL,
                          stat = "sf",
                          position = "identity",
                          na.rm = FALSE,
                          show.legend = NA,
                          inherit.aes = TRUE,
                          maxcell = 5e5,
                          layer = 1,
                          ...) {
  # Allow geom_spilhaus(world) as a shortcut for geom_spilhaus(data = world)
  if (is_spatial(mapping) && (is.null(data) || is_mapping(data))) {
    swap <- mapping
    mapping <- if (is.null(data)) ggplot2::aes() else data
    data <- swap
  }

  check_proj()
  args <- list(
    mapping = mapping,
    stat = stat,
    position = position,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    maxcell = maxcell,
    layer = layer,
    ...
  )
  out <- do.call(spilhaus_layer, c(list(data), args))

  # remember the original data and arguments, so spilhaus_frame() can rebuild
  # the layer with extended data
  if (!is.null(data)) {
    out[[1]]$islemapr_source <- list(data = data, args = args, framed = FALSE)
  }
  class(out) <- c("islemapr_layer", "list")
  out
}

# Adding a geom_spilhaus() layer: adds the layer and its parts, but keeps a
# coord_spilhaus() that is already in the plot (e.g. one set by the user or by
# spilhaus_frame()) instead of replacing it with the default one.
#' @exportS3Method ggplot2::ggplot_add
ggplot_add.islemapr_layer <- function(object, plot, ...) {
  for (part in unclass(object)) {
    if (inherits(part, "Coord") &&
        inherits(plot$coordinates, "CoordSpilhaus")) {
      next
    }
    plot <- ggplot2::ggplot_add(part, plot, "geom_spilhaus()")
  }
  plot
}

# Internal S3 generic: builds the layer depending on the class of `data`.
spilhaus_layer <- function(data, ...) {
  UseMethod("spilhaus_layer")
}

#' @export
spilhaus_layer.default <- function(data, mapping, stat, position, na.rm,
                                   show.legend, inherit.aes, maxcell, layer,
                                   ...) {
  if (!is.null(data) && !inherits(data, c("sf", "sfc"))) {
    stop(
      "`data` must be an sf, sfc, terra::SpatVector or terra::SpatRaster ",
      "object, not ", class(data)[1], ".",
      call. = FALSE
    )
  }
  if (!is.null(data) && is_point_data(data)) {
    data <- st_spilhaus(data)
  }
  if (inherits(data, "sfc")) {
    data <- sf::st_sf(geometry = data)
  }

  list(
    ggplot2::layer_sf(
      geom = ggplot2::GeomSf,
      data = data,
      mapping = mapping,
      stat = stat,
      position = position,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      params = list(na.rm = na.rm, ...)
    ),
    coord_spilhaus(default = TRUE)
  )
}

#' @export
spilhaus_layer.SpatVector <- function(data, ...) {
  spilhaus_layer.default(sf::st_as_sf(data), ...)
}

#' @export
spilhaus_layer.SpatRaster <- function(data, mapping, stat, position, na.rm,
                                      show.legend, inherit.aes, maxcell, layer,
                                      ...) {
  df <- raster_to_spilhaus_df(data, maxcell = maxcell, layer = layer)
  lyr <- setdiff(names(df), c("x", "y"))

  # default mapping x, y, fill; user mapping wins
  defaults <- list(
    x = rlang::quo(!!rlang::sym("x")),
    y = rlang::quo(!!rlang::sym("y")),
    fill = rlang::quo(!!rlang::sym(lyr))
  )
  aesthetics <- list()
  for (nm in setdiff(names(defaults), names(mapping))) {
    aesthetics[[nm]] <- defaults[[nm]]
  }
  for (nm in names(mapping)) {
    aesthetics[[nm]] <- mapping[[nm]]
  }

  # stat = "sf" is the default for vector data; rasters need "identity"
  if (identical(stat, "sf")) {
    stat <- "identity"
  }

  list(
    ggplot2::layer(
      geom = GeomSpilhausRaster,
      data = df,
      mapping = ggplot2::aes(!!!aesthetics),
      stat = stat,
      position = position,
      show.legend = show.legend,
      inherit.aes = inherit.aes,
      params = list(na.rm = na.rm, cellsize = attr(df, "cellsize"), ...)
    ),
    # x/y are map coordinates, not data: no axis titles (as with geom_sf())
    ggplot2::labs(x = NULL, y = NULL),
    coord_spilhaus(default = TRUE)
  )
}

# Convert one layer of a SpatRaster to a data frame with Spilhaus x/y
# coordinates and at most about `maxcell` cells. NA cells are dropped.
raster_to_spilhaus_df <- function(x, maxcell = 5e5, layer = 1) {
  if (length(maxcell) != 1L || !is.numeric(maxcell) ||
      !is.finite(maxcell) || maxcell < 4) {
    stop("`maxcell` must be a single number of at least 4.", call. = FALSE)
  }
  if (length(layer) != 1L) {
    stop("`layer` must select a single raster layer.", call. = FALSE)
  }
  if (is.character(layer) && !layer %in% names(x)) {
    stop("Layer \"", layer, "\" not found in the raster.", call. = FALSE)
  }
  if (is.numeric(layer) && (layer < 1 || layer > terra::nlyr(x))) {
    stop("`layer` must be between 1 and ", terra::nlyr(x), ".", call. = FALSE)
  }
  x <- x[[layer]]
  # a layer called "x" or "y" would clash with the coordinate columns
  if (names(x) %in% c("x", "y")) {
    names(x) <- paste0(names(x), "_value")
  }
  if (is.na(terra::crs(x)) || !nzchar(terra::crs(x))) {
    stop("The raster has no CRS. Set it with `terra::crs()` first.", call. = FALSE)
  }

  if (!terra::same.crs(x, spilhaus_crs_code)) {
    # about `maxcell` cells in the Spilhaus square
    x <- spilhaus_project(x, res = 2 * spilhaus_half_side / floor(sqrt(maxcell)))
  }
  fact <- ceiling(sqrt(terra::ncell(x) / maxcell))
  if (fact > 1) {
    fun <- if (terra::is.factor(x)) "modal" else "mean"
    x <- terra::aggregate(x, fact = fact, fun = fun, na.rm = TRUE)
  }
  df <- terra::as.data.frame(x, xy = TRUE, na.rm = TRUE)
  # put the cell centres exactly on the grid: floating point noise makes
  # geom_raster() warn about uneven intervals
  rx <- terra::res(x)
  x0 <- terra::xmin(x)
  y0 <- terra::ymin(x)
  df$x <- x0 + (round((df$x - x0) / rx[1] - 0.5) + 0.5) * rx[1]
  df$y <- y0 + (round((df$y - y0) / rx[2] - 0.5) + 0.5) * rx[2]
  rownames(df) <- NULL
  # the cell size of the raster, used by GeomSpilhausRaster
  attr(df, "cellsize") <- rx
  df
}

# geom_raster() with a known cell size (internal). geom_raster() guesses the
# cell size from the distances between the x and y values. In sparse rasters
# (e.g. sea ice) whole columns or rows are empty, the guess is too large and
# the pixels are drawn too wide, with an "uneven intervals" warning.
# GeomSpilhausRaster takes the size from the raster instead (`cellsize`,
# c(width, height) in map units). Without `cellsize` it works as
# geom_raster().
GeomSpilhausRaster <- ggplot2::ggproto(
  "GeomSpilhausRaster", ggplot2::GeomRaster,
  extra_params = c(ggplot2::GeomRaster$extra_params, "cellsize"),

  setup_data = function(data, params) {
    size <- params$cellsize
    if (is.null(size)) {
      return(ggplot2::GeomRaster$setup_data(data, params))
    }
    hjust <- params$hjust %||% 0.5
    vjust <- params$vjust %||% 0.5
    data$xmin <- data$x - size[1] * (1 - hjust)
    data$xmax <- data$x + size[1] * hjust
    data$ymin <- data$y - size[2] * (1 - vjust)
    data$ymax <- data$y + size[2] * vjust
    data
  },

  draw_panel = function(self, data, panel_params, coord, interpolate = FALSE,
                        hjust = 0.5, vjust = 0.5, cellsize = NULL) {
    if (is.null(cellsize) || !coord$is_linear()) {
      return(ggplot2::ggproto_parent(ggplot2::GeomRaster, self)$draw_panel(
        data, panel_params, coord, interpolate = interpolate,
        hjust = hjust, vjust = vjust
      ))
    }
    # position of each cell in the image, from the known cell size
    x_pos <- as.integer(round((data$x - min(data$x)) / cellsize[1]))
    y_pos <- as.integer(round((data$y - min(data$y)) / cellsize[2]))
    data <- coord$transform(data, panel_params)
    nrow <- max(y_pos) + 1
    ncol <- max(x_pos) + 1
    raster <- matrix(NA_character_, nrow = nrow, ncol = ncol)
    raster[cbind(nrow - y_pos, x_pos + 1)] <- ggplot2::alpha(data$fill, data$alpha)
    x_rng <- c(min(data$xmin, na.rm = TRUE), max(data$xmax, na.rm = TRUE))
    y_rng <- c(min(data$ymin, na.rm = TRUE), max(data$ymax, na.rm = TRUE))
    grid::rasterGrob(raster, x = mean(x_rng), y = mean(y_rng),
                     width = diff(x_rng), height = diff(y_rng),
                     default.units = "native", interpolate = interpolate)
  }
)

# TRUE for ggplot2 aesthetic mappings (ggplot2 < 4.0: "uneval", >= 4.0: S7).
is_mapping <- function(x) {
  inherits(x, c("uneval", "ggplot2::mapping"))
}

# TRUE for the spatial classes geom_spilhaus() accepts as data.
is_spatial <- function(x) {
  inherits(x, c("sf", "sfc", "SpatVector", "SpatRaster"))
}
