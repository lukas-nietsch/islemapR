#' Extend a Spilhaus map beyond the square, with a coastal ring and fade
#'
#' The Spilhaus square tiles the plane: oceans and coastlines that are cut by
#' its edges continue on another edge. `spilhaus_frame()` shows this
#' continuation in a band around the square, so the map is framed by the
#' surrounding coasts instead of a hard border. Optionally it
#'
#' * keeps only a **ring** of coastal land around the world ocean and removes
#'   the interiors of the continents (`ring`), and
#' * **fades** the land towards the edges of the map (`fade`, `edge`).
#'
#' The graticule (lines of longitude and latitude) continues into the band as
#' well (`graticule = TRUE`); its labels stay inside the square.
#'
#' @section Order of the layers:
#' Add `spilhaus_frame()` **after** the map layers it should change and
#' **before** the layers that should stay on top:
#'
#' ```
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) + ...   # extended, clipped, faded
#'   spilhaus_frame(ring = 1000000, fade = c(300000, 900000)) +
#'   geom_spilhaus(data = sites)              # unchanged, on top
#' ```
#'
#' What happens to the layers added *before* `spilhaus_frame()`:
#'
#' | Layer                                       | Copied into the band | Clipped to `ring` | Faded |
#' |---------------------------------------------|----------------------|-------------------|-------|
#' | `geom_spilhaus()` rasters, polygons, lines  | yes                  | yes               | yes   |
#' | `geom_spilhaus()` points                    | yes                  | no                | yes   |
#' | other layers (`geom_point()`, `geom_text()`, ...) | no             | no                | yes   |
#'
#' Layers added *after* `spilhaus_frame()` are not changed. Lines and polygons
#' must be in `ESRI:54099` (like [world_land]) to be extended; layers in other
#' CRS are left unchanged with a message.
#'
#' The map shows the square plus the band, without extra space around it. If
#' you add your own [coord_spilhaus()], use `expand = FALSE`.
#'
#' @param width Width of the band around the square, as fraction of its side
#'   length (`0.08` = 8 %, about 2 700 km). Between 0 and 0.5; `0` shows
#'   only the square, e.g. to use just `ring` or `fade`.
#' @param ring Width of the ring of coastal land in metres, e.g. `1000000`
#'   (1 000 km). Land
#'   further away from the ocean is removed. `NULL` (default) keeps all land.
#' @param fade Fade the land with increasing distance from the ocean:
#'   `c(start, end)` in metres, e.g. `c(300000, 900000)` (300 to 900 km).
#'   Land is fully visible up to `start` metres from the ocean and fully
#'   covered from `end` metres on. `NULL`
#'   (default) switches the fade off.
#' @param fade_colour Colour of the fade, usually the background colour of
#'   the plot.
#' @param edge Additional fade along the outer border of the map, as fraction
#'   of its side length (e.g. `0.03`). `0` (default) keeps a sharp border.
#' @param keep Names of regions in [world_regions] that are never clipped or
#'   faded, or `NULL`. By default the continents inside the map: Africa,
#'   Australia and Antarctica.
#' @param resolution Cell size in metres used to compute the ring and the
#'   fade, e.g. `25000` (25 km).
#'   Smaller values give smoother outlines but take longer.
#' @param graticule If `TRUE` (default), the graticule (lines of longitude
#'   and latitude) continues into the band, like the coasts. The labels stay
#'   inside the square. `FALSE` ends the graticule at the border of the
#'   square.
#'
#' @return An object that changes a ggplot when added with `+`.
#' @seealso [spilhaus_extend()] to extend data without plotting it,
#'   [geom_spilhaus()], [coord_spilhaus()]
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # extended map
#' ggplot() +
#'   geom_spilhaus(data = world_ocean, fill = "#D6F1FA", colour = NA) +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA) +
#'   spilhaus_frame()
#'
#' # ocean-centred map: ring of coastal land, fade, points on top
#' bathymetry <- world_elevation("bathymetry")
#' sites <- sf::st_as_sf(
#'   data.frame(lon = c(-28.0, -90.5, -155.5, 57.6),
#'              lat = c(38.5, -0.6, 19.6, -20.3)),
#'   coords = c("lon", "lat"), crs = 4326
#' )
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_bathymetry() +
#'   geom_spilhaus(data = world_land, fill = "grey80", colour = NA) +
#'   spilhaus_frame(width = 0.08, ring = 1200000, fade = c(300000, 900000)) +
#'   geom_spilhaus(data = sites, colour = "firebrick") +
#'   theme_void()
#' }
spilhaus_frame <- function(width = 0.08,
                           ring = NULL,
                           fade = NULL,
                           fade_colour = "white",
                           edge = 0,
                           keep = c("Africa", "Australia", "Antarctica"),
                           resolution = 25000,
                           graticule = TRUE) {
  check_number(width, "width", max = 0.5)
  if (!is.logical(graticule) || length(graticule) != 1L || is.na(graticule)) {
    stop("`graticule` must be TRUE or FALSE, not ", describe_value(graticule),
         ".", call. = FALSE)
  }
  if (!is.null(ring)) {
    check_number(ring, "ring")
  }
  if (!is.null(fade)) {
    if (length(fade) != 2L || !is.numeric(fade) || any(!is.finite(fade)) ||
        any(fade < 0) || fade[2] <= fade[1]) {
      stop("`fade` must be two numbers `c(start, end)` in metres with ",
           "0 <= start < end, e.g. `c(300000, 900000)`, not ",
           describe_value(fade), ".", call. = FALSE)
    }
  }
  check_number(edge, "edge", max = 0.49)
  check_number(resolution, "resolution", min = 100)
  # values below one cell are most likely given in km instead of metres
  tiny <- c(ring = if (!is.null(ring) && ring > 0 && ring < resolution) ring,
            fade = if (!is.null(fade) && fade[2] < resolution) fade[2])
  if (length(tiny) > 0) {
    message("spilhaus_frame(): `", names(tiny)[1], "` is smaller than one cell (",
            resolution, " m). Distances are in metres, e.g. `ring = 1000000` ",
            "for 1 000 km.")
  }
  check_keep(keep)
  if (length(fade_colour) != 1L ||
      inherits(try(grDevices::col2rgb(fade_colour), silent = TRUE), "try-error")) {
    stop("`fade_colour` must be a single colour, e.g. \"white\", not ",
         describe_value(fade_colour), ".", call. = FALSE)
  }

  structure(
    list(width = width, ring = ring, fade = fade, fade_colour = fade_colour,
         edge = edge, keep = keep, resolution = resolution,
         graticule = graticule),
    class = "spilhaus_frame"
  )
}

#' @export
print.spilhaus_frame <- function(x, ...) {
  cat("<spilhaus_frame> width = ", x$width,
      ", ring = ", if (is.null(x$ring)) "NULL" else x$ring,
      ", fade = ", if (is.null(x$fade)) "NULL" else paste0("c(", x$fade[1], ", ", x$fade[2], ")"),
      ", graticule = ", x$graticule,
      "\nAdd it to a ggplot after the map layers.\n", sep = "")
  invisible(x)
}

#' @exportS3Method ggplot2::ggplot_add
ggplot_add.spilhaus_frame <- function(object, plot, ...) {
  check_proj()
  fr <- object

  # 1. replace the data of the geom_spilhaus() layers added so far with
  #    extended data. Only the data changes: mappings changed after the layer
  #    was created (e.g. by ggnewscale::new_scale_fill()) are kept.
  for (i in seq_along(plot$layers)) {
    old <- plot$layers[[i]]
    src <- old$islemapr_source
    if (is.null(src) || isTRUE(src$framed)) next
    framed <- frame_layer_data(src$data, src$args, fr, i)
    if (is.null(framed)) next
    # a fresh layer with the new data, with the settings of the old layer
    new <- do.call(geom_spilhaus, c(list(data = framed$data), framed$args))[[1]]
    for (field in c("mapping", "geom", "stat", "position", "aes_params",
                    "geom_params", "stat_params", "show.legend",
                    "inherit.aes", "name")) {
      new[[field]] <- old[[field]]
    }
    # the extended raster may have another cell size than the original one
    cellsize <- attr(new$data, "cellsize")
    if (!is.null(cellsize)) {
      new$geom_params$cellsize <- cellsize
    }
    new$islemapr_source$framed <- TRUE
    plot$layers[[i]] <- new
  }

  # 2. an empty layer spanning the square plus the band sets the map extent
  plot <- ggplot2::ggplot_add(frame_extent_layer(fr$width, fr$graticule), plot,
                              "spilhaus_frame()")

  # 3. the fade covers everything added so far
  if (!is.null(fr$fade) || fr$edge > 0) {
    veil <- annotation_spilhaus_fade(
      start = fr$fade[1], end = fr$fade[2], colour = fr$fade_colour,
      keep = fr$keep, edge = fr$edge, extend = fr$width,
      resolution = fr$resolution
    )
    plot <- ggplot2::ggplot_add(veil, plot, "spilhaus_frame()")
  }

  # 4. no extra space around the map, unless the user set their own coord
  if (!inherits(plot$coordinates, "CoordSpilhaus") ||
      isTRUE(plot$coordinates$default)) {
    plot <- ggplot2::ggplot_add(
      coord_spilhaus(expand = FALSE, default = TRUE), plot, "spilhaus_frame()"
    )
  }
  plot
}

# Extended (and clipped) data for one geom_spilhaus() layer, with the
# arguments to build the layer again; NULL if the layer cannot be extended.
frame_layer_data <- function(data, args, fr, index) {
  w <- fr$width
  extend <- function(x) if (w > 0) spilhaus_extend(x, w) else x
  if (inherits(data, "SpatVector")) {
    data <- sf::st_as_sf(data)
  }

  if (inherits(data, "SpatRaster")) {
    r <- data[[args$layer]]
    # the band adds area: reduce the square so the total fits `maxcell`
    maxcell <- args$maxcell / (1 + 2 * w)^2
    r <- raster_to_spilhaus_rast(r, maxcell)
    r <- extend(r)
    if (!is.null(fr$ring)) {
      r <- spilhaus_ring(r, distance = fr$ring, extend = w, keep = fr$keep,
                         resolution = fr$resolution)
    }
    args$layer <- 1
    args$maxcell <- terra::ncell(r) + 4  # already reduced above
    return(list(data = r, args = args))
  }

  if (inherits(data, "sfc")) {
    data <- sf::st_sf(geometry = data)
  }
  if (is_point_data(data)) {
    return(list(data = extend(st_spilhaus(data)), args = args))
  }
  if (sf::st_crs(data) != sf::st_crs(spilhaus_crs_code)) {
    message("spilhaus_frame(): layer ", index, " is not in ", spilhaus_crs_code,
            " and was left unchanged. Transform lines and polygons to ",
            spilhaus_crs_code, " to extend them.")
    return(NULL)
  }
  data <- extend(data)
  if (!is.null(fr$ring)) {
    data <- spilhaus_ring(data, distance = fr$ring, extend = w, keep = fr$keep,
                          resolution = fr$resolution)
  }
  list(data = data, args = args)
}

# A one-layer SpatRaster in ESRI:54099 with at most about `maxcell` cells.
# Rasters in other CRS are projected to the Spilhaus square.
raster_to_spilhaus_rast <- function(r, maxcell) {
  if (is.na(terra::crs(r)) || !nzchar(terra::crs(r))) {
    stop("The raster has no CRS. Set it with `terra::crs()` first.", call. = FALSE)
  }
  if (terra::same.crs(r, spilhaus_crs_code)) {
    fact <- ceiling(sqrt(terra::ncell(r) / maxcell))
    if (fact > 1) {
      fun <- if (terra::is.factor(r)) "modal" else "mean"
      r <- terra::aggregate(r, fact = fact, fun = fun, na.rm = TRUE)
    }
    return(r)
  }
  spilhaus_project(r, res = 2 * spilhaus_half_side / floor(sqrt(maxcell)))
}

# Empty sf layer with two corner points: square plus band of `width`. Its
# column `islemapr_graticule_band` tells coord_spilhaus() to continue the
# graticule in the band.
frame_extent_layer <- function(width, graticule = FALSE) {
  h <- spilhaus_half_side * (1 + 2 * width)
  corners <- sf::st_sf(islemapr_graticule_band = graticule, geometry = sf::st_sfc(
    sf::st_point(c(-h, -h)), sf::st_point(c(h, h)),
    crs = sf::st_crs(spilhaus_crs_code)
  ))
  ggplot2::layer_sf(
    geom = ggplot2::GeomBlank, stat = "sf", data = corners,
    mapping = ggplot2::aes(), position = "identity",
    inherit.aes = FALSE, show.legend = FALSE
  )
}
