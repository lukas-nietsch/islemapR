#' Extend a Spilhaus map beyond the square, with a coastal ring and fade
#'
#' The Spilhaus square tiles the plane: oceans and coastlines that are cut by
#' its edges continue on another edge. `spilhaus_frame()` shows this
#' continuation in a band around the square, so the map is framed by the
#' surrounding coasts instead of a hard border. The band can be added on all
#' four sides of the square or only on some of them, with the same or with
#' different widths (`sides`).
#'
#' Optionally, `spilhaus_frame()` can also:
#'
#' * keep only a **ring** of coastal land around the world ocean and remove
#'   the interiors of the continents (`ring`), and
#' * **fade** the land towards the edges of the map (`fade`, `edge`).
#'
#' The graticule (lines of longitude and latitude) continues into the band as
#' well (`graticule_extend = TRUE`); its labels stay inside the square.
#' `graticule = FALSE` removes the graticule completely.
#'
#' Outlines of polygons (e.g. the coastlines of [world_land]) are only drawn
#' along real coasts, not where the polygons are cut at the edges of the
#' band or at the empty corners.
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
#' A plot has only one frame: if you add `spilhaus_frame()` several times,
#' only the last one is used (with a message). Data that is already extended,
#' e.g. with [spilhaus_extend()], is not extended again, but clipped and
#' faded.
#'
#' @param width Width of the band around the square, as fraction of its side
#'   length (`0.08` = 8 %, about 2 700 km). Between 0 and 0.5; `0` shows
#'   only the square, e.g. to use just `ring` or `fade`.
#' @param sides Sides of the square that get a band, in one of two forms:
#'   * names: one or more of `"left"`, `"right"`, `"bottom"` and `"top"`,
#'     e.g. `c("left", "bottom")`. Each of them gets a band of `width`.
#'     By default all four.
#'   * widths per side: e.g. `c(left = 0.08, bottom = 0.08, right = 0.04)`.
#'     Each side gets its own width (between 0 and 0.5, as fraction of the
#'     side length) and `width` is ignored. Sides that are not listed get no
#'     band.
#'
#'   The map shows only the square plus these bands, so it is no longer
#'   square if the bands differ.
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
#' @param res Cell size in metres used to compute the ring and the
#'   fade, e.g. `25000` (25 km), rounded to a cell size that fits the square.
#'   Smaller values give smoother outlines but take longer. Which seas count
#'   as part of the world ocean does not depend on it: it is taken from the
#'   polygons of [world_ocean], plus the Black Sea and the Sea of Azov.
#' @param graticule If `TRUE` (default), the map has a graticule (lines of
#'   longitude and latitude). `FALSE` removes it completely.
#' @param graticule_extend If `TRUE` (default), the graticule continues into
#'   the band, like the coasts. The labels stay inside the square. `FALSE`
#'   ends the graticule at the border of the square. Ignored if
#'   `graticule = FALSE`.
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
#'   scale_fill_islemap("bathymetry") +
#'   geom_spilhaus(data = world_land, fill = "grey80", colour = NA) +
#'   spilhaus_frame(width = 0.08, ring = 1200000, fade = c(300000, 900000)) +
#'   geom_spilhaus(data = sites, colour = "firebrick") +
#'   theme_void()
#'
#' # band only on the left and at the bottom, without graticule
#' ggplot() +
#'   geom_spilhaus(data = world_ocean, fill = "#D6F1FA", colour = NA) +
#'   geom_spilhaus(data = world_land, fill = "grey85") +
#'   spilhaus_frame(width = 0.1, sides = c("left", "bottom"),
#'                  graticule = FALSE)
#'
#' # different widths per side
#' ggplot() +
#'   geom_spilhaus(data = world_ocean, fill = "#D6F1FA", colour = NA) +
#'   geom_spilhaus(data = world_land, fill = "grey85") +
#'   spilhaus_frame(sides = c(left = 0.08, bottom = 0.08, right = 0.04),
#'                  ring = 1200000, fade = c(300000, 900000))
#' }
spilhaus_frame <- function(width = 0.08,
                           sides = c("left", "right", "bottom", "top"),
                           ring = NULL,
                           fade = NULL,
                           fade_colour = "white",
                           edge = 0,
                           keep = c("Africa", "Australia", "Antarctica"),
                           res = 25000,
                           graticule = TRUE,
                           graticule_extend = TRUE) {
  widths <- side_widths(width, sides)
  check_flag(graticule, "graticule")
  check_flag(graticule_extend, "graticule_extend")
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
  check_number(res, "res", min = 100)
  # values below one cell are most likely given in km instead of metres
  tiny <- c(ring = if (!is.null(ring) && ring > 0 && ring < res) ring,
            fade = if (!is.null(fade) && fade[2] < res) fade[2])
  if (length(tiny) > 0) {
    message("spilhaus_frame(): `", names(tiny)[1], "` is smaller than one cell (",
            res, " m). Distances are in metres, e.g. `ring = 1000000` ",
            "for 1 000 km.")
  }
  check_keep(keep)
  if (length(fade_colour) != 1L ||
      inherits(try(grDevices::col2rgb(fade_colour), silent = TRUE), "try-error")) {
    stop("`fade_colour` must be a single colour, e.g. \"white\", not ",
         describe_value(fade_colour), ".", call. = FALSE)
  }

  structure(
    list(widths = widths,
         ring = ring, fade = fade, fade_colour = fade_colour,
         edge = edge, keep = keep, res = res,
         graticule = graticule, graticule_extend = graticule_extend),
    class = "spilhaus_frame"
  )
}

#' @export
print.spilhaus_frame <- function(x, ...) {
  w <- x$widths[x$widths > 0]
  cat("<spilhaus_frame> sides = ",
      if (length(w) == 0) "none" else paste0(names(w), " = ", w, collapse = ", "),
      ", ring = ", if (is.null(x$ring)) "NULL" else x$ring,
      ", fade = ", if (is.null(x$fade)) "NULL" else paste0("c(", x$fade[1], ", ", x$fade[2], ")"),
      ", graticule = ", x$graticule,
      ", graticule_extend = ", x$graticule_extend,
      "\nAdd it to a ggplot after the map layers.\n", sep = "")
  invisible(x)
}

#' @exportS3Method ggplot2::ggplot_add
ggplot_add.spilhaus_frame <- function(object, plot, ...) {
  check_proj()
  fr <- object

  # 0. only one frame per plot: an earlier frame is removed again
  if (any(vapply(plot$layers, is_frame_part, logical(1)))) {
    message("The plot already has multiple spilhaus_frame(). Only the last ",
            "one is taken into account.")
    plot$layers <- unframe_layers(plot$layers)
  }

  # 1. replace the data of the geom_spilhaus() layers added so far with
  #    extended data. Only the data changes: mappings changed after the layer
  #    was created (e.g. by ggnewscale::new_scale_fill()) are kept.
  layers <- list()
  for (i in seq_along(plot$layers)) {
    old <- plot$layers[[i]]
    layers <- c(layers, list(old))
    src <- old$islemapr_source
    if (is.null(src) || isTRUE(src$framed)) next
    framed <- frame_layer_data(src$data, src$args, fr, i,
                               outline = has_outline(old))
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
    # the original data and settings, to undo the framing (unframe_layers())
    new$islemapr_source <- c(src[setdiff(names(src), c("framed", "aes_params"))],
                             list(framed = TRUE, aes_params = old$aes_params))
    layers[[length(layers)]] <- new
    # polygons: the outline is drawn by a layer of its own, without the
    # edges where the polygons are cut
    if (!is.null(framed$outline) && nrow(framed$outline) > 0) {
      outline <- outline_layer(new, framed$outline)
      outline$islemapr_frame_part <- TRUE
      new$aes_params$colour <- NA
      layers <- c(layers, list(outline))
    }
  }
  plot$layers <- layers

  # 2. an empty layer spanning the square plus the band sets the map extent
  extent <- frame_extent_layer(fr$widths, graticule = fr$graticule,
                               extend = fr$graticule_extend)
  extent$islemapr_frame_part <- TRUE
  plot <- ggplot2::ggplot_add(extent, plot, "spilhaus_frame()")

  # 3. the fade covers everything added so far
  if (!is.null(fr$fade) || fr$edge > 0) {
    veil <- annotation_spilhaus_fade(
      start = fr$fade[1], end = fr$fade[2], colour = fr$fade_colour,
      keep = fr$keep, edge = fr$edge, extend = fr$widths,
      resolution = fr$res
    )
    veil$islemapr_frame_part <- TRUE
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

# TRUE for the layers that spilhaus_frame() adds (extent, fade, outlines)
is_frame_part <- function(layer) {
  isTRUE(layer$islemapr_frame_part)
}

# The layers of a plot as before spilhaus_frame(): without the layers it
# added, and the geom_spilhaus() layers with their original data and
# settings again (mappings changed later, e.g. by ggnewscale, are kept).
unframe_layers <- function(layers) {
  layers <- layers[!vapply(layers, is_frame_part, logical(1))]
  lapply(layers, function(old) {
    src <- old$islemapr_source
    if (is.null(src) || !isTRUE(src$framed)) {
      return(old)
    }
    new <- do.call(geom_spilhaus, c(list(data = src$data), src$args))[[1]]
    for (field in c("mapping", "geom", "stat", "position", "geom_params",
                    "stat_params", "show.legend", "inherit.aes", "name")) {
      new[[field]] <- old[[field]]
    }
    new$aes_params <- src$aes_params %||% old$aes_params
    cellsize <- attr(new$data, "cellsize")
    if (!is.null(cellsize)) {
      new$geom_params$cellsize <- cellsize
    }
    new
  })
}

# TRUE if spatial data in ESRI:54099 already reaches beyond the Spilhaus
# square, e.g. after spilhaus_extend() (rasters: by more than two cells, a
# raster can reach slightly beyond the square after terra::aggregate())
is_extended <- function(x) {
  h <- spilhaus_half_side
  if (inherits(x, "SpatRaster")) {
    e <- as.vector(terra::ext(x))
    return(any(abs(e) > h + 2 * max(terra::res(x))))
  }
  if (nrow(x) == 0) {
    return(FALSE)
  }
  any(abs(as.numeric(sf::st_bbox(x))) > h * (1 + 1e-6))
}

# Message for data that is not extended again
message_extended <- function(index) {
  message("spilhaus_frame(): layer ", index, " is already extended beyond ",
          "the square (e.g. with spilhaus_extend()) and is not extended again.")
}

# Extended (and clipped) data for one geom_spilhaus() layer, with the
# arguments to build the layer again; NULL if the layer cannot be extended.
# Data that is already extended (is_extended()) is only clipped to the ring.
# For polygons with `outline = TRUE` also the outline: the boundary of the
# polygons without the edges where they are cut (`outline`).
frame_layer_data <- function(data, args, fr, index, outline = FALSE) {
  w <- fr$widths
  extend <- function(x) extend_data(x, w)
  if (inherits(data, "SpatVector")) {
    data <- sf::st_as_sf(data)
  }

  if (inherits(data, "SpatRaster")) {
    r <- data[[args$layer]]
    done <- terra::same.crs(r, spilhaus_crs_code) && is_extended(r)
    if (done) {
      message_extended(index)
      r <- raster_to_spilhaus_rast(r, args$maxcell)
    } else {
      # the band adds area: reduce the square so the total fits `maxcell`
      e <- band_extent(w)
      maxcell <- args$maxcell * (2 * spilhaus_half_side)^2 /
        ((e[["xmax"]] - e[["xmin"]]) * (e[["ymax"]] - e[["ymin"]]))
      r <- raster_to_spilhaus_rast(r, maxcell)
      r <- extend(r)
    }
    if (!is.null(fr$ring)) {
      r <- spilhaus_ring(r, distance = fr$ring, extend = w, keep = fr$keep,
                         resolution = fr$res)
    }
    args$layer <- 1
    args$maxcell <- terra::ncell(r) + 4  # already reduced above
    return(list(data = r, args = args))
  }

  if (inherits(data, "sfc")) {
    data <- sf::st_sf(geometry = data)
  }
  if (is_point_data(data)) {
    data <- st_spilhaus(data)
    if (is_extended(data)) {
      message_extended(index)
      return(list(data = data, args = args))
    }
    return(list(data = extend(data), args = args))
  }
  if (sf::st_crs(data) != sf::st_crs(spilhaus_crs_code)) {
    message("spilhaus_frame(): layer ", index, " is not in ", spilhaus_crs_code,
            " and was left unchanged. Transform lines and polygons to ",
            spilhaus_crs_code, " to extend them.")
    return(NULL)
  }
  if (is_extended(data)) {
    # extended before: only the ring; its outline stays as it is
    message_extended(index)
    if (!is.null(fr$ring)) {
      data <- spilhaus_ring(data, distance = fr$ring, extend = w, keep = fr$keep,
                            resolution = fr$res)
    }
    return(list(data = data, args = args))
  }
  lines <- NULL
  if (outline && all(sf::st_geometry_type(data) %in% c("POLYGON", "MULTIPOLYGON"))) {
    lines <- extend(polygon_outline(data))
  }
  data <- extend(data)
  if (!is.null(fr$ring)) {
    data <- spilhaus_ring(data, distance = fr$ring, extend = w, keep = fr$keep,
                          resolution = fr$res)
    if (!is.null(lines)) {
      lines <- spilhaus_ring(lines, distance = fr$ring, extend = w,
                             keep = fr$keep, resolution = fr$res)
    }
  }
  list(data = data, args = args, outline = lines)
}

# TRUE if the polygons of a layer are drawn with an outline (no
# `colour = NA` and no `linewidth = 0`)
has_outline <- function(layer) {
  colour <- layer$aes_params$colour
  linewidth <- layer$aes_params$linewidth
  !(length(colour) == 1L && is.na(colour)) &&
    !(length(linewidth) == 1L && isTRUE(linewidth == 0))
}

# The boundary of polygons (sf) as lines, without the parts on the border of
# the Spilhaus square (where the polygons are cut by the projection, e.g.
# world_land) and around the undefined corners of the square. Their copies
# in the band join the lines along the coasts.
polygon_outline <- function(x, tol = 1) {
  h <- spilhaus_half_side
  corners <- undefined_corners()
  geom <- sf::st_geometry(x)
  out <- lapply(seq_along(geom), function(i) {
    b <- sf::st_boundary(geom[i])
    xy <- sf::st_coordinates(b)
    if (nrow(xy) < 2) return(sf::st_multilinestring())
    grp <- xy[, ncol(xy)]
    if (ncol(xy) > 3) grp <- paste(xy[, ncol(xy) - 1], grp)
    n <- nrow(xy)
    same <- grp[-1] == grp[-n]
    x1 <- xy[-n, 1]; x2 <- xy[-1, 1]; y1 <- xy[-n, 2]; y2 <- xy[-1, 2]
    on_border <- (abs(abs(x1) - h) < tol & abs(x1 - x2) < tol) |
      (abs(abs(y1) - h) < tol & abs(y1 - y2) < tol)
    # segments along the undefined corners
    near <- which(same & !on_border &
                    pmin(abs(x1), abs(y1)) > h - corner_size)
    if (length(near) > 0) {
      mid <- sf::st_as_sf(data.frame(x = (x1[near] + x2[near]) / 2,
                                     y = (y1[near] + y2[near]) / 2),
                          coords = c("x", "y"), crs = sf::st_crs(geom))
      at_corner <- lengths(sf::st_is_within_distance(mid, corners, 1000)) > 0
      on_border[near[at_corner]] <- TRUE
    }
    keep <- same & !on_border
    if (!any(keep)) return(sf::st_multilinestring())
    # runs of kept segments become lines
    run <- cumsum(c(TRUE, !keep[-1] | !keep[-length(keep)]))
    seg <- which(keep)
    parts <- split(seg, run[seg])
    sf::st_multilinestring(lapply(parts, function(s) {
      xy[c(s, s[length(s)] + 1), 1:2, drop = FALSE]
    }))
  })
  sf::st_geometry(x) <- sf::st_sfc(out, crs = sf::st_crs(geom))
  x[!sf::st_is_empty(x), ]
}

# Size of the area at each corner of the square that is searched for
# undefined parts (metres)
corner_size <- 1500000

# The undefined corners of the Spilhaus square: the parts of the square
# that are neither land nor ocean in world_land and world_ocean (sfc).
undefined_corners <- function() {
  cached("undefined_corners", function() {
    h <- spilhaus_half_side
    crs <- sf::st_crs(spilhaus_crs_code)
    covered <- c(sf::st_geometry(islemapR::world_land),
                 sf::st_geometry(islemapR::world_ocean))
    out <- list()
    for (sx in c(-1, 1)) for (sy in c(-1, 1)) {
      box <- sf::st_as_sfc(sf::st_bbox(c(
        xmin = min(sx * h, sx * (h - corner_size)),
        xmax = max(sx * h, sx * (h - corner_size)),
        ymin = min(sy * h, sy * (h - corner_size)),
        ymax = max(sy * h, sy * (h - corner_size))
      ), crs = crs))
      part <- suppressWarnings(sf::st_intersection(covered, box))
      hole <- sf::st_difference(box, sf::st_union(part))
      out <- c(out, list(hole))
    }
    sf::st_union(do.call(c, out))
  })
}

# A layer drawing the outline lines of a polygon layer (`polygons`) with the
# same settings and the default outline of polygons
outline_layer <- function(polygons, outline) {
  layer <- ggplot2::layer_sf(
    geom = GeomSpilhausOutline, stat = "sf", data = outline,
    mapping = ggplot2::aes(), position = "identity",
    inherit.aes = FALSE, show.legend = FALSE
  )
  for (field in c("mapping", "stat", "position", "geom_params",
                  "stat_params", "show.legend", "inherit.aes")) {
    layer[[field]] <- polygons[[field]]
  }
  layer$aes_params <- polygons$aes_params[setdiff(names(polygons$aes_params),
                                                  "fill")]
  if (utils::packageVersion("ggplot2") < "4.0.0") {
    # older ggplot2 has no theme defaults: those of geom_sf() polygons
    layer$aes_params$colour <- layer$aes_params$colour %||% "grey35"
    layer$aes_params$linewidth <- layer$aes_params$linewidth %||% 0.2
  }
  layer
}

# geom_sf() for the outlines of polygons (internal): lines with the default
# colour and line width of polygon outlines instead of those of lines.
GeomSpilhausOutline <- ggplot2::ggproto(
  "GeomSpilhausOutline", ggplot2::GeomSf,
  use_defaults = function(self, data, params = list(), modifiers = ggplot2::aes(),
                          default_aes = NULL, theme = NULL, ...) {
    parent <- ggplot2::ggproto_parent(ggplot2::GeomSf, self)
    if (utils::packageVersion("ggplot2") < "4.0.0") {
      return(parent$use_defaults(data, params, modifiers))
    }
    geom <- data$geometry
    lines <- !is.null(geom) && !is.character(geom) && nrow(data) > 0
    if (lines) {
      # GeomSf chooses the defaults by geometry type; "other" = polygons
      data$geometry <- rep("other", nrow(data))
    }
    data <- parent$use_defaults(data, params, modifiers,
                                default_aes = default_aes, theme = theme, ...)
    if (lines) {
      data$geometry <- geom
    }
    data
  }
)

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

# Empty sf layer with two corner points: square plus the bands of `width`
# (see band_widths()). Its columns tell coord_spilhaus() to draw no
# graticule (`islemapr_graticule_off`) or to continue it in the band
# (`islemapr_graticule_band`).
frame_extent_layer <- function(width, graticule = TRUE, extend = TRUE) {
  e <- band_extent(width)
  corners <- sf::st_sf(
    islemapr_graticule_band = graticule && extend,
    islemapr_graticule_off = !graticule,
    geometry = sf::st_sfc(
      sf::st_point(c(e[["xmin"]], e[["ymin"]])),
      sf::st_point(c(e[["xmax"]], e[["ymax"]])),
      crs = sf::st_crs(spilhaus_crs_code)
    )
  )
  ggplot2::layer_sf(
    geom = ggplot2::GeomBlank, stat = "sf", data = corners,
    mapping = ggplot2::aes(), position = "identity",
    inherit.aes = FALSE, show.legend = FALSE
  )
}
