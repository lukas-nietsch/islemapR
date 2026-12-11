#' Colour scales for topography, bathymetry and ice
#'
#' Continuous ggplot2 colour scales based on the colour ramps of islemapR (see
#' [islemap_palette()]). By default every colour stands for a fixed value in
#' metres, so maps with different data ranges remain comparable. `NA` cells are
#' transparent, so topography and bathymetry can be layered.
#'
#' Choose the ramp with `palette`:
#' * `"topography"`: land elevation, -1500 to 9000 m
#' * `"bathymetry"`: ocean depth, -11000 to 0 m
#' * `"topobathy"`: one raster covering land and sea, -11000 to 9000 m
#'   (bathymetry up to 0 m, topography from 1 m)
#' * `"ice"`: ice surface elevation, 0 to 5000 m
#' * your own table with the columns `value` (m) and `colour` (or `color`),
#'   e.g. an edited result of [islemap_palette()] (see examples).
#'
#' and its look with `style`: `"medium"` (default), `"light"` (pale, low
#' contrast, so data on top stands out) or `"strong"` (rich colours, high
#' contrast). Use the same style for all layers of a map.
#'
#' Use `scale_fill_islemap()` for rasters ([geom_spilhaus()], `geom_raster()`)
#' and the inside of polygons, and `scale_colour_islemap()` (or
#' `scale_color_islemap()`) for points, lines and outlines.
#'
#' @section Classes:
#' With `classes`, the values are grouped into classes, each with one colour
#' (the ramp colour in the middle of the class), and the legend shows steps.
#' This is useful e.g. for point data:
#' * a single number, e.g. `classes = 5`: 5 classes of equal width between
#'   the lowest and the highest value (or `limits`);
#' * a vector of class limits, e.g. `classes = c(0, 200, 500, 1000, 3000)`.
#'
#' @section Stretch:
#' By default the colours are attached to metres: an island of 0 to 1000 m
#' only gets the green and yellow lowland colours. With `stretch = TRUE` the
#' whole ramp is spread over the value range of the data (or `limits`), so
#' all colours are used. The coast stays at 0 m: if all values are above sea
#' level, only the land part of the ramp is used, and with `"topobathy"` the
#' sea and land parts are stretched separately. Stretched maps with different
#' value ranges are not comparable any more.
#'
#' @section Several rasters in one map:
#' ggplot2 allows only one fill scale per plot. To combine layers with
#' different ramps, e.g. topography, bathymetry and ice, either
#' * put `ggnewscale::new_scale_fill()` between the layers (see examples), or
#' * use one raster for land and sea with `palette = "topobathy"`.
#'
#' `palette = "ice"` is meant for the *ice surface elevation*, drawn on top
#' of the topography where there is ice, e.g. `world_elevation("ice_surface")`.
#'
#' @param palette Colour ramp: `"topography"`, `"bathymetry"`, `"topobathy"`,
#'   `"ice"`, or a data frame with the columns `value` (m) and `colour` (or
#'   `color`).
#' @param style Colour style of the standard ramps: `"medium"` (default),
#'   `"light"` or `"strong"`. See [islemap_palette()]. Ignored if `palette`
#'   is a data frame.
#' @param classes `NULL` (default) for a smooth colour gradient, a single
#'   number of equal-width classes, or a vector of class limits in metres.
#' @param stretch If `FALSE` (default), colours are attached to metres. If
#'   `TRUE`, the whole ramp is spread over the value range of the data (or
#'   `limits`).
#' @param name Title of the legend. Defaults to "Elevation (m)", "Depth (m)"
#'   or "Ice surface (m)", depending on `palette`.
#' @param limits Value range of the scale in metres. Defaults to the range of
#'   the data (or of `classes`, if class limits are given). Values outside
#'   get the colour of the nearest limit (see `oob`).
#' @param na.value Colour for missing values. Defaults to transparent.
#' @param oob Function handling values outside `limits`. Defaults to
#'   [scales::squish()].
#' @param guide Legend type, see [ggplot2::guides()]. Defaults to a colour
#'   bar, or to colour steps when `classes` is used.
#' @param ... Other arguments passed to [ggplot2::continuous_scale()] (or
#'   [ggplot2::binned_scale()] with `classes`), e.g. `breaks` or `labels`.
#'
#' @return A ggplot2 scale.
#' @seealso [islemap_palette()], [geom_spilhaus()], [world_elevation()]
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#' # the standard elevation rasters of islemapR, see world_elevation()
#' elevation <- world_elevation("topobathy")
#' bathymetry <- world_elevation("bathymetry")
#' topography <- world_elevation("topography")
#' ice_surface <- world_elevation("ice_surface")
#'
#' # one elevation raster for land and sea
#' ggplot() +
#'   geom_spilhaus(data = elevation) +
#'   scale_fill_islemap("topobathy")
#'
#' # the same map in pale colours, e.g. as background for point data
#' ggplot() +
#'   geom_spilhaus(data = elevation) +
#'   scale_fill_islemap("topobathy", style = "light")
#'
#' # topography, bathymetry and ice surface with their own scales
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_islemap("bathymetry") +
#'   ggnewscale::new_scale_fill() +
#'   geom_spilhaus(data = topography) +
#'   scale_fill_islemap("topography") +
#'   ggnewscale::new_scale_fill() +
#'   geom_spilhaus(data = ice_surface) +
#'   scale_fill_islemap("ice")
#'
#' # point data coloured by elevation, in classes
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
#'   scale_colour_islemap("topography", classes = c(0, 1000, 2000, 3000, 4500))
#'
#' # all colours of the ramp for a range of 0 to 5000 m
#' ggplot() +
#'   geom_spilhaus(aes(colour = elevation), data = sites, size = 3) +
#'   scale_colour_islemap("topography", stretch = TRUE, limits = c(0, 5000))
#'
#' # your own ramp: the bathymetry anchors in red (deep) to light orange
#' pal <- islemap_palette("bathymetry")
#' pal$colour <- colorRampPalette(c("#B00000", "#FFE0B0"))(nrow(pal))
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_islemap(pal)
#' }
scale_fill_islemap <- function(palette, style = "medium", classes = NULL,
                               stretch = FALSE, name = scale_title(palette),
                               limits = NULL, na.value = NA,
                               oob = scales::squish, guide = NULL, ...) {
  islemap_scale(palette, "fill", style, classes, stretch, name, limits,
                na.value, oob, guide, ...)
}

#' @rdname scale_fill_islemap
#' @export
scale_colour_islemap <- function(palette, style = "medium", classes = NULL,
                                 stretch = FALSE, name = scale_title(palette),
                                 limits = NULL, na.value = NA,
                                 oob = scales::squish, guide = NULL, ...) {
  islemap_scale(palette, "colour", style, classes, stretch, name, limits,
                na.value, oob, guide, ...)
}

#' @rdname scale_fill_islemap
#' @export
scale_color_islemap <- scale_colour_islemap

# Builds the scale. The colours are attached to the ramp in metres: the
# rescaler turns data values into metres of the ramp (unchanged, or stretched)
# and then into 0..1 along the whole ramp, where the palette is defined.
islemap_scale <- function(palette, aesthetics, style, classes, stretch, name,
                          limits, na.value, oob, guide, ...) {
  pal <- scale_palette(palette, style)
  check_flag(stretch, "stretch")
  if (!is.null(classes)) {
    classes <- check_classes(classes)
    if (is.null(limits) && length(classes) > 1L) {
      limits <- range(classes)
    }
  }
  if (!is.null(limits) &&
      (length(limits) != 2L || !is.numeric(limits) ||
       any(!is.finite(limits)) || limits[1] >= limits[2])) {
    stop("`limits` must be two increasing finite numbers.", call. = FALSE)
  }

  ramp <- range(pal$value)
  rescaler <- function(x, to = c(0, 1), from = range(x, na.rm = TRUE)) {
    m <- if (stretch) stretch_values(x, from, ramp) else x
    m <- pmin(pmax(m, ramp[1]), ramp[2])
    scales::rescale(m, to = to, from = ramp)
  }
  colours <- scales::pal_gradient_n(pal$colour,
                                    scales::rescale(pal$value, from = ramp))

  if (is.null(classes)) {
    ggplot2::continuous_scale(
      aesthetics = aesthetics, palette = colours, name = name,
      limits = limits, rescaler = rescaler, oob = oob, na.value = na.value,
      guide = guide %||% "colourbar", ...
    )
  } else {
    breaks <- if (length(classes) == 1L) {
      n <- classes
      function(lim) seq(lim[1], lim[2], length.out = n + 1)
    } else {
      classes
    }
    ggplot2::binned_scale(
      aesthetics = aesthetics, palette = colours, name = name,
      breaks = breaks, limits = limits, rescaler = rescaler, oob = oob,
      na.value = na.value, nice.breaks = FALSE, show.limits = TRUE,
      guide = guide %||% "coloursteps", ...
    )
  }
}

# Anchor table of a scale: a standard ramp or the user's own table.
scale_palette <- function(palette, style) {
  if (missing(palette)) {
    stop("Choose a `palette`: \"topography\", \"bathymetry\", \"topobathy\", ",
         "\"ice\" or a data frame with the columns `value` and `colour`.",
         call. = FALSE)
  }
  if (is.data.frame(palette)) {
    return(check_palette_table(palette))
  }
  get_palette(palette, style)
}

# Checks and sorts a user-made ramp table. The colour column may be called
# `colour` or `color`.
check_palette_table <- function(pal) {
  if (!"colour" %in% names(pal) && "color" %in% names(pal)) {
    names(pal)[names(pal) == "color"] <- "colour"
  }
  if (!all(c("value", "colour") %in% names(pal))) {
    stop("`palette` must be the name of a ramp or a data frame with the ",
         "columns `value` (m) and `colour`, e.g. from islemap_palette().",
         call. = FALSE)
  }
  pal <- pal[order(pal$value), c("value", "colour")]
  if (nrow(pal) < 2L || !is.numeric(pal$value) ||
      any(!is.finite(pal$value)) || anyDuplicated(pal$value)) {
    stop("The `value` column of `palette` needs at least two different ",
         "finite numbers, each only once.", call. = FALSE)
  }
  ok <- vapply(as.character(pal$colour), function(cl) {
    !inherits(try(grDevices::col2rgb(cl), silent = TRUE), "try-error")
  }, logical(1))
  if (any(is.na(pal$colour)) || !all(ok)) {
    stop("The `colour` column of `palette` contains invalid colours: ",
         paste(pal$colour[is.na(pal$colour) | !ok], collapse = ", "),
         call. = FALSE)
  }
  pal$colour <- as.character(pal$colour)
  rownames(pal) <- NULL
  pal
}

check_classes <- function(classes) {
  if (!is.numeric(classes) || any(!is.finite(classes))) {
    stop("`classes` must be a number of classes or a vector of class limits.",
         call. = FALSE)
  }
  if (length(classes) == 1L) {
    if (classes < 1 || classes != round(classes)) {
      stop("`classes` must be a whole number of at least 1.", call. = FALSE)
    }
    return(classes)
  }
  if (is.unsorted(classes, strictly = TRUE)) {
    stop("The class limits in `classes` must be increasing.", call. = FALSE)
  }
  classes
}

# Maps values from the range `from` onto the ramp range `ramp`, keeping the
# coast at 0 m where both ranges allow it.
stretch_values <- function(x, from, ramp) {
  lin <- function(x, a, b) {
    if (a[1] == a[2]) return(rep(mean(b), length(x)))
    b[1] + (x - a[1]) / (a[2] - a[1]) * (b[2] - b[1])
  }
  land <- ramp[2] > 0
  sea <- ramp[1] < 0
  if (from[1] >= 0 && land) {
    lin(x, from, c(max(ramp[1], 0), ramp[2]))
  } else if (from[2] <= 0 && sea) {
    lin(x, from, c(ramp[1], min(ramp[2], 0)))
  } else if (land && sea) {
    ifelse(x < 0, lin(x, c(from[1], 0), c(ramp[1], 0)),
           lin(x, c(0, from[2]), c(0, ramp[2])))
  } else {
    lin(x, from, ramp)
  }
}

scale_title <- function(palette) {
  if (missing(palette) || !is.character(palette)) {
    return("Elevation (m)")
  }
  switch(palette,
         bathymetry = "Depth (m)",
         ice = "Ice surface (m)",
         "Elevation (m)")
}
