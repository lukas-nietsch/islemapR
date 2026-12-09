#' Spilhaus coordinates for ggplot2
#'
#' `coord_spilhaus()` works like [ggplot2::coord_sf()], but always draws the map
#' in the WGS 1984 Spilhaus Ocean Map in Square (`ESRI:54099`). All arguments
#' of `coord_sf()` except `crs` work the same way and have the same defaults,
#' so existing `coord_sf()` code can be switched over by replacing the
#' function name. In addition, graticule lines are split where they cross an
#' interruption of the projection, and the graticule can be labelled directly
#' on the lines, like contour lines.
#'
#' @section Layers and coordinate systems:
#' * **sf layers** ([ggplot2::geom_sf()]) can keep their own CRS; they are
#'   transformed to `ESRI:54099` when the plot is drawn. For world maps it is
#'   better to use data that is already in `ESRI:54099` (such as the standard
#'   layers of this package), because polygons crossing the interruptions of
#'   the projection may be drawn with artefacts.
#' * **Non-sf layers** (`geom_point()`, `geom_raster()`, `geom_text()`, ...)
#'   are interpreted in `default_crs`. With the default `NULL` their `x`/`y`
#'   values are Spilhaus coordinates in metres, e.g. from
#'   `terra::as.data.frame(spilhaus_project(r), xy = TRUE)`. Set
#'   `default_crs = sf::st_crs(4326)` to plot longitude/latitude data
#'   directly instead (Spilhaus data frames then no longer fit).
#' * **Limits** (`xlim`, `ylim`) are given in `default_crs`, i.e. in metres
#'   by default. The full Spilhaus square spans about -16 692 000 to
#'   16 692 000 m on both axes.
#'
#' @section Graticule and labels:
#' As in `coord_sf()`, a longitude/latitude graticule (`datum = 4326`) is drawn
#' by default; `datum = NA` switches it off. Lines that cross an interruption
#' of the Spilhaus projection are split there, so no lines run across the map.
#'
#' Unlike `coord_sf()`, the graticule lines are drawn *on top* of the layers
#' (`graticule_on_top = TRUE`), because Spilhaus maps are usually covered
#' completely by rasters or land/ocean polygons, which would hide a graticule
#' in the background. Use `graticule_on_top = FALSE` for the `coord_sf()`
#' behaviour. The graticule is only defined inside the Spilhaus square, so
#' data extended with [spilhaus_extend()] has no graticule in the extension.
#' In zoomed maps the graticule lines get more points automatically (`ndiscr`
#' times the zoom factor, up to 2 000), so they stay smooth.
#'
#' Axis labels only work where graticule lines end at the panel border. On
#' the full Spilhaus square most lines end at the interruptions inside the
#' map, so `graticule_labels` offers labels placed directly on the lines:
#' * `"auto"` (default): labels on the lines when the map shows most of the
#'   Spilhaus square, axis labels for zoomed maps.
#' * `"inline"`: always on the lines.
#' * `"axes"`: always at the axes, as in `coord_sf()`.
#' * `"none"`: no labels.
#'
#' Everything is styled with the usual ggplot2 tools:
#' * **Position of lines**: `scale_x_continuous(breaks = ...)` for meridians
#'   and `scale_y_continuous(breaks = ...)` for parallels, in degrees, e.g.
#'   `breaks = seq(-180, 180, by = 30)`.
#' * **Label text**: `labels = ` in the same scale functions, e.g.
#'   `scale_y_continuous(labels = function(x) paste0(x, "°"))`.
#' * **Lines**: `theme(panel.grid.major = element_line(...))`.
#' * **Labels** (axis and inline): `theme(axis.text = element_text(...))`
#'   for colour, size, font family and face.
#' * **Axis labels only**: `label_axes`, `label_graticule` (see
#'   [ggplot2::coord_sf()]), `theme(axis.ticks = ...)`.
#'
#' @inheritParams ggplot2::coord_sf
#' @param default_crs The CRS of non-sf layers and of `xlim`/`ylim`. The
#'   default `NULL` means Spilhaus coordinates (`ESRI:54099`, metres), as in
#'   [ggplot2::coord_sf()].
#' @param datum CRS of the graticule, as `sf::st_crs()` object or anything
#'   `sf::st_crs()` understands. Defaults to longitude/latitude (`4326`) as in
#'   `coord_sf()`; `NA` draws no graticule.
#' @param graticule_labels Where to label the graticule: `"auto"`,
#'   `"inline"`, `"axes"` or `"none"`. See section *Graticule and labels*.
#' @param label_spacing Minimum distance between inline labels, as a fraction
#'   of the panel size. Larger values give fewer labels.
#' @param label_halo Colour of the halo around inline labels. `NULL` uses the
#'   panel background colour, `NA` draws no halo.
#' @param graticule_on_top If `TRUE` (default), the graticule lines are drawn
#'   above the layers, otherwise in the background as in `coord_sf()`.
#' @param ... Further arguments passed to [ggplot2::coord_sf()] (for example
#'   arguments added in newer ggplot2 versions). `crs` cannot be changed.
#'
#' @return A ggplot2 coordinate system (class `CoordSpilhaus`, inheriting
#'   from `CoordSf`).
#' @seealso [ggplot2::coord_sf()], [spilhaus_project()]
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # global map with graticule every 30 degrees, labelled on the lines
#' ggplot() +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA) +
#'   coord_spilhaus() +
#'   scale_x_continuous(breaks = seq(-180, 180, by = 30)) +
#'   scale_y_continuous(breaks = seq(-60, 60, by = 30)) +
#'   theme(axis.text = element_text(size = 6, colour = "grey30"))
#'
#' # zoom: limits in metres, axis labels bottom and left
#' ggplot() +
#'   geom_spilhaus(data = world_land, fill = "grey85") +
#'   coord_spilhaus(xlim = c(-6e6, 2e6), ylim = c(-4e6, 4e6),
#'                  label_graticule = "SW") +
#'   scale_x_continuous(breaks = seq(-180, 180, by = 10)) +
#'   scale_y_continuous(breaks = seq(-90, 90, by = 10))
#'
#' # no graticule
#' ggplot() +
#'   geom_spilhaus(data = world_land) +
#'   coord_spilhaus(datum = NA)
#'
#' # point data in longitude/latitude
#' sites <- data.frame(
#'   name = c("Azores", "Galapagos", "Hawaii", "Mauritius"),
#'   lon  = c(-28.0, -90.5, -155.5, 57.6),
#'   lat  = c(38.5, -0.6, 19.6, -20.3)
#' )
#' ggplot(sites, aes(lon, lat)) +
#'   geom_point() +
#'   coord_spilhaus(default_crs = sf::st_crs(4326))
#' }
coord_spilhaus <- function(xlim = NULL,
                           ylim = NULL,
                           expand = TRUE,
                           default_crs = NULL,
                           datum = sf::st_crs(4326),
                           label_graticule = ggplot2::waiver(),
                           label_axes = ggplot2::waiver(),
                           lims_method = "cross",
                           ndiscr = 100,
                           default = FALSE,
                           clip = "on",
                           graticule_labels = c("auto", "inline", "axes", "none"),
                           label_spacing = 0.15,
                           label_halo = NULL,
                           graticule_on_top = TRUE,
                           ...) {
  dots <- list(...)
  if ("crs" %in% names(dots)) {
    stop(
      "`coord_spilhaus()` always uses ", spilhaus_crs_code,
      "; the `crs` argument cannot be changed. ",
      "Use `ggplot2::coord_sf(crs = ...)` for other projections.",
      call. = FALSE
    )
  }
  graticule_labels <- match.arg(graticule_labels)
  if (length(label_spacing) != 1L || !is.numeric(label_spacing) ||
      !is.finite(label_spacing) || label_spacing <= 0) {
    stop("`label_spacing` must be a single positive number.", call. = FALSE)
  }
  check_proj()
  if (!inherits(datum, "crs") && !(length(datum) == 1L && is.na(datum))) {
    datum <- sf::st_crs(datum)
  }

  args <- c(
    list(
      xlim = xlim,
      ylim = ylim,
      expand = expand,
      crs = sf::st_crs(spilhaus_crs_code),
      default_crs = default_crs,
      datum = datum,
      label_graticule = label_graticule,
      label_axes = label_axes,
      lims_method = lims_method,
      ndiscr = ndiscr,
      default = default,
      clip = clip
    ),
    dots
  )
  coord <- do.call(ggplot2::coord_sf, args)

  ggplot2::ggproto(
    "CoordSpilhaus", coord,
    graticule_labels = graticule_labels,
    label_spacing = label_spacing,
    label_halo = label_halo,
    graticule_on_top = isTRUE(graticule_on_top),

    setup_params = function(self, data) {
      params <- ggplot2::ggproto_parent(ggplot2::CoordSf, self)$setup_params(data)
      # spilhaus_frame(graticule = TRUE) marks its extent layer; then the
      # graticule is continued in the band around the square
      params$graticule_band <- any(vapply(data, function(d) {
        is.data.frame(d) && isTRUE(any(d[["islemapr_graticule_band"]]))
      }, logical(1)))
      self$params <- params
      params
    },

    setup_panel_params = function(self, scale_x, scale_y, params = list()) {
      # Let coord_sf() set up the panel without a graticule: outside the
      # Spilhaus square the projection is undefined (PROJ returns Inf), and
      # coord_sf() would fail on panels reaching beyond it, e.g. for data
      # extended with spilhaus_extend().
      # The label fixup is skipped for this call, it would fail on the empty
      # graticule when the scales have custom labels.
      panel_params <- with_coord_fields(
        self, list(datum = NA, fixup_graticule_labels = function(graticule, ...) graticule),
        ggplot2::ggproto_parent(ggplot2::CoordSf, self)$
          setup_panel_params(scale_x, scale_y, params)
      )

      graticule <- spilhaus_graticule(
        self, panel_params$x_range, panel_params$y_range,
        scale_x, scale_y, params
      )

      mode <- self$graticule_labels
      if (mode == "auto") {
        mode <- if (covers_spilhaus_square(panel_params)) "inline" else "axes"
      }
      panel_params$graticule_labels <- mode
      square_graticule <- graticule
      if (!is.null(graticule) && isTRUE(params$graticule_band)) {
        # the copies come from lines near the opposite edges of the square,
        # which may be outside the panel: take them from the whole square
        xr <- panel_params$x_range
        yr <- panel_params$y_range
        h <- spilhaus_half_side
        # with the same spacing of the lines as in the panel
        source <- spilhaus_graticule(
          self, c(-h, h), c(-h, h), scale_x, scale_y, params,
          ndiscr = zoomed_ndiscr(self$ndiscr, c(xr[1], yr[1], xr[2], yr[2])),
          lon = degree_sequence(graticule$degree[graticule$type == "E"], 180),
          lat = degree_sequence(graticule$degree[graticule$type == "N"], 90)
        )
        if (!is.null(source)) {
          graticule <- extend_graticule(
            graticule, graticule_to_metres(source, c(-h, h), c(-h, h)), xr, yr
          )
        }
      }

      # without a graticule keep the empty one from coord_sf(), so the
      # element exists (avoids partial matching of `$graticule`)
      if (is.null(graticule)) {
        return(panel_params)
      }
      panel_params$graticule <- graticule

      # ggplot2 builds the axis labels inside coord_sf()'s setup, from the
      # graticule it has there. Run it again and hand it our graticule (in
      # metres), so the axis labels match the drawn lines. In "inline" and
      # "none" mode no line type is labelled on the axes.
      fields <- list(
        datum = NA,
        fixup_graticule_labels = function(...) {
          graticule_to_metres(square_graticule, panel_params$x_range,
                              panel_params$y_range)
        }
      )
      if (mode %in% c("inline", "none")) {
        fields$label_axes <- list(top = "", right = "", bottom = "", left = "")
        fields$label_graticule <- ""
      }
      with_axes <- with_coord_fields(
        self, fields,
        ggplot2::ggproto_parent(ggplot2::CoordSf, self)$
          setup_panel_params(scale_x, scale_y, params)
      )
      for (v in c("x", "y", "x.sec", "y.sec")) {
        panel_params[[v]] <- with_axes[[v]]
      }
      panel_params
    },

    render_bg = function(self, panel_params, theme) {
      if (!self$graticule_on_top) {
        return(ggplot2::ggproto_parent(ggplot2::CoordSf, self)$
                 render_bg(panel_params, theme))
      }
      # only the panel background; the graticule follows in render_fg()
      grid::grobTree(ggplot2::element_render(theme, "panel.background"))
    },

    render_fg = function(self, panel_params, theme) {
      border <- ggplot2::ggproto_parent(ggplot2::CoordSf, self)$
        render_fg(panel_params, theme)
      lines <- if (self$graticule_on_top) {
        graticule_lines_grob(panel_params[["graticule"]], theme)
      } else {
        grid::nullGrob()
      }
      labels <- if (identical(panel_params$graticule_labels, "inline")) {
        inline_graticule_labels(
          square_part(panel_params[["graticule"]]), theme,
          spacing = self$label_spacing, halo = self$label_halo
        )
      } else {
        grid::nullGrob()
      }
      grid::grobTree(lines, labels, border)
    }
  )
}

# Graticule helpers ------------------------------------------------------------

# The graticule as coord_sf() builds it, but computed only for the part of
# the panel inside the Spilhaus square (where the projection is defined),
# then rescaled to the full panel (0-1) and split at the interruptions.
spilhaus_graticule <- function(coord, x_range, y_range, scale_x, scale_y, params,
                               ndiscr = NULL, lon = NULL, lat = NULL) {
  datum <- coord$datum
  if (is.null(datum) || (!inherits(datum, "crs") && is.na(datum))) {
    return(NULL)
  }
  bbox <- clamp_to_square(c(x_range[1], y_range[1], x_range[2], y_range[2]))
  if (is.null(bbox)) {
    return(NULL)
  }
  waiver_null <- function(b) if (inherits(b, "waiver")) NULL else b
  graticule <- sf::st_graticule(
    bbox, crs = params$crs,
    lat = waiver_null(scale_y$breaks) %||% lat,
    lon = waiver_null(scale_x$breaks) %||% lon,
    datum = datum, ndiscr = ndiscr %||% zoomed_ndiscr(coord$ndiscr, bbox)
  )
  if (nrow(graticule) == 0) {
    return(NULL)
  }
  # degree labels from the scales (scale_*_continuous(labels = ...))
  graticule <- tryCatch(
    coord$fixup_graticule_labels(graticule, scale_x, scale_y, params),
    error = function(e) graticule
  )
  rescale <- function(v, r) (v - r[1]) / diff(r)
  m <- matrix(c(1 / diff(x_range), 0, 0, 1 / diff(y_range)), 2)
  geom <- sf::st_geometry(graticule)
  sf::st_geometry(graticule) <- sf::st_set_crs(
    (sf::st_set_crs(geom, NA) - c(x_range[1], y_range[1])) * m, NA
  )
  for (v in c("x_start", "x_end")) {
    if (v %in% names(graticule)) graticule[[v]] <- rescale(graticule[[v]], x_range)
  }
  for (v in c("y_start", "y_end")) {
    if (v %in% names(graticule)) graticule[[v]] <- rescale(graticule[[v]], y_range)
  }
  split_graticule(graticule, x_range = x_range, y_range = y_range,
                  crs = params$crs, datum = datum)
}

# All degrees from -limit to limit with the spacing of the degrees `d` of a
# graticule (e.g. -180, -170, ..., 180 for d = c(-70, -60, -50)); NULL if
# the spacing is unknown.
degree_sequence <- function(d, limit) {
  d <- sort(unique(d))
  if (length(d) < 2) {
    return(NULL)
  }
  step <- min(diff(d))
  s <- d[1] + step * seq(-ceiling((d[1] + limit) / step), ceiling((limit - d[1]) / step))
  s[s >= -limit & s <= limit]
}

# Points per graticule line: `ndiscr` points cover the whole line, so in a
# zoomed map only a few of them fall into the view and the lines become
# angular. More points by the zoom factor (side of the square / visible
# width), up to 2000 (or `ndiscr`, if larger).
zoomed_ndiscr <- function(ndiscr, bbox) {
  zoom <- 2 * spilhaus_half_side / min(bbox[3] - bbox[1], bbox[4] - bbox[2])
  max(ndiscr, min(2000, ceiling(ndiscr * zoom)))
}

# Evaluate `expr` with some fields of the ggproto object `self` set to
# other values, restoring them afterwards.
with_coord_fields <- function(self, fields, expr) {
  old <- lapply(names(fields), function(f) {
    if (exists(f, envir = self, inherits = FALSE)) list(get(f, envir = self)) else NULL
  })
  names(old) <- names(fields)
  on.exit({
    for (f in names(old)) {
      if (is.null(old[[f]])) {
        if (exists(f, envir = self, inherits = FALSE)) rm(list = f, envir = self)
      } else {
        assign(f, old[[f]][[1]], envir = self)
      }
    }
  })
  for (f in names(fields)) {
    assign(f, fields[[f]], envir = self)
  }
  expr
}

# The graticule from spilhaus_graticule() (panel units 0-1) back in metres.
graticule_to_metres <- function(graticule, x_range, y_range) {
  geom <- sf::st_set_crs(sf::st_geometry(graticule), NA)
  m <- matrix(c(diff(x_range), 0, 0, diff(y_range)), 2)
  sf::st_geometry(graticule) <- geom * m + c(x_range[1], y_range[1])
  for (v in c("x_start", "x_end")) {
    if (v %in% names(graticule)) graticule[[v]] <- x_range[1] + graticule[[v]] * diff(x_range)
  }
  for (v in c("y_start", "y_end")) {
    if (v %in% names(graticule)) graticule[[v]] <- y_range[1] + graticule[[v]] * diff(y_range)
  }
  graticule
}

# Continue the graticule (panel units 0-1, from spilhaus_graticule()) in the
# band around the Spilhaus square that the panel shows, e.g. with
# spilhaus_frame(): the lines of `source` (graticule of the whole square, in
# metres) near each edge are copied, rotated and shifted like the data in
# spilhaus_extend(), and clipped to the band. The copies get `band = TRUE`
# and are not labelled.
extend_graticule <- function(graticule, source, x_range, y_range) {
  h <- spilhaus_half_side
  outside <- max(abs(c(x_range, y_range))) - h
  graticule$band <- FALSE
  if (outside <= 0 || nrow(graticule) == 0) {
    return(graticule)
  }
  g <- graticule_to_metres(graticule, x_range, y_range)
  src_geom <- sf::st_set_crs(sf::st_geometry(source), NA)
  source$band <- TRUE
  bands <- spilhaus_bands(outside / (2 * h))
  copies <- spilhaus_copies()
  parts <- list()
  for (side in names(copies)) {
    cp <- copies[[side]]
    moved <- src_geom * cp$m + cp$shift
    band <- sf::st_sfc(bands[[side]])
    hit <- which(lengths(sf::st_intersects(moved, band)) > 0)
    if (length(hit) == 0) next
    clipped <- suppressWarnings(sf::st_intersection(moved[hit], band))
    is_line <- sf::st_geometry_type(clipped) %in% c("LINESTRING", "MULTILINESTRING")
    if (!any(is_line)) next
    piece <- source[hit[is_line], ]
    sf::st_geometry(piece) <- clipped[is_line]
    for (v in intersect(c("x_start", "x_end", "y_start", "y_end"), names(piece))) {
      piece[[v]] <- NA_real_
    }
    piece$band <- TRUE
    parts[[side]] <- piece
  }
  if (length(parts) == 0) {
    return(graticule)
  }
  sf::st_geometry(g) <- sf::st_set_crs(sf::st_geometry(g), NA)
  parts <- lapply(parts, function(p) p[, names(g)])
  out <- do.call(rbind, c(list(g), parts))
  rownames(out) <- NULL
  graticule_to_panel(out, x_range, y_range)
}

# Inverse of graticule_to_metres(): metres to panel units 0-1.
graticule_to_panel <- function(graticule, x_range, y_range) {
  geom <- sf::st_set_crs(sf::st_geometry(graticule), NA)
  m <- matrix(c(1 / diff(x_range), 0, 0, 1 / diff(y_range)), 2)
  sf::st_geometry(graticule) <- (geom - c(x_range[1], y_range[1])) * m
  for (v in c("x_start", "x_end")) {
    if (v %in% names(graticule)) graticule[[v]] <- (graticule[[v]] - x_range[1]) / diff(x_range)
  }
  for (v in c("y_start", "y_end")) {
    if (v %in% names(graticule)) graticule[[v]] <- (graticule[[v]] - y_range[1]) / diff(y_range)
  }
  graticule
}

# The graticule lines inside the square (without the copies in the band).
square_part <- function(graticule) {
  if (is.null(graticule) || !"band" %in% names(graticule)) {
    return(graticule)
  }
  graticule[!graticule$band, ]
}

# Restrict a bbox (xmin, ymin, xmax, ymax) to the Spilhaus square, slightly
# inside its border. NULL if the bbox does not overlap the square.
clamp_to_square <- function(bbox) {
  h <- spilhaus_half_side * (1 - 1e-6)
  out <- c(max(bbox[1], -h), max(bbox[2], -h), min(bbox[3], h), min(bbox[4], h))
  if (out[1] >= out[3] || out[2] >= out[4]) {
    return(NULL)
  }
  out
}

# Graticule lines styled with the theme element panel.grid.major.
graticule_lines_grob <- function(graticule, theme) {
  el <- ggplot2::calc_element("panel.grid.major", theme)
  if (inherits(el, "element_blank") || is.null(graticule) || nrow(graticule) == 0) {
    return(grid::nullGrob())
  }
  gp <- grid::gpar(
    col = el$colour,
    lwd = (el$linewidth %||% 0.5) * ggplot2::.pt,
    lty = el$linetype %||% 1
  )
  grobs <- lapply(sf::st_geometry(graticule), sf::st_as_grob, gp = gp)
  do.call(grid::grobTree, grobs)
}

# TRUE if the panel shows most (>= 75 %) of the Spilhaus square on both axes.
covers_spilhaus_square <- function(panel_params) {
  side <- 2 * spilhaus_half_side
  diff(panel_params$x_range) >= 0.75 * side &&
    diff(panel_params$y_range) >= 0.75 * side
}

# Split graticule lines where they jump across an interruption of the
# projection. Works on the graticule as stored in the panel parameters
# (coordinates rescaled to 0-1 of `x_range`, `y_range`). A segment is a jump
# and removed if
# * it does not follow its meridian or parallel (geometric check, needs
#   `x_range`, `y_range`, `crs` and `datum`): the point of the meridian or
#   parallel halfway between the two ends of the segment is projected and
#   compared with the midpoint of the segment. On real segments both are
#   almost the same point; a jump goes straight through the map instead.
#   Zoomed maps cut jumps into single straight pieces, which only this
#   check finds. Likewise, the first and last vertex of a line must lie on
#   its meridian or parallel (within `max_end_offset` of the panel size):
#   a jump cut at the border of the panel has its ends anywhere.
#   Where the ends cannot be converted (e.g. in the undefined
#   corners), the length rule is used instead: a segment much longer than
#   its neighbours (local median of +-5 segments) is a jump.
# * it reverses the direction of the line (turn > `max_turn` degrees).
#   sf::st_graticule() leaves such reversals where the jump across an
#   interruption crosses the line itself: GEOS cuts the jump there, and a
#   piece of it runs back along the line from the border of the square
#   (e.g. 120 degrees E at the right border).
# Two-point pieces that end on another piece of the same line are also left
# over from such a jump and are dropped.
split_graticule <- function(graticule, x_range = NULL, y_range = NULL,
                            crs = NULL, datum = NULL, jump_factor = 4,
                            min_jump = 0.01, max_turn = 90, max_offset = 0.25,
                            max_end_offset = 0.01) {
  if (is.null(graticule) || nrow(graticule) == 0) {
    return(graticule)
  }
  geoms <- sf::st_geometry(graticule)
  attrs <- sf::st_drop_geometry(graticule)
  geometric <- !is.null(x_range) && !is.null(y_range) && !is.null(crs) &&
    !is.null(datum)
  if (geometric) {
    crs <- sf::st_crs(crs)$wkt
    datum <- sf::st_crs(datum)
    geometric <- isTRUE(sf::st_is_longlat(datum))
    datum <- datum$wkt
  }

  is_jump <- function(seg) {
    n <- length(seg)
    local <- vapply(seq_len(n), function(i) {
      nb <- seg[setdiff(max(1, i - 5):min(n, i + 5), i)]
      if (length(nb) == 0) seg[i] else stats::median(nb)
    }, numeric(1))
    seg > jump_factor * local & seg > min_jump
  }
  # segments that do not follow the meridian (type "E") or parallel ("N")
  # `degree`; NA where the check is not possible
  is_offline <- function(xy, type, degree) {
    n <- nrow(xy)
    to_m <- cbind(x_range[1] + xy[, 1] * diff(x_range),
                  y_range[1] + xy[, 2] * diff(y_range))
    ll <- suppressWarnings(
      sf::sf_project(crs, datum, to_m, keep = TRUE, warn = FALSE)
    )
    a <- ll[-n, , drop = FALSE]
    b <- ll[-1, , drop = FALSE]
    mid <- if (type == "E") {
      cbind(degree, (a[, 2] + b[, 2]) / 2)
    } else {
      dlon <- ((b[, 1] - a[, 1] + 180) %% 360) - 180
      cbind(a[, 1] + dlon / 2, degree)
    }
    mid_m <- suppressWarnings(
      sf::sf_project(datum, crs, mid, keep = TRUE, warn = FALSE)
    )
    mid_xy <- cbind((mid_m[, 1] - x_range[1]) / diff(x_range),
                    (mid_m[, 2] - y_range[1]) / diff(y_range))
    chord <- (xy[-n, , drop = FALSE] + xy[-1, , drop = FALSE]) / 2
    seg <- sqrt(rowSums(diff(xy)^2))
    offset <- sqrt(rowSums((mid_xy - chord)^2))
    offline <- offset > max_offset * seg & offset > 1e-6
    # the first and last vertex can be cut points at the border of the panel.
    # On a real line they lie on the meridian or parallel; on a jump they
    # can lie anywhere.
    end_off <- function(k) {
      on_line <- if (type == "E") cbind(degree, ll[k, 2]) else cbind(ll[k, 1], degree)
      p <- suppressWarnings(
        sf::sf_project(datum, crs, on_line, keep = TRUE, warn = FALSE)
      )
      d <- sqrt(((p[1] - to_m[k, 1]) / diff(x_range))^2 +
                  ((p[2] - to_m[k, 2]) / diff(y_range))^2)
      isTRUE(d > max_end_offset)
    }
    if (end_off(1)) offline[1] <- TRUE
    if (end_off(n)) offline[n - 1] <- TRUE
    offline
  }
  # segments after a sharp turn of the line (not next to a jump)
  is_reversal <- function(xy, jump) {
    n <- nrow(xy) - 1
    out <- logical(n)
    if (n < 2) return(out)
    d <- diff(xy)
    a <- atan2(d[, 2], d[, 1])
    turn <- abs(((diff(a) + pi) %% (2 * pi)) - pi) * 180 / pi
    for (k in seq_along(turn)) {
      if (turn[k] > max_turn && !jump[k] && !jump[k + 1]) out[k + 1] <- TRUE
    }
    out
  }

  pieces <- list()
  rows <- integer(0)
  for (i in seq_along(geoms)) {
    xy <- sf::st_coordinates(geoms[[i]])[, c("X", "Y"), drop = FALSE]
    xy <- xy[stats::complete.cases(xy), , drop = FALSE]
    if (nrow(xy) < 2) next
    seg <- sqrt(rowSums(diff(xy)^2))
    jump <- is_jump(seg)
    if (geometric && !is.null(attrs$type) && !is.null(attrs$degree)) {
      offline <- is_offline(xy, attrs$type[i], attrs$degree[i])
      jump <- ifelse(is.na(offline), jump, offline)
    }
    jump <- jump | is_reversal(xy, jump)
    # a jump segment is removed: its end starts a new group
    group <- c(0, cumsum(jump))
    for (g in unique(group)) {
      part <- xy[group == g, , drop = FALSE]
      if (nrow(part) < 2) next
      pieces[[length(pieces) + 1]] <- sf::st_linestring(part)
      rows <- c(rows, i)
    }
  }
  if (length(pieces) == 0) {
    return(graticule[0, ])
  }
  # two-point leftovers of a jump: they end on another piece of the same line
  line_id <- paste(attrs$type, attrs$degree)[rows]
  leftover <- vapply(seq_along(pieces), function(k) {
    p <- pieces[[k]]
    if (nrow(p) != 2) return(FALSE)
    same <- setdiff(which(line_id == line_id[k]), k)
    any(vapply(same, function(j) {
      q <- pieces[[j]]
      any(abs(q[, 1] - p[1, 1]) + abs(q[, 2] - p[1, 2]) < 1e-9 |
          abs(q[, 1] - p[2, 1]) + abs(q[, 2] - p[2, 2]) < 1e-9)
    }, logical(1)))
  }, logical(1))
  pieces <- pieces[!leftover]
  rows <- rows[!leftover]
  if (length(pieces) == 0) {
    return(graticule[0, ])
  }

  out <- attrs[rows, , drop = FALSE]
  rownames(out) <- NULL
  start <- t(vapply(pieces, function(p) p[1, ], numeric(2)))
  end <- t(vapply(pieces, function(p) p[nrow(p), ], numeric(2)))
  angle <- function(a, b) atan2(b[2] - a[2], b[1] - a[1]) * 180 / pi
  if ("x_start" %in% names(out)) out$x_start <- start[, 1]
  if ("y_start" %in% names(out)) out$y_start <- start[, 2]
  if ("x_end" %in% names(out)) out$x_end <- end[, 1]
  if ("y_end" %in% names(out)) out$y_end <- end[, 2]
  if ("angle_start" %in% names(out)) {
    out$angle_start <- vapply(pieces, function(p) angle(p[1, ], p[2, ]), numeric(1))
  }
  if ("angle_end" %in% names(out)) {
    out$angle_end <- vapply(pieces, function(p) {
      n <- nrow(p)
      angle(p[n - 1, ], p[n, ])
    }, numeric(1))
  }
  sf::st_sf(out, geometry = sf::st_sfc(pieces, crs = sf::st_crs(geoms)))
}

# Candidate positions for inline labels: points along each graticule line
# inside the panel, at least `spacing` apart (panel units 0-1).
graticule_label_positions <- function(graticule, spacing = 0.15, margin = 0.02) {
  empty <- data.frame(row = integer(0), x = numeric(0), y = numeric(0),
                      dx = numeric(0), dy = numeric(0))
  if (is.null(graticule) || nrow(graticule) == 0) {
    return(empty)
  }
  geoms <- sf::st_geometry(graticule)
  cand <- list()
  for (i in seq_along(geoms)) {
    xy <- sf::st_coordinates(geoms[[i]])[, c("X", "Y"), drop = FALSE]
    inside <- xy[, 1] > margin & xy[, 1] < 1 - margin &
      xy[, 2] > margin & xy[, 2] < 1 - margin
    # runs of consecutive vertices inside the panel
    run <- cumsum(c(TRUE, diff(inside) != 0))
    for (r in unique(run[inside])) {
      part <- xy[run == r, , drop = FALSE]
      if (nrow(part) < 2) next
      seg <- sqrt(rowSums(diff(part)^2))
      len <- sum(seg)
      if (len < spacing / 2) next
      # labels at the middle, plus every `spacing * 2` along long lines
      n <- max(1, floor(len / (2 * spacing)))
      at <- (seq_len(n) - 0.5) / n * len
      cum <- c(0, cumsum(seg))
      for (a in at) {
        k <- max(1, min(length(seg), findInterval(a, cum)))
        f <- if (seg[k] > 0) (a - cum[k]) / seg[k] else 0
        p <- part[k, ] + f * (part[k + 1, ] - part[k, ])
        d <- part[k + 1, ] - part[k, ]
        cand[[length(cand) + 1]] <- data.frame(
          row = i, x = p[1], y = p[2], dx = d[1], dy = d[2], len = len
        )
      }
    }
  }
  if (length(cand) == 0) {
    return(empty)
  }
  cand <- do.call(rbind, cand)
  # prefer labels on long lines, drop labels closer than `spacing`
  cand <- cand[order(-cand$len), ]
  keep <- logical(nrow(cand))
  for (j in seq_len(nrow(cand))) {
    if (!any(keep)) {
      keep[j] <- TRUE
      next
    }
    d <- sqrt((cand$x[keep] - cand$x[j])^2 + (cand$y[keep] - cand$y[j])^2)
    keep[j] <- all(d >= spacing)
  }
  out <- cand[keep, c("row", "x", "y", "dx", "dy")]
  rownames(out) <- NULL
  out
}

# Grob with the inline graticule labels. The text style comes from the
# theme element axis.text; the rotation follows the line and is computed at
# drawing time, when the panel's aspect ratio is known.
inline_graticule_labels <- function(graticule, theme, spacing = 0.15, halo = NULL) {
  pos <- graticule_label_positions(graticule, spacing = spacing)
  if (nrow(pos) == 0) {
    return(grid::nullGrob())
  }
  el <- ggplot2::calc_element("axis.text", theme)
  if (inherits(el, "element_blank")) {
    return(grid::nullGrob())
  }
  if (is.null(halo)) {
    bg <- ggplot2::calc_element("panel.background", theme)
    halo <- if (inherits(bg, "element_blank") || is.null(bg$fill)) "white" else bg$fill
  }
  labels <- graticule$degree_label[pos$row]
  grid::gTree(
    pos = pos,
    labels = labels,
    gp = grid::gpar(
      col = el$colour %||% "grey30",
      fontsize = el$size %||% 8,
      fontfamily = el$family %||% "",
      fontface = el$face %||% "plain"
    ),
    halo = halo,
    cl = "spilhaus_inline_labels"
  )
}

#' @exportS3Method grid::makeContent
makeContent.spilhaus_inline_labels <- function(x) {
  pos <- x$pos
  # direction of the line in absolute units, so the angle is correct for
  # any panel aspect ratio
  dx <- grid::convertWidth(grid::unit(pos$dx, "npc"), "inches", valueOnly = TRUE)
  dy <- grid::convertHeight(grid::unit(pos$dy, "npc"), "inches", valueOnly = TRUE)
  angle <- atan2(dy, dx) * 180 / pi
  angle <- ifelse(angle > 90, angle - 180, ifelse(angle < -90, angle + 180, angle))

  halo_offsets <- if (!is.null(x$halo) && !is.na(x$halo)) {
    r <- 0.06 * x$gp$fontsize / 8  # mm, grows with the font size
    a <- seq(0, 2 * pi, length.out = 9)[-9]
    cbind(cos(a), sin(a)) * r
  } else {
    NULL
  }

  children <- list()
  for (i in seq_len(nrow(pos))) {
    lab <- x$labels[[i]]
    if (is.null(lab) || (length(lab) == 1 && !is.language(lab) && is.na(lab))) next
    if (!is.null(halo_offsets)) {
      for (k in seq_len(nrow(halo_offsets))) {
        children[[length(children) + 1]] <- grid::textGrob(
          lab,
          x = grid::unit(pos$x[i], "npc") + grid::unit(halo_offsets[k, 1], "mm"),
          y = grid::unit(pos$y[i], "npc") + grid::unit(halo_offsets[k, 2], "mm"),
          rot = angle[i],
          gp = grid::gpar(col = x$halo, fontsize = x$gp$fontsize,
                          fontfamily = x$gp$fontfamily, fontface = x$gp$fontface)
        )
      }
    }
    children[[length(children) + 1]] <- grid::textGrob(
      lab,
      x = grid::unit(pos$x[i], "npc"),
      y = grid::unit(pos$y[i], "npc"),
      rot = angle[i],
      gp = x$gp
    )
  }
  grid::setChildren(x, do.call(grid::gList, children))
}

`%||%` <- function(a, b) if (is.null(a)) b else a
