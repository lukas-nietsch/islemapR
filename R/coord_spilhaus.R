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

    setup_panel_params = function(self, scale_x, scale_y, params = list()) {
      # Let coord_sf() set up the panel without a graticule: outside the
      # Spilhaus square the projection is undefined (PROJ returns Inf), and
      # coord_sf() would fail on panels reaching beyond it, e.g. for data
      # extended with spilhaus_extend().
      # The label fixup is skipped for this call, it would fail on the empty
      # graticule when the scales have custom labels.
      datum <- self$datum
      self$datum <- NA
      self$fixup_graticule_labels <- function(graticule, ...) graticule
      restore <- function() {
        self$datum <- datum
        if (exists("fixup_graticule_labels", envir = self, inherits = FALSE)) {
          rm("fixup_graticule_labels", envir = self)
        }
      }
      on.exit(restore(), add = TRUE)
      panel_params <- ggplot2::ggproto_parent(ggplot2::CoordSf, self)$
        setup_panel_params(scale_x, scale_y, params)
      restore()

      graticule <- spilhaus_graticule(
        self, panel_params$x_range, panel_params$y_range,
        scale_x, scale_y, params
      )
      # without a graticule keep the empty one from coord_sf(), so the
      # element exists (avoids partial matching of `$graticule`)
      if (!is.null(graticule)) {
        panel_params$graticule <- graticule
      }

      mode <- self$graticule_labels
      if (mode == "auto") {
        mode <- if (covers_spilhaus_square(panel_params)) "inline" else "axes"
      }
      panel_params$graticule_labels <- mode
      if (mode %in% c("inline", "none")) {
        # no axis labels: nothing matches these graticule types
        panel_params$label_axes <- list(top = "", bottom = "", left = "", right = "")
        panel_params$label_graticule <- ""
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
          panel_params[["graticule"]], theme,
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
spilhaus_graticule <- function(coord, x_range, y_range, scale_x, scale_y, params) {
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
    lat = waiver_null(scale_y$breaks), lon = waiver_null(scale_x$breaks),
    datum = datum, ndiscr = coord$ndiscr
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
  split_graticule(graticule)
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
# (coordinates rescaled to 0-1). A jump is a segment much longer than its
# neighbouring segments on the same line (local median of +-5 segments).
split_graticule <- function(graticule, jump_factor = 4, min_jump = 0.01) {
  if (is.null(graticule) || nrow(graticule) == 0) {
    return(graticule)
  }
  geoms <- sf::st_geometry(graticule)
  attrs <- sf::st_drop_geometry(graticule)

  is_jump <- function(seg) {
    n <- length(seg)
    local <- vapply(seq_len(n), function(i) {
      nb <- seg[setdiff(max(1, i - 5):min(n, i + 5), i)]
      if (length(nb) == 0) seg[i] else stats::median(nb)
    }, numeric(1))
    seg > jump_factor * local & seg > min_jump
  }

  pieces <- list()
  rows <- integer(0)
  for (i in seq_along(geoms)) {
    xy <- sf::st_coordinates(geoms[[i]])[, c("X", "Y"), drop = FALSE]
    xy <- xy[stats::complete.cases(xy), , drop = FALSE]
    if (nrow(xy) < 2) next
    seg <- sqrt(rowSums(diff(xy)^2))
    jump <- is_jump(seg)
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
