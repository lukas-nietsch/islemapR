#' Extend Spilhaus data beyond the edges of the square
#'
#' The Spilhaus square tiles the plane: the left edge continues at the
#' bottom edge and the right edge at the top edge, each rotated by 90
#' degrees. `spilhaus_extend()` adds rotated copies of the data in a band
#' around the square, so oceans and coastlines that are cut by the edges
#' continue (e.g. the Gulf of Mexico at the left edge). The corners stay
#' empty.
#'
#' @param x Data in `ESRI:54099`: an `sf` or `sfc` object, a
#'   `terra::SpatVector` (returned as `sf`) or a `terra::SpatRaster`.
#' @param width Width of the band around the square, as fraction of the side
#'   length (`0.08` = 8 %, about 2 700 km). Between 0 and 0.5.
#' @param sides Sides of the square that get a band, in one of two forms:
#'   * names: one or more of `"left"`, `"right"`, `"bottom"` and `"top"`,
#'     e.g. `c("left", "bottom")`. Each of them gets a band of `width`.
#'     By default all four.
#'   * widths per side: e.g. `c(left = 0.08, bottom = 0.05)`. Each side gets
#'     its own width (between 0 and 0.5) and `width` is ignored. Sides that
#'     are not listed get no band.
#'
#' @return An object of the same class as `x` (`sf` for `SpatVector`),
#'   covering the square plus the band. For `sf`, lines and polygons of the
#'   copies are merged with the original features; points are added as extra
#'   rows. Use [coord_spilhaus()] with `expand = FALSE` to show the full
#'   extent.
#' @seealso [spilhaus_frame()], which extends all map layers of a plot at
#'   once and can also clip them to a ring of coastal land and fade the land.
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ocean <- spilhaus_extend(world_ocean)
#' land  <- spilhaus_extend(world_land)
#'
#' ggplot() +
#'   geom_spilhaus(data = ocean, fill = "#D6F1FA", colour = NA) +
#'   geom_spilhaus(data = land, fill = "grey85", colour = NA) +
#'   coord_spilhaus(expand = FALSE)
#'
#' # only to the left and to the bottom
#' ocean_lb <- spilhaus_extend(world_ocean, sides = c("left", "bottom"))
#'
#' # different widths: wide on the left, narrow at the bottom
#' ocean_lb2 <- spilhaus_extend(world_ocean, sides = c(left = 0.1, bottom = 0.03))
#'
#' # rasters, e.g. the standard bathymetry
#' bathymetry <- spilhaus_extend(world_elevation("bathymetry"))
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_islemap("bathymetry") +
#'   geom_spilhaus(data = land, fill = "grey85", colour = NA) +
#'   coord_spilhaus(expand = FALSE)
#' }
spilhaus_extend <- function(x, width = 0.08,
                            sides = c("left", "right", "bottom", "top")) {
  widths <- side_widths(width, sides)
  if (all(widths == 0)) {
    stop("At least one side needs a band wider than 0: set `width` or the ",
         "widths in `sides`.", call. = FALSE)
  }
  extend_data(x, widths)
}

# spilhaus_extend() with the band widths of each side (internal; see
# band_widths()). Sides with width 0 get no band.
extend_data <- function(x, width) {
  width <- band_widths(width)
  if (inherits(x, "SpatRaster")) {
    return(extend_raster(x, width))
  }
  if (inherits(x, "SpatVector")) {
    x <- sf::st_as_sf(x)
  }
  if (inherits(x, "sfc")) {
    return(sf::st_geometry(extend_sf(sf::st_sf(geometry = x), width)))
  }
  if (inherits(x, "sf")) {
    return(extend_sf(x, width))
  }
  stop("`x` must be an sf, sfc, terra::SpatVector or terra::SpatRaster object.",
       call. = FALSE)
}

# The four copies: source coordinates (x, y) -> target (x', y')
#   left / right:  (-y, x) shifted by -2h / +2h along x
#   bottom / top:  ( y,-x) shifted by -2h / +2h along y
spilhaus_copies <- function() {
  h2 <- 2 * spilhaus_half_side
  rot_lr <- matrix(c(0, -1, 1, 0), 2)  # (x, y) %*% m = (-y, x)
  rot_bt <- matrix(c(0, 1, -1, 0), 2)  # (x, y) %*% m = ( y, -x)
  list(
    left   = list(m = rot_lr, shift = c(-h2, 0)),
    right  = list(m = rot_lr, shift = c(h2, 0)),
    bottom = list(m = rot_bt, shift = c(0, -h2)),
    top    = list(m = rot_bt, shift = c(0, h2))
  )
}

spilhaus_sides <- c("left", "right", "bottom", "top")

# The band widths of each side (see band_widths()) from the arguments
# `width` and `sides` of spilhaus_extend() and spilhaus_frame(). `sides` is
# either names of sides (each gets `width`) or widths per side, e.g.
# c(left = 0.08, bottom = 0.05); then `width` is ignored and the sides not
# listed get no band.
side_widths <- function(width, sides) {
  hint <- paste0(
    "`sides` must be names of sides, e.g. c(\"left\", \"bottom\"), or widths ",
    "per side, e.g. c(left = 0.08, bottom = 0.05). The sides are \"left\", ",
    "\"right\", \"bottom\" and \"top\"."
  )
  if (is.numeric(sides)) {
    nm <- names(sides)
    if (length(sides) == 0 || is.null(nm) || anyNA(nm) ||
        !all(nm %in% spilhaus_sides) || anyDuplicated(nm)) {
      stop(hint, call. = FALSE)
    }
    for (side in nm) {
      check_number(sides[[side]], paste0("sides[\"", side, "\"]"), max = 0.5)
    }
    w <- stats::setNames(numeric(4), spilhaus_sides)
    w[nm] <- sides
    return(w)
  }
  if (!is.character(sides) || length(sides) == 0 || anyNA(sides) ||
      !is.null(names(sides)) || !all(sides %in% spilhaus_sides)) {
    # e.g. c("left", top = 0.1): R turns the number into text
    stop(hint, " Names and widths cannot be mixed.", call. = FALSE)
  }
  check_number(width, "width", max = 0.5)
  band_widths(width, unique(sides))
}

# Width of the band on each side of the square (named vector left, right,
# bottom, top; fraction of the side length). `width` is one number for the
# `sides` (the others get 0) or already such a vector.
band_widths <- function(width, sides = spilhaus_sides) {
  if (length(width) == 4L && setequal(names(width), spilhaus_sides)) {
    return(width[spilhaus_sides])
  }
  w <- stats::setNames(numeric(4), spilhaus_sides)
  w[sides] <- width
  w
}

# Extent of the square plus its bands in metres: c(xmin, xmax, ymin, ymax)
band_extent <- function(width) {
  h <- spilhaus_half_side
  w <- band_widths(width) * 2 * h
  c(xmin = -h - w[["left"]], xmax = h + w[["right"]],
    ymin = -h - w[["bottom"]], ymax = h + w[["top"]])
}

# Band polygons (outside the square, without the corners), only for the
# sides with a band
spilhaus_bands <- function(width) {
  h <- spilhaus_half_side
  w <- band_widths(width) * 2 * h
  box <- function(x1, x2, y1, y2) {
    sf::st_polygon(list(rbind(c(x1, y1), c(x2, y1), c(x2, y2), c(x1, y2), c(x1, y1))))
  }
  bands <- list(
    left   = box(-h - w[["left"]], -h, -h, h),
    right  = box(h, h + w[["right"]], -h, h),
    bottom = box(-h, h, -h - w[["bottom"]], -h),
    top    = box(-h, h, h, h + w[["top"]])
  )
  bands[w > 0]
}

extend_sf <- function(x, width) {
  crs <- sf::st_crs(x)
  geom <- sf::st_geometry(x)
  bands <- spilhaus_bands(width)
  copies <- spilhaus_copies()
  is_point <- all(sf::st_geometry_type(geom) %in% c("POINT", "MULTIPOINT"))

  parts <- list()
  for (side in names(bands)) {
    cp <- copies[[side]]
    g <- sf::st_set_crs(geom * cp$m + cp$shift, crs)
    band <- sf::st_sfc(bands[[side]], crs = crs)
    hit <- lengths(sf::st_intersects(g, band)) > 0
    if (!any(hit)) next
    clipped <- suppressWarnings(sf::st_intersection(g[hit], band))
    keep <- !sf::st_is_empty(clipped)
    parts[[side]] <- data.frame(row = which(hit)[keep])
    parts[[side]]$geometry <- clipped[keep]
  }
  if (length(parts) == 0) {
    return(x)
  }
  ext <- do.call(rbind, parts)
  ext_geom <- sf::st_sfc(do.call(c, lapply(parts, function(p) p$geometry)), crs = crs)

  if (is_point) {
    out <- x[ext$row, ]
    sf::st_geometry(out) <- ext_geom
    out <- rbind(x, out)
    rownames(out) <- NULL
    return(out)
  }

  # merge the copies with their original feature (dissolves the seams along
  # the edges of the square)
  merged <- lapply(seq_len(nrow(x)), function(i) {
    add <- ext_geom[ext$row == i]
    if (length(add) == 0) return(geom[[i]])
    sf::st_union(c(geom[i], add))[[1]]
  })
  merged <- sf::st_sfc(merged, crs = crs)
  type <- as.character(sf::st_geometry_type(geom, by_geometry = FALSE))
  if (type %in% c("POLYGON", "MULTIPOLYGON")) {
    merged <- sf::st_cast(sf::st_make_valid(merged), "MULTIPOLYGON")
  } else if (type %in% c("LINESTRING", "MULTILINESTRING")) {
    merged <- sf::st_cast(sf::st_line_merge(merged), "MULTILINESTRING")
  }
  sf::st_geometry(x) <- merged
  x
}

extend_raster <- function(x, width) {
  h <- spilhaus_half_side
  e <- band_extent(width)
  out <- terra::extend(x, terra::ext(e[["xmin"]], e[["xmax"]], e[["ymin"]], e[["ymax"]]))
  xy <- terra::xyFromCell(out, seq_len(terra::ncell(out)))
  X <- xy[, 1]
  Y <- xy[, 2]
  # every cell with its centre outside the square gets the copied value, also
  # cells of a raster reaching slightly beyond the square (e.g. after
  # terra::aggregate() with a remainder), which would otherwise leave an
  # empty row or column along the edge
  outside <- abs(X) > h | abs(Y) > h
  h2 <- 2 * h
  src <- matrix(NA_real_, nrow(xy), 2)
  left <- outside & X < -h & abs(Y) <= h
  right <- outside & X > h & abs(Y) <= h
  bottom <- outside & Y < -h & abs(X) <= h
  top <- outside & Y > h & abs(X) <= h
  # inverse of the copy transformations: target -> source
  src[left, ] <- cbind(Y[left], -h2 - X[left])
  src[right, ] <- cbind(Y[right], h2 - X[right])
  src[bottom, ] <- cbind(-h2 - Y[bottom], X[bottom])
  src[top, ] <- cbind(h2 - Y[top], X[top])
  cells <- which(left | right | bottom | top)
  if (length(cells) > 0) {
    vals <- terra::extract(x, src[cells, , drop = FALSE])
    out[cells] <- as.matrix(vals)
  }
  out
}

# Clip Spilhaus data to the oceans and a ring of coastal land (internal,
# used by spilhaus_frame()).
#
# Keeps the connected world ocean plus all land within `distance` metres of it
# (and the regions in `keep` completely), and removes everything else: the
# interiors of the continents, inland seas and lakes, and remote pieces of
# land and sea at the edges of the square.
#
# Which seas belong to the world ocean is decided on the polygons of
# world_ocean (see connected_ocean()), the distances on a raster of
# `resolution` metres. Distances are measured in the Spilhaus plane.
#
# x:          sf, sfc, SpatVector (returned as sf) or SpatRaster in ESRI:54099
# distance:   width of the land ring in metres
# extend:     width of the band around the square, as in spilhaus_extend():
#             one number for all sides or the widths of each side (see
#             band_widths())
# keep:       names of world_regions kept completely, or NULL
# resolution: cell size in metres for computing the ring
#
# Returns x clipped to the ring; spilhaus_ring_area() returns the ring as sf
# polygon.
spilhaus_ring <- function(x, distance = 1000000, extend = 0.08,
                          keep = c("Africa", "Australia", "Antarctica"),
                          resolution = 25000) {
  if (inherits(x, "SpatVector")) {
    x <- sf::st_as_sf(x)
  }
  if (inherits(x, "SpatRaster")) {
    mask <- ring_raster(distance, extend, keep, resolution)
    mask <- terra::resample(mask, x, method = "near")
    return(terra::mask(x, mask))
  }
  if (!inherits(x, c("sf", "sfc"))) {
    stop("`x` must be an sf, sfc, terra::SpatVector or terra::SpatRaster object.",
         call. = FALSE)
  }
  area <- spilhaus_ring_area(distance, extend, keep, resolution)
  area <- sf::st_set_crs(area, sf::st_crs(x))
  suppressWarnings(sf::st_intersection(x, sf::st_geometry(area)))
}

spilhaus_ring_area <- function(distance = 1000000, extend = 0.08,
                               keep = c("Africa", "Australia", "Antarctica"),
                               resolution = 25000) {
  r <- ring_raster(distance, extend, keep, resolution)
  key <- paste("ring_area", distance, width_key(extend),
               paste(keep, collapse = "|"), resolution)
  cached(key, function() {
    p <- sf::st_as_sf(terra::as.polygons(r, dissolve = TRUE))
    sf::st_sf(geometry = sf::st_cast(sf::st_make_valid(sf::st_geometry(p)), "MULTIPOLYGON"))
  })
}

# Text for the cache keys: the widths of the four bands
width_key <- function(width) {
  paste(band_widths(width), collapse = "/")
}

# Raster template covering the square plus the bands, with cells of about
# `resolution` metres (whole metres) that fit the square exactly. It reaches one cell
# beyond the map on every side, so a fade made from it covers the map up to
# its border.
spilhaus_template <- function(width, resolution) {
  h <- spilhaus_half_side
  # a whole number of metres that divides the side of the square: all
  # coordinates of the raster are exact, so its cells are exactly square
  # (terra::distance() needs that)
  side <- 2 * h
  n_all <- seq_len(floor(side / 100))
  n_all <- n_all[side %% n_all == 0 & n_all >= 2]
  n <- n_all[which.min(abs(n_all - side / resolution))]
  res <- side / n
  cells <- ceiling(band_widths(width) * 2 * h / res - 1e-9) + 1
  # square cells: the same cell size from the extent in x and y
  terra::rast(
    terra::ext(-h - cells[["left"]] * res, h + cells[["right"]] * res,
               -h - cells[["bottom"]] * res, h + cells[["top"]] * res),
    ncols = n + cells[["left"]] + cells[["right"]],
    nrows = n + cells[["bottom"]] + cells[["top"]],
    crs = spilhaus_crs_code
  )
}

# Points in the Black Sea and the Sea of Azov: they count as part of the
# world ocean (in world_ocean, the Bosporus and the Kerch Strait are too
# narrow to connect them)
connected_seas <- data.frame(name = c("Black Sea", "Sea of Azov"),
                             lon = c(34, 36.5), lat = c(43, 46))

# The world ocean as polygons (sfc, ESRI:54099), extended by `width`: the
# largest polygon of world_ocean, with all seas connected to it (e.g. the
# Mediterranean) and the seas in `connected_seas`. Inland seas such as the
# Caspian Sea and lakes are not part of it. Taken from the polygons, it does
# not depend on the resolution of a raster: narrow straits such as
# Gibraltar stay open.
connected_ocean <- function(width) {
  cached(paste("connected_ocean", width_key(width)), function() {
    ocean <- extend_data(islemapR::world_ocean, width)
    parts <- sf::st_cast(sf::st_union(sf::st_geometry(ocean)), "POLYGON")
    main <- which.max(as.numeric(sf::st_area(parts)))
    seas <- sf::st_as_sf(connected_seas, coords = c("lon", "lat"), crs = 4326)
    seas <- sf::st_transform(seas, sf::st_crs(parts))
    extra <- unlist(sf::st_intersects(seas, parts))
    sf::st_union(parts[unique(c(main, extra))])
  })
}

# The world ocean on a raster (1 ocean, NA elsewhere) and the distance to it
# in metres. Cached for the session: it is the slowest step and the same for
# all layers and the fade of a plot.
ocean_distance <- function(width, resolution) {
  cached(paste("ocean_distance", width_key(width), resolution),
         function() compute_ocean_distance(width, resolution))
}

compute_ocean_distance <- function(width, resolution) {
  template <- spilhaus_template(width, resolution)
  ocean <- terra::rasterize(terra::vect(connected_ocean(width)), template)
  list(
    template = template,
    ocean = ocean,
    dist = terra::distance(ocean)
  )
}

# 1 inside the ring (main ocean + land within `distance` + kept regions),
# NA outside
ring_raster <- function(distance, width, keep, resolution) {
  check_number(distance, "distance")
  check_number(max(width), "extend", max = 0.5)
  check_number(resolution, "resolution", min = 100)
  check_keep(keep)
  key <- paste("ring", distance, width_key(width), paste(keep, collapse = "|"),
               resolution)
  cached(key, function() {
    od <- ocean_distance(width, resolution)
    inside <- od$dist <= distance
    if (length(keep) > 0) {
      inside <- inside | !is.na(kept_raster(keep, width, od$template))
    }
    r <- terra::ifel(inside, 1, NA)
    names(r) <- "ring"
    r
  })
}

# Stop if `keep` names regions that do not exist
check_keep <- function(keep) {
  unknown <- setdiff(keep, islemapR::world_regions$region)
  if (length(unknown) > 0) {
    stop("Unknown region(s) in `keep`: ", paste(unknown, collapse = ", "),
         ". See `world_regions$region`.", call. = FALSE)
  }
  invisible(TRUE)
}

# Raster of the kept regions (1 inside, NA outside), extended by `width`
kept_raster <- function(keep, width, template) {
  regions <- islemapR::world_regions
  kept <- regions[regions$region %in% keep, ]
  kept <- extend_data(kept, width)
  terra::rasterize(terra::vect(kept), template)
}
