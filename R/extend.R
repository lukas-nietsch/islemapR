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
#'   length (e.g. `0.08` = 8 %, about 2 700 km).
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
#' # rasters, e.g. the standard bathymetry
#' bathymetry <- spilhaus_extend(world_elevation("bathymetry"))
#' ggplot() +
#'   geom_spilhaus(data = bathymetry) +
#'   scale_fill_bathymetry() +
#'   geom_spilhaus(data = land, fill = "grey85", colour = NA) +
#'   coord_spilhaus(expand = FALSE)
#' }
spilhaus_extend <- function(x, width = 0.08) {
  check_number(width, "width", max = 0.5)
  if (width == 0) {
    stop("`width` must be a single number between 0 and 0.5, not 0.", call. = FALSE)
  }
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

# Band polygons (outside the square, without the corners)
spilhaus_bands <- function(width) {
  h <- spilhaus_half_side
  w <- width * 2 * h
  box <- function(x1, x2, y1, y2) {
    sf::st_polygon(list(rbind(c(x1, y1), c(x2, y1), c(x2, y2), c(x1, y2), c(x1, y1))))
  }
  list(
    left   = box(-h - w, -h, -h, h),
    right  = box(h, h + w, -h, h),
    bottom = box(-h, h, -h - w, -h),
    top    = box(-h, h, h, h + w)
  )
}

extend_sf <- function(x, width) {
  crs <- sf::st_crs(x)
  geom <- sf::st_geometry(x)
  bands <- spilhaus_bands(width)
  copies <- spilhaus_copies()
  is_point <- all(sf::st_geometry_type(geom) %in% c("POINT", "MULTIPOINT"))

  parts <- list()
  for (side in names(copies)) {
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
  w <- width * 2 * h
  out <- terra::extend(x, terra::ext(-h - w, h + w, -h - w, h + w))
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
# The ring is computed on a raster of `resolution` metres from world_ocean
# (extended by `extend`, see spilhaus_extend()). Distances are measured in the
# Spilhaus plane.
#
# x:          sf, sfc, SpatVector (returned as sf) or SpatRaster in ESRI:54099
# distance:   width of the land ring in metres
# extend:     width of the band around the square, as in spilhaus_extend()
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
  key <- paste("ring_area", distance, extend, paste(keep, collapse = "|"), resolution)
  cached(key, function() {
    p <- sf::st_as_sf(terra::as.polygons(r, dissolve = TRUE))
    sf::st_sf(geometry = sf::st_cast(sf::st_make_valid(sf::st_geometry(p)), "MULTIPOLYGON"))
  })
}

# Raster template covering the square plus the band, with an exact extent
spilhaus_template <- function(width, resolution) {
  spilhaus_template_raster(resolution, width)
}

# Connected world ocean (largest patch) and the distance to it in metres.
# Cached for the session: it is the slowest step and the same for all layers
# and the fade of a plot.
ocean_distance <- function(width, resolution) {
  cached(paste("ocean_distance", width, resolution),
         function() compute_ocean_distance(width, resolution))
}

compute_ocean_distance <- function(width, resolution) {
  template <- spilhaus_template(width, resolution)
  ocean <- islemapR::world_ocean
  if (width > 0) ocean <- spilhaus_extend(ocean, width)
  oc <- terra::rasterize(terra::vect(ocean), template)
  p <- terra::patches(oc, directions = 8)
  fq <- terra::freq(p)
  main <- fq$value[which.max(fq$count)]
  main_ocean <- terra::ifel(p == main, 1, NA)
  list(
    template = template,
    ocean = main_ocean,
    dist = terra::distance(main_ocean)
  )
}

# 1 inside the ring (main ocean + land within `distance` + kept regions),
# NA outside
ring_raster <- function(distance, width, keep, resolution) {
  check_number(distance, "distance")
  check_number(width, "extend", max = 0.5)
  check_number(resolution, "resolution", min = 100)
  check_keep(keep)
  key <- paste("ring", distance, width, paste(keep, collapse = "|"), resolution)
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
  if (width > 0) kept <- spilhaus_extend(kept, width)
  terra::rasterize(terra::vect(kept), template)
}
