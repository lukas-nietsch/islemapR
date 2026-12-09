# Fade land towards the edges of a Spilhaus map (internal, used by
# spilhaus_frame()).
#
# annotation_spilhaus_fade() returns a veil in `colour` that becomes more
# opaque with increasing distance from the ocean. Coastal land stays fully
# visible, the continents fade out towards the edges of the Spilhaus square,
# and the oceans stay in the foreground. Regions in `keep` are never faded.
# The veil covers all layers added before it.
#
# The distance to the ocean is measured in the Spilhaus plane (metres of
# ESRI:54099), based on the connected world ocean in world_ocean; inland seas
# such as the Caspian Sea do not count.
#
# start, end: distance from the ocean in metres where the fade starts (land fully
#             visible up to here) and ends (land fully covered from here on).
#             `start = NULL` switches the distance fade off (only `edge`).
# colour:     colour of the veil, usually the plot or panel background
# keep:       names of world_regions that are never faded, or NULL
# edge:       width of an additional fade along the border of the map, as
#             fraction of the side length; 0 keeps a sharp border
# extend:     width of the band around the square, as in spilhaus_extend():
#             one number for all sides or the widths of each side (see
#             band_widths())
# resolution: approximate cell size of the veil in metres
#
# annotation_spilhaus_fade() returns a ggplot2::annotation_raster() layer,
# spilhaus_fade_mask() a SpatRaster with the opacity of the veil (0 = visible,
# 1 = covered).
annotation_spilhaus_fade <- function(start = 300000,
                                     end = 800000,
                                     colour = "white",
                                     keep = c("Africa", "Australia", "Antarctica"),
                                     edge = 0,
                                     extend = 0,
                                     resolution = 25000) {
  mask <- spilhaus_fade_mask(start = start, end = end, keep = keep,
                             edge = edge, extend = extend,
                             resolution = resolution)
  alpha <- terra::as.matrix(mask, wide = TRUE)  # row 1 = top of the map
  alpha[is.na(alpha)] <- 0

  rgb <- grDevices::col2rgb(colour, alpha = TRUE)[, 1] / 255
  img <- grDevices::rgb(rgb[1], rgb[2], rgb[3], alpha * rgb[4])
  img <- matrix(img, nrow = nrow(alpha), ncol = ncol(alpha))

  e <- as.vector(terra::ext(mask))
  ggplot2::annotation_raster(
    grDevices::as.raster(img),
    xmin = e[["xmin"]], xmax = e[["xmax"]],
    ymin = e[["ymin"]], ymax = e[["ymax"]],
    interpolate = TRUE
  )
}

spilhaus_fade_mask <- function(start = 300000,
                               end = 800000,
                               keep = c("Africa", "Australia", "Antarctica"),
                               edge = 0,
                               extend = 0,
                               resolution = 25000) {
  if (!is.null(start)) {
    check_number(start, "start")
    check_number(end, "end")
    if (end <= start) {
      stop("`end` must be larger than `start`.", call. = FALSE)
    }
  }
  check_number(edge, "edge")
  if (edge >= 0.5) {
    stop("`edge` must be smaller than 0.5.", call. = FALSE)
  }
  check_number(max(extend), "extend", max = 0.5)
  check_number(resolution, "resolution", min = 100)
  check_keep(keep)

  # distance to the connected world ocean in metres (0 in the ocean); inland
  # seas such as the Caspian Sea do not count as coast
  od <- ocean_distance(extend, resolution)
  template <- od$template

  if (is.null(start)) {
    a <- terra::init(template, 0)
  } else {
    # smooth step from 0 (visible) at `start` to 1 (covered) at `end`
    a <- terra::clamp((od$dist - start) / (end - start), 0, 1)
    a <- a * a * (3 - 2 * a)
    if (length(keep) > 0) {
      kept <- kept_raster(keep, extend, template)
      a <- terra::ifel(is.na(kept), a, 0)
    }
  }

  if (edge > 0) {
    # distance to the nearest border of the map, as fraction of its longer
    # side; negative in the cells beyond the border
    map <- band_extent(extend)
    xy <- terra::crds(template, na.rm = FALSE)
    border <- pmin(xy[, 1] - map[["xmin"]], map[["xmax"]] - xy[, 1],
                   xy[, 2] - map[["ymin"]], map[["ymax"]] - xy[, 2]) /
      max(map[["xmax"]] - map[["xmin"]], map[["ymax"]] - map[["ymin"]])
    e <- pmin(pmax(1 - border / edge, 0), 1)
    e <- e * e * (3 - 2 * e)
    edge_r <- template
    terra::values(edge_r) <- e
    a <- max(a, edge_r)
  }

  names(a) <- "fade"
  a
}
