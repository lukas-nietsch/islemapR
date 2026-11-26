# Standard colour ramps --------------------------------------------------------
#
# Anchor values (m) and colours, identical to the tables in
# data-raw/prepare_colorRamps.R (QGIS / gdaldem colour files). Colours between
# the anchors are interpolated linearly. The anchors are spaced non-linearly
# on purpose: most land lies below 2000 m and the interesting ocean structure
# (shelves, slopes) lies above -2000 m, so those ranges get more colour steps.

islemap_palettes <- list(
  topography = data.frame(
    value = c(-1500, -1, 0, 200, 500, 1000,
              2000, 3000, 4000, 5000, 6000, 9000),
    color = c("#2F5D50", "#4A7C59", "#6FA86A", "#A7C97D", "#E3DB9A", "#D9B77A",
              "#B88A5A", "#9C6B4A", "#8C7B74", "#BDB6B2", "#F2F2F2", "#FFFFFF")
  ),
  bathymetry = data.frame(
    value = c(-11000, -8000, -6000, -4000, -2000,
              -1000, -200, -50, 0),
    color = c("#08132E", "#0E2756", "#163F78", "#1F5F9E", "#3A86C2",
              "#5BAAD8", "#8FCFEA", "#B5E3F4", "#D6F1FA")
  ),
  ice = data.frame(
    value = c(0, 500, 1500, 3000, 5000),
    color = c("#C9D7E3", "#DCE6EE", "#EBF1F6", "#F7FAFC", "#FFFFFF")
  )
)

# Combined ramp for a single elevation raster covering land and sea:
# bathymetry up to 0 m, topography from 1 m (hard step at the coast).
islemap_palettes$topobathy <- rbind(
  islemap_palettes$bathymetry,
  transform(
    islemap_palettes$topography[islemap_palettes$topography$value >= 0, ],
    value = pmax(value, 1)
  )
)
rownames(islemap_palettes$topobathy) <- NULL

#' Standard colour ramps of islemapR
#'
#' Returns the anchor values and colours of the standard colour ramps used by
#' [scale_fill_topography()] and its relatives. Colours between the anchors
#' are interpolated linearly.
#'
#' * `"topography"`: land, -1500 m (Caspian / Baikal basins) to 9000 m.
#'   Below sea level dark green; lowland green, yellow, tan, brown, grey,
#'   white (high mountains).
#' * `"bathymetry"`: ocean, -11000 m to 0 m. Light blue on the shelf, deep
#'   navy in the trenches.
#' * `"ice"`: ice surface elevation, 0 m to 5000 m. Pale blue-grey at the
#'   coast, white on the high plateaus.
#' * `"topobathy"`: bathymetry up to 0 m and topography from 1 m, for a
#'   single elevation raster covering land and sea.
#'
#' @param name Name of the ramp, one of `"topography"`, `"bathymetry"`,
#'   `"ice"`, `"topobathy"`.
#' @param n If `NULL`, the anchor table is returned. If a number, `n` colours
#'   evenly spaced in metres along the ramp are returned.
#'
#' @return A data frame with columns `value` (m) and `color`, or a character
#'   vector of `n` colours.
#' @seealso [scale_fill_topography()]
#' @export
#' @examples
#' islemap_palette("bathymetry")
#' islemap_palette("topography", n = 10)
islemap_palette <- function(name = c("topography", "bathymetry", "ice", "topobathy"),
                            n = NULL) {
  name <- match.arg(name)
  pal <- islemap_palettes[[name]]
  if (is.null(n)) {
    return(pal)
  }
  if (length(n) != 1L || !is.numeric(n) || n < 1) {
    stop("`n` must be a single positive number.", call. = FALSE)
  }
  ramp_colors(seq(min(pal$value), max(pal$value), length.out = n), pal)
}

# Interpolated colours for values along a ramp table (linear in RGB).
ramp_colors <- function(x, pal) {
  rgb_anchor <- t(grDevices::col2rgb(pal$color))
  ch <- vapply(
    1:3,
    function(i) stats::approx(pal$value, rgb_anchor[, i], xout = x, rule = 2)$y,
    numeric(length(x))
  )
  ch <- matrix(ch, ncol = 3)
  grDevices::rgb(ch[, 1], ch[, 2], ch[, 3], maxColorValue = 255)
}
