# Standard colour ramps --------------------------------------------------------
#
# Anchor values (m) and colours. Colours between the anchors are interpolated
# linearly. The anchors are spaced non-linearly on purpose: most land lies
# below 2000 m and the interesting ocean structure (shelves, slopes) lies above
# -2000 m, so those ranges get more colour steps.
#
# Every ramp comes in three styles:
# * "light":  low contrast, the colours of the Wikipedia convention for
#             topographic maps (Wikipedia contributors, n.d., see
#             inst/REFERENCES).
# * "medium": the light colours on land and in shallow water, darker blues in
#             the deep ocean and trenches, white only above about 7000 m.
# * "strong": rich, high contrast colours (the ramps of islemapR <= 1.07).

ramp_table <- function(value, colour) data.frame(value = value, colour = colour)

islemap_palettes <- list(
  light = list(
    topography = ramp_table(
      c(-1500, -1, 0, 50, 100, 200, 300, 400, 500, 600, 700, 800,
        1000, 1200, 1500, 2000, 2500, 3000, 4000, 5000, 6000, 9000),
      c("#A7DFD2", "#A7DFD2", "#ACD0A5", "#94BF8B", "#A8C68F", "#BDCC96",
        "#D1D7AB", "#E1E4B5", "#EFEBC0", "#E8E1B6", "#DED6A3", "#D3CA9D",
        "#CAB982", "#C3A76B", "#B9985A", "#AA8753", "#AC9A7C", "#BAAE9A",
        "#CAC3B8", "#E0DED8", "#F5F4F2", "#F5F4F2")
    ),
    bathymetry = ramp_table(
      c(-11000, -6000, -5000, -4000, -3000, -2000, -1000, -500, -200, -50, 0),
      c("#71ABD8", "#71ABD8", "#79B2DE", "#84B9E3", "#8DC1EA", "#96C9F0",
        "#A1D2F7", "#ACDBFB", "#B9E3FF", "#C6ECFF", "#D8F2FE")
    ),
    ice = ramp_table(
      c(0, 500, 1500, 3000, 5000),
      c("#E6EDF2", "#EDF2F6", "#F3F6F9", "#F9FBFC", "#FFFFFF")
    )
  ),
  medium = list(
    topography = ramp_table(
      c(-1500, -1, 0, 50, 100, 200, 300, 400, 500, 600, 700, 800,
        1000, 1200, 1500, 2000, 2500, 3500, 5000, 6000, 7000, 9000),
      c("#A7DFD2", "#A7DFD2", "#ACD0A5", "#94BF8B", "#A8C68F", "#BDCC96",
        "#D1D7AB", "#E1E4B5", "#EFEBC0", "#E8E1B6", "#DED6A3", "#D3CA9D",
        "#CAB982", "#C3A76B", "#B9985A", "#AA8753", "#AC9A7C", "#BAAE9A",
        "#CAC3B8", "#E0DED8", "#F5F4F2", "#F5F4F2")
    ),
    bathymetry = ramp_table(
      c(-11000, -8000, -6000, -5000, -4000, -3000, -2000, -1000, -500, -200,
        -50, 0),
      c("#163462", "#265084", "#3E73AA", "#5891C4", "#71ABD8", "#84B9E3",
        "#96C9F0", "#A1D2F7", "#ACDBFB", "#B9E3FF", "#C6ECFF", "#D8F2FE")
    ),
    ice = ramp_table(
      c(0, 500, 1500, 3000, 5000),
      c("#D6E1EA", "#E3EBF1", "#EEF3F7", "#F8FAFC", "#FFFFFF")
    )
  ),
  strong = list(
    topography = ramp_table(
      c(-1500, -1, 0, 200, 500, 1000, 2000, 3000, 4000, 5000, 6000, 9000),
      c("#2F5D50", "#4A7C59", "#6FA86A", "#A7C97D", "#E3DB9A", "#D9B77A",
        "#B88A5A", "#9C6B4A", "#8C7B74", "#BDB6B2", "#F2F2F2", "#FFFFFF")
    ),
    bathymetry = ramp_table(
      c(-11000, -8000, -6000, -4000, -2000, -1000, -200, -50, 0),
      c("#08132E", "#0E2756", "#163F78", "#1F5F9E", "#3A86C2",
        "#5BAAD8", "#8FCFEA", "#B5E3F4", "#D6F1FA")
    ),
    ice = ramp_table(
      c(0, 500, 1500, 3000, 5000),
      c("#C9D7E3", "#DCE6EE", "#EBF1F6", "#F7FAFC", "#FFFFFF")
    )
  )
)

# Combined ramp for a single elevation raster covering land and sea:
# bathymetry up to 0 m, topography from 1 m (hard step at the coast).
for (style in names(islemap_palettes)) {
  p <- islemap_palettes[[style]]
  land <- p$topography[p$topography$value >= 0, ]
  land$value <- pmax(land$value, 1)
  p$topobathy <- rbind(p$bathymetry, land)
  rownames(p$topobathy) <- NULL
  islemap_palettes[[style]] <- p
}
rm(style, p, land)

islemap_styles <- c("medium", "light", "strong")

# Anchor table of a standard ramp in a style, with argument checks.
get_palette <- function(name, style) {
  ramps <- names(islemap_palettes$medium)
  if (!is.character(name) || length(name) != 1L || !name %in% ramps) {
    stop("`palette` must be one of \"topography\", \"bathymetry\", ",
         "\"topobathy\" or \"ice\".", call. = FALSE)
  }
  if (!is.character(style) || length(style) != 1L ||
      !style %in% islemap_styles) {
    stop("`style` must be one of \"medium\", \"light\" or \"strong\".",
         call. = FALSE)
  }
  islemap_palettes[[style]][[name]]
}

#' Standard colour ramps of islemapR
#'
#' Returns the anchor values and colours of the standard colour ramps used by
#' [scale_fill_islemap()] and [scale_colour_islemap()]. Colours between the
#' anchors are interpolated in the same way as in the map. The table can be
#' edited and passed to the `palette` argument of the scales, e.g. to change
#' single colours.
#'
#' * `"topography"`: land, -1500 m (Caspian / Baikal basins) to 9000 m.
#'   Green lowland, yellow, brown, grey and white high mountains.
#' * `"bathymetry"`: ocean, -11000 m to 0 m. Light blue on the shelf, darker
#'   blue in the deep ocean and the trenches.
#' * `"ice"`: ice surface elevation, 0 m to 5000 m. Pale blue-grey at the
#'   coast, white on the high plateaus.
#' * `"topobathy"`: bathymetry up to 0 m and topography from 1 m, for a
#'   single elevation raster covering land and sea.
#'
#' Every ramp comes in three styles:
#' * `"medium"` (default): light colours on land and in shallow water, darker
#'   blues in the deep ocean and the trenches; snow-white only above about
#'   7000 m. A good choice for most maps, also with points or lines on top.
#' * `"light"`: pale colours with low contrast, following the Wikipedia
#'   convention for topographic maps. Best when other data drawn on top of
#'   the map should stand out.
#' * `"strong"`: rich colours with high contrast, e.g. when the elevation
#'   itself is the topic of the map. These were the ramps of islemapR up to
#'   version 1.07.
#'
#' @param palette Name of the ramp: `"topography"`, `"bathymetry"`,
#'   `"topobathy"` or `"ice"`.
#' @param n If `NULL`, the anchor table is returned. If a number, `n` values
#'   evenly spaced in metres along the ramp are returned, with their
#'   interpolated colours.
#' @param style Colour style: `"medium"` (default), `"light"` or `"strong"`.
#'
#' @return A data frame with columns `value` (m) and `colour` (hex code):
#'   the anchors of the ramp, or `n` evenly spaced values if `n` is given.
#'   Use `$colour` to get only the colours.
#' @seealso [scale_fill_islemap()]
#' @export
#' @examples
#' islemap_palette("bathymetry")
#' islemap_palette("topography", n = 10)
#' islemap_palette("topography", style = "light")
#'
#' # edit a ramp and use it in a scale
#' pal <- islemap_palette("topography")
#' pal$colour[pal$value >= 7000] <- "#FFFFFF"   # pure white high mountains
#' scale_fill_islemap(pal)
#'
#' # compare the three styles of a ramp
#' for (s in c("light", "medium", "strong")) {
#'   cols <- islemap_palette("topobathy", n = 50, style = s)$colour
#'   barplot(rep(1, 50), col = cols, border = NA, space = 0, axes = FALSE,
#'           main = s)
#' }
islemap_palette <- function(palette, n = NULL, style = "medium") {
  if (missing(palette)) {
    stop("Choose a `palette`: \"topography\", \"bathymetry\", ",
         "\"topobathy\" or \"ice\".", call. = FALSE)
  }
  pal <- get_palette(palette, style)
  if (is.null(n)) {
    return(pal)
  }
  if (length(n) != 1L || !is.numeric(n) || !is.finite(n) || n < 1) {
    stop("`n` must be a single positive number.", call. = FALSE)
  }
  value <- seq(min(pal$value), max(pal$value), length.out = n)
  data.frame(value = value, colour = ramp_colours(value, pal))
}

# Interpolated colours for values along a ramp table, computed like the
# scales do (scales::pal_gradient_n(), in the Lab colour space), so the
# colours match the map exactly.
ramp_colours <- function(x, pal) {
  ramp <- range(pal$value)
  colours <- scales::pal_gradient_n(pal$colour,
                                    scales::rescale(pal$value, from = ramp))
  toupper(colours(scales::rescale(pmin(pmax(x, ramp[1]), ramp[2]), from = ramp)))
}
