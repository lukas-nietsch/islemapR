#' World geographic regions in the Spilhaus projection
#'
#' Continents and oceans as polygons in the Spilhaus projection
#' (`ESRI:54099`), plus three derived layers for cartographic use:
#'
#' * `world_regions`: 18 continents and oceans with names. Land and ocean
#'   regions together cover the whole Spilhaus square. Label points for
#'   them are in [world_labels].
#' * `world_land`: all land regions dissolved into one feature. Its outline
#'   is the coastline, without the borders between continents.
#' * `world_ocean`: all ocean regions dissolved into one feature, without the
#'   borders between oceans.
#' * `world_borders`: all borders of `world_regions` as lines, one feature
#'   per type: `"coast"` (land on one side, ocean on the other), `"land"`
#'   (land on both sides, e.g. Europe / Asia along the Ural, North / South
#'   America at Panama) and `"ocean"` (ocean on both sides, e.g. Indian
#'   Ocean / Southern Ocean). The land and ocean borders are conventions,
#'   not physical boundaries, and can be drawn dashed or left out.
#'
#' The polygons were rasterised in longitude/latitude (0.01 degree),
#' resampled to a 10 km Spilhaus grid, smoothed with a 3 x 3 focal filter and
#' converted back to polygons. Coastlines are therefore generalised to about
#' 10 km. At the border of the square the polygons reach exactly to the edge,
#' so copies made by [spilhaus_extend()] and [spilhaus_frame()] join without
#' a gap. See `data-raw/world_regions.R` for the full workflow.
#'
#' @format
#' `world_regions`: an `sf` data frame with 18 rows and 4 columns:
#' \describe{
#'   \item{id}{Region id (integer).}
#'   \item{region}{Region name, e.g. `"Africa"`, `"North Atlantic Ocean"`.}
#'   \item{type}{`"land"` or `"ocean"`.}
#'   \item{geometry}{`MULTIPOLYGON` in `ESRI:54099`.}
#' }
#'
#' `world_land`, `world_ocean`: `sf` data frames with one row and the columns
#' `type` and `geometry` (`MULTIPOLYGON`).
#'
#' `world_borders`: an `sf` data frame with 3 rows and the columns `type`
#' (`"land"`, `"ocean"`, `"coast"`) and `geometry` (`MULTILINESTRING`).
#'
#' @source Mataveli, G. (2024). Worldwide Geographic Division: Continents and
#'   Oceans/Seas Shapefile. Zenodo, \doi{10.5281/zenodo.10778079},
#'   processed for islemapR.
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # land and sea, coastline solid, other borders dashed
#' ggplot() +
#'   geom_spilhaus(data = world_ocean, fill = "#D6F1FA", colour = NA) +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA) +
#'   geom_spilhaus(aes(linetype = type), data = world_borders,
#'                 colour = "grey30")
#'
#' # regions coloured by type, coastline only, with labels
#' ggplot() +
#'   geom_spilhaus(aes(fill = type), data = world_regions, colour = NA,
#'                 show.legend = FALSE) +
#'   geom_spilhaus(data = world_land, fill = NA, colour = "grey30",
#'                 linewidth = 0.1) +
#'   geom_text(aes(x, y, label = label), data = world_labels, size = 2.5) +
#'   coord_spilhaus(datum = NA, expand = FALSE) +
#'   theme_void()
#' }
#' @name world_regions
"world_regions"

#' @rdname world_regions
"world_land"

#' @rdname world_regions
"world_ocean"

#' @rdname world_regions
"world_borders"

#' Labels for the continents and oceans
#'
#' Label points for the 18 regions of [world_regions] in the Spilhaus
#' projection (`ESRI:54099`). The points were placed by hand in the visual
#' centre of each region, so that the labels of neighbouring regions (e.g.
#' Baltic Sea and Europe, Southern Ocean and Antarctica) do not overlap on
#' a full map. Each point lies inside its region.
#'
#' Use the `x`/`y` columns with `geom_text()`, `geom_label()` or
#' `ggrepel::geom_text_repel()`, or the point geometry with
#' `geom_sf_text()`. `rank` separates the main labels (oceans, continents)
#' from the smaller seas and Oceania, e.g. for a smaller font size or for
#' leaving them out on small maps. To avoid overlaps in zoomed or small
#' maps, `geom_text(check_overlap = TRUE)` drops overlapping labels and
#' `ggrepel::geom_text_repel()` moves them apart.
#'
#' @format An `sf` data frame with 18 rows and 7 columns:
#' \describe{
#'   \item{label}{Label text. Long names contain a line break (`"\\n"`).}
#'   \item{region}{Name of the region in [world_regions].}
#'   \item{type}{`"land"` or `"ocean"`.}
#'   \item{rank}{`1` for oceans and continents, `2` for seas and Oceania.}
#'   \item{x, y}{Label position in Spilhaus metres.}
#'   \item{geometry}{`POINT` in `ESRI:54099`.}
#' }
#' @source Positions: islemapR, see `data-raw/world_labels.R`.
#' @seealso [world_regions]
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' # oceans italic and blue, continents upright, seas smaller
#' ggplot() +
#'   geom_spilhaus(data = world_ocean, fill = "#D6F1FA", colour = NA) +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA) +
#'   geom_text(aes(x, y, label = label, colour = type, size = factor(rank),
#'                 fontface = ifelse(type == "ocean", "italic", "plain")),
#'             data = world_labels, lineheight = 0.85) +
#'   scale_colour_manual(values = c(land = "grey20", ocean = "#1F5F9E"),
#'                       guide = "none") +
#'   scale_size_manual(values = c(`1` = 3, `2` = 2.2), guide = "none") +
#'   coord_spilhaus(datum = NA, expand = FALSE) +
#'   theme_void()
#'
#' # only the oceans, as sf layer
#' ggplot() +
#'   geom_spilhaus(data = world_land, fill = "grey85", colour = NA) +
#'   geom_sf_text(aes(label = label),
#'                data = world_labels[world_labels$type == "ocean", ]) +
#'   coord_spilhaus(datum = NA) +
#'   theme_void()
#' }
"world_labels"
