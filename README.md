# islemapR <img src="man/figures/logo.png" align="right" height="139" alt="islemapR logo" />

`islemapR` is an R package for attractive maps for island biogeography and
oceanography. It is built around the Spilhaus projection (`ESRI:54099`,
"WGS 1984 Spilhaus Ocean Map in Square"), which shows the world ocean as one
connected body of water, and works with `ggplot2`, `sf` and `terra`.

## Installation

The package requires **PROJ 9.6.2 or newer** (the first PROJ version with the
Spilhaus projection). With an older PROJ the package still loads, but shows a
startup message and the projection functions stop with an update hint. Check
your version with `sf::sf_extSoftVersion()["PROJ"]`.

```r
# from GitHub
remotes::install_github("lukas-nietsch/islemapR")

# or from a local copy of the package folder
remotes::install_local("path/to/islemapR")
```

## Functions (version 1.09)

**Maps**

* `geom_spilhaus()` adds `sf`, `SpatVector` and `SpatRaster` data in one
  step and adds `coord_spilhaus()` automatically. Points are transformed with
  `st_spilhaus()`, rasters in other CRS are projected with
  `spilhaus_project()`.
* `coord_spilhaus()` is the coordinate system for the projection, e.g. for
  `ggplot2::geom_sf()` or to zoom in with `xlim`/`ylim`. It always uses
  `ESRI:54099` and otherwise takes the same arguments as
  `ggplot2::coord_sf()`. sf layers keep their source CRS; non-sf layers and
  `xlim`/`ylim` are in Spilhaus metres. Use
  `default_crs = sf::st_crs(4326)` for longitude/latitude data, e.g. in
  `geom_point()`.
* `spilhaus_frame()` extends a map beyond the Spilhaus square, so the coasts
  continue around it, on all four sides or only on some of them, with the
  same or different widths (`sides = c("left", "bottom")` or
  `sides = c(left = 0.08, bottom = 0.05)`).
  Optionally it keeps only a ring of coastal land (`ring`) and fades the
  land towards the edges (`fade`). The graticule continues into the band
  (`graticule_extend = TRUE`); `graticule = FALSE` removes it. Add it after
  the map layers; layers added after it stay unchanged on top.

**Data**

* `st_spilhaus()` transforms point data to `ESRI:54099`.
* `spilhaus_project()` projects rasters (e.g. longitude/latitude) to the
  Spilhaus square, a shortcut for `terra::project()` with a matching template
  raster.
* `spilhaus_extend()` extends data beyond the square (all sides or only
  some, with the same or different widths, `sides`), like
  `spilhaus_frame()`, but without plotting it.
* `spilhaus_grid()` creates a regular grid of cells in the square, as points
  (cell centres, e.g. for sampling), lines (cell borders) or a raster
  (e.g. as template), with the cell size `res` in metres.

**Colours**

* `scale_fill_islemap()` (rasters, polygon fill) and `scale_colour_islemap()`
  / `scale_color_islemap()` (points, lines) are colour scales for elevation
  and depth in metres, with `palette = "topography"`, `"bathymetry"`,
  `"topobathy"`, `"ice"` or your own colour table. Each ramp comes in three
  styles: `style = "medium"` (default), `"light"` (pale, low contrast) and
  `"strong"` (rich colours, high contrast). `classes` groups the values into
  colour classes, `stretch = TRUE` spreads the whole ramp over the data range.
* `islemap_palette()` returns the colour tables of the ramps, e.g. to edit
  them and pass them to `palette`.

**Data sets**

* `world_regions`, `world_land`, `world_ocean`, `world_borders`: continents
  and oceans in `ESRI:54099` (based on Mataveli, 2024, see
  `inst/REFERENCES`).
* `world_labels`: label points for the regions.
* `world_elevation()` returns the standard elevation raster (24 km cells,
  based on ETOPO 2022): `"topobathy"`, `"bathymetry"`, `"topography"`,
  `"ice_thickness"` or `"ice_surface"`, matching the colour scales and
  `world_land` / `world_ocean`.

All distances in the package are given in **metres**, e.g. `res` in
`spilhaus_project()` and `spilhaus_grid()`, and `ring`, `fade` and
`res` in `spilhaus_frame()`. Only the widths of the band around the
square (`width`, `sides`) and `edge` are fractions of the side length of the
square (e.g. `0.08` = 8 %).

## Examples

A world map with labelled continents and oceans:

```r
library(ggplot2)
library(islemapR)

ggplot() +
  geom_spilhaus(aes(fill = type), data = world_regions, colour = NA) +
  geom_text(aes(x, y, label = label), data = world_labels, size = 2.5) +
  scale_fill_manual(values = c(land = "grey85", ocean = "#D6F1FA")) +
  theme_void()
```

Points in longitude/latitude are transformed automatically:

```r
sites <- sf::st_as_sf(
  data.frame(name = c("Azores", "Galapagos", "Hawaii", "Mauritius"),
             lon  = c(-28.0, -90.5, -155.5, 57.6),
             lat  = c(38.5, -0.6, 19.6, -20.3)),
  coords = c("lon", "lat"), crs = 4326
)

ggplot() +
  geom_spilhaus(data = world_land, fill = "grey80", colour = NA) +
  geom_spilhaus(aes(colour = name), data = sites)
```

Rasters in other CRS are projected automatically by `geom_spilhaus()`. To
keep the projected raster, e.g. for saving or analysis, use
`spilhaus_project()` (cell size in metres):

```r
r <- terra::init(terra::rast(ncols = 360, nrows = 180), "y")  # latitude
r_spilhaus <- spilhaus_project(r, res = 100000)               # 100 km cells

ggplot() +
  geom_spilhaus(data = r_spilhaus) +
  scale_fill_viridis_c(name = "Latitude")
```

An ocean-centred map with a frame of surrounding coasts, a ring of coastal
land and a fade towards the edges, with the standard bathymetry raster:

```r
ggplot() +
  geom_spilhaus(data = world_elevation("bathymetry")) +
  scale_fill_islemap("bathymetry") +
  geom_spilhaus(data = world_land, fill = "grey80", colour = NA) +
  spilhaus_frame(width = 0.08, ring = 1200000, fade = c(300000, 900000)) +
  geom_spilhaus(data = sites, colour = "firebrick") +   # on top, unchanged
  theme_void()
```
