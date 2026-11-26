# islemapR

`islemapR` is an R package for attractive maps for island biogeography and
oceanography.

## Current status

The first milestone provides:

* `coord_spilhaus()` for using the projection with `ggplot2::geom_sf()`.
* `spilhaus_grid()` for creating a regular grid of points in the square.
* `spilhaus_project()` for projecting rasters (e.g. longitude/latitude) to
  the Spilhaus square; a shortcut for `terra::project()` with a matching
  template raster.
* `geom_spilhaus()` for adding `sf`, `SpatVector` and `SpatRaster` data in one
  step (adds `coord_spilhaus()` automatically).
* `st_spilhaus()` for transforming point data to `ESRI:54099`.
* `spilhaus_frame()` for extending a map beyond the Spilhaus square, so the
  coasts continue around it; optionally only a ring of coastal land
  (`ring`) and land fading towards the edges (`fade`). Add it after the map
  layers; layers added after it stay unchanged on top.
  `spilhaus_extend()` extends data without plotting it.
* Standard colour scales `scale_fill_topography()`, `scale_fill_bathymetry()`,
  `scale_fill_ice()`, `scale_fill_topobathy()` (plus `scale_colour_*()` /
  `scale_color_*()`), colour tables via `islemap_palette()`.
* Datasets `world_regions`, `world_land`, `world_ocean`, `world_borders`:
  continents and oceans in `ESRI:54099`; `world_labels`: label points for them.

The package requires PROJ 9.6.2 or newer. With an older PROJ the package still
loads, but shows a startup message and the projection functions stop with an
update hint. `coord_spilhaus()` always uses `ESRI:54099`
(`WGS 1984 Spilhaus Ocean Map in Square`) and otherwise takes the same
arguments as `ggplot2::coord_sf()`. sf layers keep their source CRS; non-sf
layers and `xlim`/`ylim` are in Spilhaus metres (`default_crs = NULL`), use
`default_crs = sf::st_crs(4326)` for longitude/latitude data.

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

All distances in the package (`res`, `ring`, `fade`, `resolution`, limits)
are given in metres.

```r
ggplot() +
  geom_spilhaus(aes(fill = type), data = world_regions, colour = NA) +
  geom_text(aes(x, y, label = label), data = world_labels, size = 2.5) +
  scale_fill_manual(values = c(land = "grey85", ocean = "#D6F1FA"))
```

```r
ggplot() +
  geom_spilhaus(data = bathymetry) +
  scale_fill_bathymetry() +
  geom_spilhaus(data = world_land, fill = "grey80", colour = NA) +
  spilhaus_frame(width = 0.08, ring = 1200000, fade = c(300000, 900000)) +
  geom_spilhaus(data = sites, colour = "firebrick")   # on top, unchanged
```

## Installation

```r
remotes::install_local()
```

## Example

```r
library(ggplot2)
library(islemapR)

ggplot(world) +
  geom_sf() +
  coord_spilhaus()
```

