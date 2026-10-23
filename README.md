# islemapR

`islemapR` is an R package for attractive maps for island biogeography and
oceanography.

## Current status

The first milestone provides:

* `coord_spilhaus()` for using the projection with `ggplot2::geom_sf()`.
* `spilhaus_grid()` for creating a square output grid.
* `spilhaus_raster()` for efficient square-grid reprojection of raster data.

The package requires PROJ 9.6.2 or newer and stops with an update message when
loaded against an older PROJ. `coord_spilhaus()` always uses `ESRI:54099`
(`WGS 1984 Spilhaus Ocean Map in Square`). Spatial layers should keep their
source CRS and be supplied as `sf` objects.

For large raster layers, use the grid workflow instead of transforming polygon
vertices:

```r
sampled <- spilhaus_raster(bathymetry, resolution = 1000)
ggplot(sampled, aes(x, y, fill = bathymetry)) + geom_tile()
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

## Roadmap

Planned work includes ready-to-use land, boundary, bathymetry, and topography
layers; documented colour scales; an island database with relief attributes;
additional ocean-centred projections; and optional `rayshader` workflows.
