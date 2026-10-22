# islemapR

`islemapR` is an R package for attractive maps for island biogeography and
oceanography.

## Current status

The first milestone provides:

* `spilhaus_crs()` for constructing a Spilhaus CRS through `sf` and PROJ.
* `is_spilhaus_available()` for checking the linked PROJ version.
* `coord_spilhaus()` for using the projection with `ggplot2::geom_sf()`.

The Spilhaus projection requires PROJ 9.6.2 or newer. Spatial layers should
keep their source CRS and be supplied as `sf` objects; `coord_spilhaus()`
delegates reprojection to `sf`/PROJ so geometry edges are transformed rather
than approximated by straight lines in the target coordinate system.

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
