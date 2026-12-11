# Points in Spilhaus coordinates (centres of regions / ocean)
region_point <- function(name) {
  r <- world_labels[world_labels$region == name, ]
  cbind(r$x, r$y)
}

test_that("spilhaus_fade_mask is 0 in the ocean and 1 far inland", {
  skip_if_not_installed("terra")
  m <- spilhaus_fade_mask(keep = NULL, resolution = 50000)
  expect_s4_class(m, "SpatRaster")
  r <- terra::minmax(m)
  expect_gte(r[1], 0)
  expect_lte(r[2], 1)
  expect_equal(terra::extract(m, region_point("Indian Ocean"))[[1]], 0)
  expect_equal(terra::extract(m, region_point("Asia"))[[1]], 1)
})

test_that("kept regions are never faded", {
  skip_if_not_installed("terra")
  faded <- spilhaus_fade_mask(keep = NULL, resolution = 50000)
  kept <- spilhaus_fade_mask(keep = "Africa", resolution = 50000)
  p <- region_point("Africa")
  expect_gt(terra::extract(faded, p)[[1]], 0.5)
  expect_equal(terra::extract(kept, p)[[1]], 0)
})

test_that("edge fade covers the border of the square", {
  skip_if_not_installed("terra")
  m <- spilhaus_fade_mask(keep = NULL, edge = 0.05, resolution = 50000)
  h <- 16692000
  expect_gt(terra::extract(m, cbind(0, -h + 10000))[[1]], 0.9)
  expect_equal(terra::extract(m, region_point("Indian Ocean"))[[1]], 0)
})

test_that("spilhaus_fade_mask validates its arguments", {
  expect_error(spilhaus_fade_mask(start = 800000, end = 300000), "larger")
  expect_error(spilhaus_fade_mask(keep = "Atlantis"), "Unknown region")
  expect_error(spilhaus_fade_mask(edge = 0.6), "smaller than 0.5")
  expect_error(spilhaus_fade_mask(resolution = 0), "resolution")
})

test_that("annotation_spilhaus_fade returns a raster annotation layer", {
  skip_if_not_installed("terra")
  layer <- annotation_spilhaus_fade(resolution = 100000, colour = "grey90")
  expect_s3_class(layer, "LayerInstance")
  expect_s3_class(layer$geom, "GeomRasterAnn")
  img <- layer$geom_params$raster
  expect_s3_class(img, "raster")
  # one cell beyond the border, so the fade covers the map up to its edge
  expect_gt(layer$geom_params$xmax, 16692000)
  expect_lte(layer$geom_params$xmax, 16692000 + 100000 * 1.05)
})
