test_that("coord_spilhaus creates a ggplot2 sf coordinate", {
  coord <- coord_spilhaus()
  expect_s3_class(coord, "CoordSf")
  expect_s3_class(coord, "Coord")
  expect_identical(coord$crs$input, "ESRI:54099")
})

test_that("Spilhaus grid creates a square", {
  grid <- spilhaus_grid(resolution = 3, extent = 1000)
  expect_equal(nrow(grid), 9)
  expect_named(grid, c("x", "y"))
})

test_that("Spilhaus grid validates inputs", {
  expect_error(spilhaus_grid(resolution = 1), "at least 2")
  expect_error(spilhaus_grid(extent = 0), "positive finite")
})

test_that("spilhaus_raster returns a global map", {
  skip_if_not_installed("terra")
  source <- terra::rast(
    nrows = 8, ncols = 16, xmin = -180, xmax = 180,
    ymin = -90, ymax = 90, crs = "EPSG:4326"
  )
  terra::values(source) <- seq_len(terra::ncell(source))
  result <- spilhaus_raster(source, resolution = 8)
  expect_named(result, c("x", "y", "lyr.1"))
  expect_gt(nrow(result), 0)
  expect_gt(sum(is.finite(result$lyr.1)), 0.5 * nrow(result))
})
