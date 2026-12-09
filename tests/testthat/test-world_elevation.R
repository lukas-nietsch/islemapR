test_that("world_elevation returns the standard layers on the Spilhaus grid", {
  h <- spilhaus_half_side
  for (l in c("topobathy", "bathymetry", "topography", "ice_thickness",
              "ice_surface")) {
    r <- world_elevation(l)
    expect_s4_class(r, "SpatRaster")
    expect_equal(terra::nlyr(r), 1)
    expect_equal(names(r), l)
    expect_equal(dim(r)[1:2], c(1391, 1391))
    expect_equal(unname(as.vector(terra::ext(r))), c(-h, h, -h, h))
  }
  expect_error(world_elevation("depth"), "should be one of")
})

test_that("world_elevation splits land and sea without gaps", {
  topobathy <- terra::values(world_elevation("topobathy"))[, 1]
  bathy <- terra::values(world_elevation("bathymetry"))[, 1]
  topo <- terra::values(world_elevation("topography"))[, 1]
  # every cell is either sea or land
  expect_true(all(is.na(bathy) | is.na(topo)))
  expect_equal(!is.na(topobathy), !is.na(bathy) | !is.na(topo))
  expect_lte(max(bathy, na.rm = TRUE), 0)
  expect_gt(max(topo, na.rm = TRUE), 5000)
  expect_lt(min(bathy, na.rm = TRUE), -9000)
  # matches world_land / world_ocean: every cell centre in them has a value
  # (centres on the coastline count as land)
  r <- world_elevation("bathymetry")
  ocean <- terra::values(terra::rasterize(terra::vect(world_ocean), r))[, 1]
  land <- terra::values(terra::rasterize(terra::vect(world_land), r))[, 1]
  expect_equal(sum(!is.na(ocean) & is.na(land) & is.na(bathy)), 0)
  expect_equal(sum(!is.na(land) & is.na(topo)), 0)
})

test_that("world_elevation ice layers cover the ice sheets", {
  thick <- world_elevation("ice_thickness")
  surf <- world_elevation("ice_surface")
  expect_equal(!is.na(terra::values(thick)[, 1]), !is.na(terra::values(surf)[, 1]))
  expect_gt(terra::global(thick, "max", na.rm = TRUE)[[1]], 3000)
  expect_gte(terra::global(surf, "min", na.rm = TRUE)[[1]], 0)
})
