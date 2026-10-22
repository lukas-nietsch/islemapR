test_that("Spilhaus availability matches the linked PROJ version", {
  proj_version <- sf::sf_extSoftVersion()[["PROJ"]]
  expected <- utils::compareVersion(proj_version, "9.6.2") >= 0
  expect_identical(is_spilhaus_available(), expected)
})

test_that("Spilhaus CRS has the expected projection", {
  skip_if_not(is_spilhaus_available())
  crs <- spilhaus_crs()
  expect_s3_class(crs, "crs")
  expect_match(crs$wkt, "PROJ spilhaus")
})

test_that("coord_spilhaus creates a ggplot2 sf coordinate", {
  skip_if_not(is_spilhaus_available())
  coord <- coord_spilhaus()
  expect_s3_class(coord, "CoordSf")
  expect_s3_class(coord, "Coord")
})
