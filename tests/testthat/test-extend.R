h <- 16692000

test_that("spilhaus_extend glues the edges with rotated copies", {
  # a point just above the bottom edge reappears left of the left edge
  pt <- sf::st_sf(id = 1, geometry = sf::st_sfc(sf::st_point(c(3e6, -h + 1e5)),
                                                crs = sf::st_crs(world_land)))
  out <- spilhaus_extend(pt, width = 0.05)
  xy <- sf::st_coordinates(out)
  expect_equal(nrow(out), 2)
  expect_equal(unname(xy[2, ]), c(-h - 1e5, 3e6), tolerance = 1)
  # a point just left of the right edge reappears above the top edge
  pt2 <- pt
  sf::st_geometry(pt2) <- sf::st_sfc(sf::st_point(c(h - 1e5, 2e6)), crs = sf::st_crs(pt))
  xy2 <- sf::st_coordinates(spilhaus_extend(pt2, width = 0.05))
  expect_equal(unname(xy2[2, ]), c(2e6, h + 1e5), tolerance = 1)
})

test_that("extended land matches the original land along the edges", {
  land <- spilhaus_extend(world_land, width = 0.05)
  expect_equal(nrow(land), 1)
  bb <- sf::st_bbox(land)
  expect_gt(bb[["xmax"]], h)
  expect_lt(bb[["xmin"]], -h)
  # land just inside and just outside the left edge agrees on most points
  y <- seq(-h + 5e5, h - 5e5, length.out = 200)
  pts <- function(x) sf::st_sfc(lapply(y, function(v) sf::st_point(c(x, v))),
                                crs = sf::st_crs(land))
  inside <- lengths(sf::st_intersects(pts(-h + 2e4), land)) > 0
  outside <- lengths(sf::st_intersects(pts(-h - 2e4), land)) > 0
  expect_gt(mean(inside == outside), 0.95)
})

test_that("spilhaus_extend works for rasters and keeps the original", {
  r <- terra::rast(terra::ext(-16700000, 16700000, -16700000, 16700000),
                   nrows = 167, ncols = 167, crs = sf::st_crs(world_land)$wkt)
  terra::values(r) <- seq_len(terra::ncell(r))
  out <- spilhaus_extend(r, width = 0.05)
  expect_gt(terra::xmax(out), terra::xmax(r))
  inner <- terra::crop(out, r)
  expect_equal(terra::values(inner), terra::values(r))
  # left band takes its values from the bottom band
  v_left <- terra::extract(out, cbind(-h - 3e5, 4e6))[[1]]
  v_bottom <- terra::extract(r, cbind(4e6, -h + 3e5))[[1]]
  expect_equal(v_left, v_bottom)
})

test_that("spilhaus_extend validates its input", {
  expect_error(spilhaus_extend(world_land, width = 0), "between 0 and 0.5")
  expect_error(spilhaus_extend(data.frame(x = 1)), "must be an sf")
})

test_that("spilhaus_ring keeps the ocean and coastal land only", {
  area <- spilhaus_ring_area(distance = 500000, keep = NULL, resolution = 50000)
  inside <- function(name) {
    r <- world_labels[world_labels$region == name, ]
    p <- sf::st_sfc(sf::st_point(c(r$x, r$y)), crs = sf::st_crs(area))
    lengths(sf::st_intersects(p, area)) > 0
  }
  expect_true(inside("Indian Ocean"))
  expect_false(inside("Asia"))
  area_keep <- spilhaus_ring_area(distance = 500000, keep = "Asia", resolution = 50000)
  r <- world_labels[world_labels$region == "Asia", ]
  p <- sf::st_sfc(sf::st_point(c(r$x, r$y)), crs = sf::st_crs(area_keep))
  expect_true(lengths(sf::st_intersects(p, area_keep)) > 0)
  expect_error(spilhaus_ring_area(keep = "Atlantis"), "Unknown region")
})

test_that("spilhaus_ring masks rasters", {
  r <- terra::rast(terra::ext(-h, h, -h, h), nrows = 100, ncols = 100,
                   crs = sf::st_crs(world_land)$wkt)
  terra::values(r) <- 1
  out <- spilhaus_ring(r, distance = 300000, extend = 0, keep = NULL, resolution = 100000)
  n_na <- terra::global(is.na(out), "sum")[1, 1]
  expect_gt(n_na, 0)
  expect_lt(n_na, terra::ncell(r))
})

test_that("extended rasters have no empty row or column along the edges", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  h <- spilhaus_half_side
  # 1391 cells aggregated by 2: the raster reaches 24 km beyond the square
  # on two sides
  r <- terra::aggregate(world_elevation(), 2, na.rm = TRUE)
  e <- spilhaus_extend(r, 0.05)
  xy <- terra::xyFromCell(e, seq_len(terra::ncell(e)))
  v <- terra::values(e)[, 1]
  step <- 1.01 * terra::res(e)[1]  # first cell centre outside the square
  first_band <- list(
    left   = xy[, 1] < -h & xy[, 1] > -h - step,
    right  = xy[, 1] > h & xy[, 1] < h + step,
    bottom = xy[, 2] < -h & xy[, 2] > -h - step,
    top    = xy[, 2] > h & xy[, 2] < h + step
  )
  for (side in names(first_band)) {
    along <- if (side %in% c("left", "right")) xy[, 2] else xy[, 1]
    sel <- first_band[[side]] & abs(along) < 0.8 * h
    expect_true(any(sel), label = side)
    expect_equal(sum(is.na(v[sel])), 0, label = side)
  }
})

test_that("the world ocean does not depend on the resolution", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  seas <- st_spilhaus(sf::st_as_sf(
    data.frame(name = c("Mediterranean", "Black Sea", "Baltic", "Caspian"),
               lon = c(18, 34, 20, 50), lat = c(35, 43, 58, 42)),
    coords = c("lon", "lat"), crs = 4326
  ))
  xy <- sf::st_coordinates(seas)
  for (res in c(30000, 60000, 90000)) {
    od <- ocean_distance(0.05, res)
    d <- terra::extract(od$dist, xy)[, 1]
    expect_equal(d[1:3], c(0, 0, 0), info = res)  # part of the world ocean
    expect_gt(d[4], 0)                            # Caspian Sea is not
  }
})

test_that("band_widths and band_extent describe the bands", {
  w <- band_widths(0.1, c("left", "top"))
  expect_equal(unname(w), c(0.1, 0, 0, 0.1))
  expect_equal(names(w), c("left", "right", "bottom", "top"))
  expect_identical(band_widths(w), w)
  h <- spilhaus_half_side
  expect_equal(unname(band_extent(w)), c(-1.2 * h, h, -h, 1.2 * h))
  expect_named(spilhaus_bands(w), c("left", "top"))
})
