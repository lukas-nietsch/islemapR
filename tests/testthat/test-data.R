test_that("world_regions is a complete sf dataset", {
  expect_s3_class(world_regions, "sf")
  expect_equal(nrow(world_regions), 18)
  expect_true(all(c("id", "region", "type") %in% names(world_regions)))
  expect_setequal(unique(world_regions$type), c("land", "ocean"))
  expect_true(all(sf::st_geometry_type(world_regions) == "MULTIPOLYGON"))
  expect_true(all(sf::st_is_valid(world_regions)))
})

test_that("world_regions classifies land and ocean", {
  type <- setNames(world_regions$type, world_regions$region)
  expect_identical(unname(type[c("Africa", "Oceania", "Antarctica")]), rep("land", 3))
  expect_identical(unname(type[c("Indian Ocean", "Baltic Sea", "Mediterranean Region")]),
                   rep("ocean", 3))
})

test_that("world_land and world_ocean are the dissolved regions", {
  for (d in list(world_land, world_ocean)) {
    expect_s3_class(d, "sf")
    expect_equal(nrow(d), 1)
    expect_true(sf::st_is_valid(d))
  }
  area <- function(x) sum(as.numeric(sf::st_area(x)))
  expect_equal(area(world_land), area(world_regions[world_regions$type == "land", ]),
               tolerance = 1e-6)
  expect_equal(area(world_ocean), area(world_regions[world_regions$type == "ocean", ]),
               tolerance = 1e-6)
})

test_that("world_borders has one line feature per border type", {
  expect_s3_class(world_borders, "sf")
  expect_identical(sort(world_borders$type), c("coast", "land", "ocean"))
  expect_true(all(sf::st_geometry_type(world_borders) == "MULTILINESTRING"))
  expect_true(all(as.numeric(sf::st_length(world_borders)) > 0))
})

test_that("world_borders separates the right regions", {
  b <- function(t) sf::st_geometry(world_borders[world_borders$type == t, ])
  r <- function(n) sf::st_geometry(world_regions[world_regions$region == n, ])
  touches <- function(line, poly) {
    sum(as.numeric(sf::st_length(sf::st_intersection(line, poly)))) > 0
  }
  # land borders: between Europe and Asia, not in the ocean
  expect_true(touches(b("land"), r("Europe")))
  expect_true(touches(b("land"), r("Asia")))
  expect_false(touches(b("land"), sf::st_buffer(r("Indian Ocean"), -1000)))
  # ocean borders: between oceans, not on land
  expect_true(touches(b("ocean"), r("Southern Ocean")))
  expect_false(touches(b("ocean"), sf::st_buffer(r("Africa"), -1000)))
  # coast: outline of the land; coastlines may end at the edge of the
  # Spilhaus square, but never run along it
  expect_true(touches(b("coast"), r("Africa")))
  edge <- sf::st_buffer(sf::st_boundary(sf::st_as_sfc(sf::st_bbox(world_regions))), 1)
  on_edge <- sum(as.numeric(sf::st_length(sf::st_intersection(b("coast"), edge))))
  expect_lt(on_edge, 1000)
})

test_that("world_labels has one label per region", {
  expect_s3_class(world_labels, "sf")
  expect_true(all(c("label", "region", "type", "rank", "x", "y") %in% names(world_labels)))
  expect_setequal(world_labels$region, world_regions$region)
  expect_true(all(sf::st_geometry_type(world_labels) == "POINT"))
  expect_true(all(world_labels$rank %in% 1:2))
  xy <- sf::st_coordinates(world_labels)
  expect_equal(unname(xy[, "X"]), world_labels$x)
  expect_equal(unname(xy[, "Y"]), world_labels$y)
})

test_that("each label point lies inside its region", {
  for (i in seq_len(nrow(world_labels))) {
    r <- world_regions[world_regions$region == world_labels$region[i], ]
    expect_true(lengths(sf::st_intersects(world_labels[i, ], r)) > 0,
                label = world_labels$region[i])
  }
})

test_that("neighbouring labels are far enough apart", {
  d <- as.matrix(stats::dist(sf::st_coordinates(world_labels)))
  diag(d) <- Inf
  pair <- function(a, b) d[world_labels$region == a, world_labels$region == b]
  expect_gt(pair("Baltic Sea", "Europe"), 1.5e6)
  expect_gt(pair("Southern Ocean", "Antarctica"), 2e6)
  expect_gt(min(d), 1e6)
})

test_that("world_regions reach the border of the square", {
  h <- spilhaus_half_side
  xy <- sf::st_coordinates(world_regions)[, 1:2]
  expect_equal(max(abs(xy)), h)
  # only the undefined corners of the square stay empty
  square <- sf::st_as_sfc(sf::st_bbox(c(xmin = -h, ymin = -h, xmax = h, ymax = h)))
  sf::st_crs(square) <- sf::st_crs(world_regions)
  empty <- sf::st_cast(sf::st_difference(square, sf::st_union(world_regions)), "POLYGON")
  centre <- sf::st_coordinates(sf::st_centroid(empty))
  expect_true(all(abs(centre) > 0.9 * h))
})
