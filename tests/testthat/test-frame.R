h <- spilhaus_half_side

make_sites <- function() {
  sf::st_as_sf(
    data.frame(lon = c(-28, -90.5), lat = c(38.5, -0.6)),
    coords = c("lon", "lat"), crs = 4326
  )
}

data_extent <- function(layer) {
  as.numeric(sf::st_bbox(layer$data))
}

test_that("spilhaus_frame validates its arguments", {
  expect_error(spilhaus_frame(width = 0.7), "between 0 and 0.5")
  expect_error(spilhaus_frame(ring = -1), "`ring`")
  # a function instead of a number gives a hint
  expect_error(spilhaus_frame(ring = mean), "not a function. Did you forget")
  expect_error(spilhaus_frame(fade = 300000), "c\\(start, end\\)")
  expect_error(spilhaus_frame(fade = c(900000, 300000)), "start < end")
  expect_error(spilhaus_frame(keep = "Atlantis"), "Unknown region")
  expect_error(spilhaus_frame(fade_colour = "notacolour"), "single colour")
  expect_error(spilhaus_frame(sides = "north"), "`sides` must be")
  expect_error(spilhaus_frame(graticule = NA), "`graticule` must be TRUE")
  expect_error(spilhaus_frame(graticule_extend = "yes"), "`graticule_extend`")
  expect_s3_class(spilhaus_frame(), "spilhaus_frame")
})

test_that("check_number describes what it got", {
  expect_error(check_number(NA_real_, "x"), "not NA")
  expect_error(check_number("a", "x"), "not the text \"a\"")
  expect_error(check_number(1:3, "x"), "vector of length 3")
})

test_that("spilhaus_frame extends layers before it, not after it", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, fill = "grey80") +
    spilhaus_frame(width = 0.05) +
    geom_spilhaus(data = make_sites())

  land <- p$layers[[1]]
  expect_true(land$islemapr_source$framed)
  expect_gt(max(abs(data_extent(land))), h)  # reaches into the band
  expect_equal(land$aes_params$fill, "grey80")  # settings are kept

  sites <- p$layers[[length(p$layers)]]
  expect_false(sites$islemapr_source$framed)
  expect_equal(nrow(sites$data), 2)
})

test_that("spilhaus_frame sets the extent and coord, fade is off by default", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land) +
    spilhaus_frame(width = 0.05)

  expect_length(p$layers, 3)  # land + its outline + extent, no fade layer
  expect_equal(max(abs(data_extent(p$layers[[3]]))), h * 1.1)
  expect_s3_class(p$coordinates, "CoordSpilhaus")
  expect_false(p$coordinates$expand)

  # a geom_spilhaus() added afterwards keeps that coord
  p2 <- p + geom_spilhaus(data = make_sites())
  expect_false(p2$coordinates$expand)

  # with fade: one more layer
  p3 <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land) +
    spilhaus_frame(width = 0.05, fade = c(300000, 800000), res = 100000)
  expect_length(p3$layers, 4)
})

test_that("spilhaus_frame clips polygons to the ring and keeps the original plot", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  base <- ggplot2::ggplot() + geom_spilhaus(data = world_land)
  p <- base + spilhaus_frame(width = 0.05, ring = 300000, keep = NULL,
                             res = 100000)
  area <- function(x) sum(as.numeric(sf::st_area(x)))
  expect_lt(area(p$layers[[1]]$data), area(world_land))
  # the original plot is not modified
  expect_false(base$layers[[1]]$islemapr_source$framed)
})

test_that("spilhaus_frame works with rasters and keeps ggnewscale mappings", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  skip_if_not_installed("ggnewscale")
  r <- terra::rast(terra::ext(-h, h, -h, h), nrows = 60, ncols = 60,
                   crs = sf::st_crs(world_land)$wkt)
  terra::values(r) <- seq_len(terra::ncell(r))
  names(r) <- "value"

  p <- ggplot2::ggplot() +
    geom_spilhaus(data = r) +
    ggnewscale::new_scale_fill() +
    geom_spilhaus(data = r) +
    spilhaus_frame(width = 0.1)

  first <- p$layers[[1]]
  expect_true("fill_ggnewscale_1" %in% names(first$mapping))
  expect_gt(max(first$data$x), h)
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("spilhaus_frame leaves lines and polygons in other CRS unchanged", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  pol <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 0)))),
    crs = 4326
  ))
  expect_message(
    p <- ggplot2::ggplot() + geom_spilhaus(data = pol) + spilhaus_frame(),
    "left unchanged"
  )
  expect_false(p$layers[[1]]$islemapr_source$framed)
})

test_that("spilhaus_frame with width = 0 only clips and fades", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land) +
    spilhaus_frame(width = 0, fade = c(300000, 800000), res = 100000)
  expect_lte(max(abs(data_extent(p$layers[[1]]))), h * 1.0001)
  expect_length(p$layers, 4)
})

test_that("spilhaus_frame hints at metres for tiny distances", {
  expect_message(spilhaus_frame(ring = 1200), "Distances are in metres")
  expect_message(spilhaus_frame(fade = c(300, 900)), "Distances are in metres")
  expect_no_message(spilhaus_frame(ring = 1200000, fade = c(300000, 900000)))
})

test_that("spilhaus_frame continues the graticule in the band", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_error(spilhaus_frame(graticule = NA), "TRUE or FALSE")
  build <- function(...) {
    p <- ggplot2::ggplot() +
      geom_spilhaus(data = world_land) +
      spilhaus_frame(width = 0.05, ...)
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  }
  on <- build()
  g <- on$graticule
  expect_true(any(g$band) && any(!g$band))
  # copies lie in the band, outside the square
  inner <- 1 / (2 * 1.1) * c(0.1, 2.1)  # square in panel units 0-1
  for (i in which(g$band)) {
    xy <- sf::st_coordinates(sf::st_geometry(g)[[i]])[, 1:2]
    outside <- xy < inner[1] + 1e-6 | xy > inner[2] - 1e-6
    expect_true(all(outside[, 1] | outside[, 2]))
  }
  # labels only on the lines inside the square
  expect_false(any(square_part(g)$band))
  off <- build(graticule = FALSE)
  expect_false(any(off$graticule$band %||% FALSE))
  # also with an own coord_spilhaus() added after the frame
  p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) +
    spilhaus_frame(width = 0.05) + coord_spilhaus(expand = FALSE)
  expect_true(any(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$graticule$band))
})

test_that("graticule copies continue the lines across the edge", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  h <- spilhaus_half_side
  p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) +
    spilhaus_frame() +
    coord_spilhaus(xlim = c(-19.3e6, -13e6), ylim = c(-4e6, 8e6), expand = FALSE)
  pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  g <- graticule_to_metres(pp$graticule, pp$x_range, pp$y_range)
  ends <- function(rows) {
    do.call(rbind, lapply(sf::st_geometry(g)[rows], function(l) {
      xy <- sf::st_coordinates(l)[, 1:2]
      xy[c(1, nrow(xy)), , drop = FALSE]
    }))
  }
  inside <- ends(which(!g$band))
  band <- ends(which(g$band))
  inside <- inside[abs(inside[, 1] + h) < 2e5, , drop = FALSE]   # at the left edge
  band <- band[abs(band[, 1] + h) < 2e5, , drop = FALSE]
  expect_gt(nrow(inside), 3)
  # every line end at the edge has a band line end nearby
  d <- apply(inside, 1, function(p) min(sqrt(colSums((t(band) - p)^2))))
  expect_lt(max(d), 1.5e5)
})

test_that("spilhaus_frame extends only the selected sides", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, colour = NA) +
    spilhaus_frame(width = 0.1, sides = c("left", "bottom"))
  ext <- data_extent(p$layers[[2]])  # xmin, ymin, xmax, ymax
  expect_equal(ext, c(-h * 1.2, -h * 1.2, h, h))
  land <- data_extent(p$layers[[1]])
  expect_lt(land[1], -h)          # copies on the left
  expect_lt(land[2], -h)          # and at the bottom
  expect_lte(land[3], h * 1.0001) # nothing on the right
  expect_lte(land[4], h * 1.0001) # nor at the top
})

test_that("spilhaus_extend validates and uses `sides`", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_error(spilhaus_extend(world_land, sides = c("left", "up")), "`sides`")
  r <- terra::rast(terra::ext(-h, h, -h, h), nrows = 20, ncols = 20,
                   crs = "ESRI:54099", vals = 1)
  out <- spilhaus_extend(r, width = 0.1, sides = "top")
  e <- as.vector(terra::ext(out))
  expect_equal(unname(e), c(-h, h, -h, h * 1.2), tolerance = 1e-6)
})

test_that("graticule = FALSE removes the graticule completely", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, colour = NA) +
    spilhaus_frame(width = 0.05, graticule = FALSE)
  pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  expect_equal(nrow(pp$graticule), 0)
})

test_that("graticule_extend = FALSE keeps the graticule inside the square", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, colour = NA) +
    spilhaus_frame(width = 0.05, graticule_extend = FALSE)
  g <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$graticule
  expect_gt(nrow(g), 0)
  expect_false(any(g$band))
})

test_that("polygon outlines leave out the cut edges", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  out <- polygon_outline(world_land)
  xy <- sf::st_coordinates(out)
  # no segment runs along the border of the square
  n <- nrow(xy)
  same <- xy[-1, "L1"] == xy[-n, "L1"] & xy[-1, "L2"] == xy[-n, "L2"]
  along <- same & ((abs(abs(xy[-n, "X"]) - h) < 1 & xy[-1, "X"] == xy[-n, "X"]) |
                     (abs(abs(xy[-n, "Y"]) - h) < 1 & xy[-1, "Y"] == xy[-n, "Y"]))
  expect_false(any(along))

  # spilhaus_frame() draws the outline as its own layer
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, fill = "grey80") +
    spilhaus_frame(width = 0.05)
  expect_true(is.na(p$layers[[1]]$aes_params$colour))
  expect_s3_class(p$layers[[2]]$geom, "GeomSpilhausOutline")
  expect_true(all(sf::st_geometry_type(p$layers[[2]]$data) %in%
                    c("LINESTRING", "MULTILINESTRING")))
})

test_that("sides takes names or widths per side", {
  w <- side_widths(0.08, c("left", "bottom"))
  expect_equal(unname(w), c(0.08, 0, 0.08, 0))
  # widths per side: `width` is ignored, missing sides get no band
  w <- side_widths(0.3, c(top = 0.2, left = 0.05))
  expect_equal(w, c(left = 0.05, right = 0, bottom = 0, top = 0.2))
  expect_error(side_widths(0.08, c(top = 0.7)), "sides\\[\"top\"\\]")
  expect_error(side_widths(0.08, c(north = 0.1)), "widths per side")
  expect_error(side_widths(0.08, c("left", top = 0.1)), "cannot be mixed")
  expect_error(side_widths(0.08, c(0.1, 0.2)), "widths per side")
  fr <- spilhaus_frame(sides = c(left = 0.08, bottom = 0.08, right = 0.04))
  expect_equal(fr$widths, c(left = 0.08, right = 0.04, bottom = 0.08, top = 0))
  expect_output(print(fr), "left = 0.08, right = 0.04, bottom = 0.08")
})

test_that("spilhaus_frame uses different widths per side", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, colour = NA) +
    spilhaus_frame(sides = c(left = 0.1, right = 0.05))
  expect_equal(data_extent(p$layers[[2]]), c(-h * 1.2, -h, h * 1.1, h))
  land <- data_extent(p$layers[[1]])
  expect_lt(land[1], -h * 1.15)
  expect_gt(land[3], h * 1.03)
  expect_lte(land[3], h * 1.1 + 1)
})

test_that("only the last spilhaus_frame() is used", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  base <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, fill = "grey85") +
    spilhaus_frame(width = 0.08, sides = c("left", "bottom"), edge = 0.03,
                   res = 100000)
  expect_message(
    p <- base + spilhaus_frame(width = 0.04, sides = "right", edge = 0.03,
                               res = 100000),
    "already has multiple spilhaus_frame\\(\\). Only the last one"
  )
  single <- ggplot2::ggplot() +
    geom_spilhaus(data = world_land, fill = "grey85") +
    spilhaus_frame(width = 0.04, sides = "right", edge = 0.03,
                   res = 100000)
  expect_length(p$layers, length(single$layers))  # land, outline, extent, fade
  expect_equal(data_extent(p$layers[[1]]), data_extent(single$layers[[1]]))
  expect_equal(data_extent(p$layers[[3]]), c(-h, -h, h * 1.08, h))
  # the outline settings are restored before framing again
  expect_true(is.na(p$layers[[1]]$aes_params$colour))
  expect_equal(p$layers[[1]]$aes_params$fill, "grey85")
  expect_s3_class(p$layers[[2]]$geom, "GeomSpilhausOutline")
})

test_that("data extended before is not extended again", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  land <- spilhaus_extend(world_land, width = 0.05)
  expect_message(
    p <- ggplot2::ggplot() +
      geom_spilhaus(data = land, colour = NA) +
      spilhaus_frame(width = 0.05),
    "already extended"
  )
  expect_equal(data_extent(p$layers[[1]]), as.numeric(sf::st_bbox(land)))
  expect_false(is_extended(world_land))
  expect_true(is_extended(land))
})
