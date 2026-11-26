# Helpers ---------------------------------------------------------------------

make_points <- function() {
  sf::st_as_sf(
    data.frame(name = c("Azores", "Galapagos"),
               lon = c(-28, -90.5), lat = c(38.5, -0.6)),
    coords = c("lon", "lat"), crs = 4326
  )
}

make_polygon <- function() {
  sf::st_sf(
    id = 1,
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(10, 0), c(10, 10), c(0, 0)))),
      crs = 4326
    )
  )
}

# st_spilhaus() ---------------------------------------------------------------

test_that("st_spilhaus transforms points to ESRI:54099", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  out <- st_spilhaus(make_points())
  expect_s3_class(out, "sf")
  expect_equal(sf::st_crs(out), sf::st_crs(spilhaus_crs_code))
  expect_true(all(is.finite(sf::st_coordinates(out))))
})

test_that("st_spilhaus returns data already in ESRI:54099 unchanged", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  out <- st_spilhaus(make_points())
  expect_identical(st_spilhaus(out), out)
})

test_that("st_spilhaus refuses polygons for now", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_error(st_spilhaus(make_polygon()), "only POINT and MULTIPOINT")
})

test_that("st_spilhaus validates input", {
  expect_error(st_spilhaus(data.frame(x = 1)), "must be an sf")
  no_crs <- sf::st_set_crs(make_points(), NA)
  expect_error(st_spilhaus(no_crs), "has no CRS")
})

# geom_spilhaus() -------------------------------------------------------------

test_that("geom_spilhaus returns a layer and a default coord_spilhaus", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  res <- geom_spilhaus(data = make_points())
  expect_length(res, 2)
  expect_s3_class(res[[1]], "LayerInstance")
  expect_s3_class(res[[2]], "CoordSf")
  expect_true(res[[2]]$default)
})

test_that("geom_spilhaus transforms points but keeps polygons", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  pts <- geom_spilhaus(data = make_points())[[1]]$data
  expect_equal(sf::st_crs(pts), sf::st_crs(spilhaus_crs_code))
  pol <- geom_spilhaus(data = make_polygon())[[1]]$data
  expect_equal(sf::st_crs(pol), sf::st_crs(4326))
})

test_that("geom_spilhaus accepts data as first argument", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  res <- geom_spilhaus(make_points())
  expect_s3_class(res[[1]]$data, "sf")
  res2 <- geom_spilhaus(make_points(), ggplot2::aes(colour = name))
  expect_named(res2[[1]]$mapping, "colour")
})

test_that("geom_spilhaus works with SpatVector and SpatRaster", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  skip_if_not_installed("terra")
  vec <- terra::vect(make_points())
  expect_s3_class(geom_spilhaus(data = vec)[[1]]$data, "sf")

  r <- terra::rast(nrows = 18, ncols = 36, crs = "EPSG:4326")
  terra::values(r) <- seq_len(terra::ncell(r))
  names(r) <- "elev"
  lyr <- geom_spilhaus(data = r, maxcell = 400)[[1]]
  expect_s3_class(lyr$geom, "GeomRaster")
  expect_true(all(c("x", "y", "elev") %in% names(lyr$data)))
  expect_lte(nrow(lyr$data), 400)
  expect_setequal(names(lyr$mapping), c("x", "y", "fill"))
})

test_that("geom_spilhaus builds a complete plot", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = make_polygon()) +
    geom_spilhaus(data = make_points(), colour = "red")
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("geom_spilhaus rejects unsupported data", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_error(geom_spilhaus(data = data.frame(x = 1)), "must be an sf")
})

test_that("raster layers have exact grid coordinates and no axis titles", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  r <- terra::rast(terra::ext(-16700000, 16700000, -16700000, 16700000),
                   nrows = 334, ncols = 334, crs = spilhaus_crs_code)
  terra::values(r) <- stats::runif(terra::ncell(r))
  names(r) <- "v"
  res <- geom_spilhaus(data = r, maxcell = 5000)
  df <- res[[1]]$data
  step <- diff(sort(unique(df$x)))
  expect_true(all(abs(step - step[1]) < 1e-6))
  p <- ggplot2::ggplot() + res
  expect_no_warning(ggplot2::ggplot_build(p))
  expect_null(ggplot2::ggplot_build(p)$plot$labels$x)
})

test_that("sparse rasters are drawn with the exact cell size", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  h <- spilhaus_half_side
  r <- terra::rast(terra::ext(-h, h, -h, h), nrows = 40, ncols = 40,
                   crs = "ESRI:54099")
  # only a few cells, in columns and rows that are not next to each other
  v <- rep(NA_real_, 1600)
  v[c(5, 7, 300, 1201, 1205)] <- 1:5
  terra::values(r) <- v
  cell <- 2 * h / 40

  p <- ggplot2::ggplot() + geom_spilhaus(data = r)
  expect_no_warning(b <- ggplot2::ggplot_build(p))
  d <- b$data[[1]]
  expect_equal(unique(d$xmax - d$xmin), cell)
  expect_equal(unique(d$ymax - d$ymin), cell)
  expect_no_warning(ggplot2::ggplotGrob(p))

  # also after spilhaus_frame(), which rebuilds the raster
  p2 <- p + spilhaus_frame(width = 0.1)
  expect_no_warning(b2 <- ggplot2::ggplot_build(p2))
  d2 <- b2$data[[1]]
  expect_equal(unique(d2$xmax - d2$xmin), p2$layers[[1]]$geom_params$cellsize[1])
  expect_no_warning(ggplot2::ggplotGrob(p2))
})
