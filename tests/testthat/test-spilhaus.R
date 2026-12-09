# coord_spilhaus() ------------------------------------------------------------

test_that("coord_spilhaus creates a ggplot2 sf coordinate in ESRI:54099", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  coord <- coord_spilhaus()
  expect_s3_class(coord, "CoordSf")
  expect_s3_class(coord, "Coord")
  expect_identical(coord$crs$input, "ESRI:54099")
})

test_that("coord_spilhaus uses coord_sf defaults for non-sf layers", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  coord <- coord_spilhaus()
  expect_null(coord$default_crs)
  expect_equal(coord$datum, sf::st_crs(4326))
  expect_s3_class(coord, "CoordSpilhaus")
})

test_that("coord_spilhaus passes coord_sf arguments through", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  coord <- coord_spilhaus(
    xlim = c(-1e6, 1e6), ylim = c(-2e6, 2e6),
    expand = FALSE, clip = "off",
    default_crs = sf::st_crs(4326)
  )
  expect_equal(coord$limits$x, c(-1e6, 1e6))
  expect_equal(coord$limits$y, c(-2e6, 2e6))
  expect_false(coord$expand)
  expect_identical(coord$clip, "off")
  expect_equal(coord$default_crs, sf::st_crs(4326))
})

test_that("coord_spilhaus refuses a different crs", {
  expect_error(coord_spilhaus(crs = 4326), "cannot be changed")
})

test_that("coord_spilhaus can be added to a ggplot", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  df <- data.frame(x = c(-1e6, 1e6), y = c(-1e6, 1e6), z = 1:2)
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y, fill = z)) +
    ggplot2::geom_tile() +
    coord_spilhaus()
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("coord_spilhaus gives a clear error on old PROJ", {
  skip_if(proj_supports_spilhaus(), "PROJ supports Spilhaus")
  expect_error(coord_spilhaus(), "requires PROJ")
})

# spilhaus_grid() -------------------------------------------------------------

test_that("spilhaus_grid returns points at the cell centres", {
  pts <- spilhaus_grid(res = 1000, extent = 1500)
  expect_s3_class(pts, "sf")
  expect_equal(nrow(pts), 9)  # 3 x 3 cells
  expect_named(pts, c("cell", "x", "y", "geometry"))
  expect_equal(sort(unique(pts$x)), c(-1000, 0, 1000))
  expect_equal(sf::st_crs(pts), sf::st_crs("ESRI:54099"))
})

test_that("spilhaus_grid returns the cell borders as lines", {
  lines <- spilhaus_grid(res = 1000, extent = 1500, type = "lines")
  expect_s3_class(lines, "sf")
  expect_equal(nrow(lines), 8)  # 4 vertical + 4 horizontal
  expect_equal(lines$position[lines$direction == "vertical"],
               c(-1500, -500, 500, 1500))
  expect_true(all(sf::st_geometry_type(lines) == "LINESTRING"))
})

test_that("spilhaus_grid returns a raster matching the points", {
  r <- spilhaus_grid(res = 1000, extent = 1500, type = "raster")
  expect_s4_class(r, "SpatRaster")
  expect_equal(dim(r), c(3, 3, 1))
  expect_equal(names(r), "cell")
  expect_equal(terra::res(r), c(1000, 1000))
  pts <- spilhaus_grid(res = 1000, extent = 1500)
  expect_equal(terra::xyFromCell(r, pts$cell), cbind(x = pts$x, y = pts$y))
})

test_that("spilhaus_grid covers the full square by default", {
  r <- spilhaus_grid(res = 1000000, type = "raster")
  expect_equal(as.vector(terra::ext(r))[1:2], c(xmin = -16692000, xmax = 16692000))
  expect_equal(terra::ncol(r), 33)  # res adjusted to 1 011 636 m
})

test_that("spilhaus_grid validates inputs", {
  expect_error(spilhaus_grid(extent = 0), "`extent`")
  expect_error(spilhaus_grid(res = 5000, extent = 1000), "larger than the grid")
  expect_error(spilhaus_grid(res = 50), "too many")
  expect_error(spilhaus_grid(type = "polygons"), "should be one of")
})

# spilhaus_project() ----------------------------------------------------------

global_raster <- function() {
  r <- terra::rast(nrows = 18, ncols = 36, xmin = -180, xmax = 180,
                   ymin = -90, ymax = 90, crs = "EPSG:4326")
  terra::init(r, "y")  # value = latitude
}

test_that("spilhaus_project covers exactly the Spilhaus square", {
  skip_if_not_installed("terra")
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  out <- spilhaus_project(global_raster(), res = 500000)
  expect_s4_class(out, "SpatRaster")
  expect_true(terra::same.crs(out, spilhaus_crs_code))
  expect_equal(as.vector(terra::ext(out)),
               c(xmin = -16692000, xmax = 16692000, ymin = -16692000, ymax = 16692000))
  expect_equal(terra::ncol(out), round(2 * 16692000 / 500000))
  expect_gt(mean(!is.na(terra::values(out))), 0.9)
})

test_that("spilhaus_project puts the values in the right place", {
  skip_if_not_installed("terra")
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  out <- spilhaus_project(global_raster(), res = 200000)
  # the latitude raster: value near Antarctica's centre is very negative
  pole <- st_spilhaus(sf::st_as_sf(data.frame(x = 0, y = -85), coords = c("x", "y"),
                                   crs = 4326))
  v <- terra::extract(out, sf::st_coordinates(pole))[[1]]
  expect_lt(v, -75)
})

test_that("spilhaus_project chooses the method and validates input", {
  skip_if_not_installed("terra")
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  cats <- terra::rast(nrows = 18, ncols = 36, crs = "EPSG:4326")
  terra::values(cats) <- rep(1:3, length.out = terra::ncell(cats))
  levels(cats) <- data.frame(id = 1:3, class = c("a", "b", "c"))
  out <- spilhaus_project(cats, res = 1000000)
  expect_true(terra::is.factor(out))
  expect_true(all(stats::na.omit(terra::values(out)) %in% 1:3))

  expect_error(spilhaus_project(data.frame(x = 1)), "must be a terra::SpatRaster")
  expect_error(spilhaus_project(global_raster(), res = 0), "`res`")
})

test_that("geom_spilhaus projects lon/lat rasters", {
  skip_if_not_installed("terra")
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  df <- geom_spilhaus(data = global_raster(), maxcell = 400)[[1]]$data
  expect_named(df, c("x", "y", "y_value"))  # layer "y" is renamed
  expect_lte(max(abs(df$x)), 16692000)
  expect_gt(nrow(df), 300)
})

test_that("coord_spilhaus accepts datum as EPSG code", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_equal(coord_spilhaus(datum = 4326)$datum, sf::st_crs(4326))
  expect_true(is.na(coord_spilhaus(datum = NA)$datum))
})

test_that("graticule breaks and labels follow the ggplot2 scales", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  pts <- sf::st_as_sf(data.frame(x = c(-20, 40), y = c(-30, 30)),
                      coords = c("x", "y"), crs = 4326)
  p <- ggplot2::ggplot() +
    geom_spilhaus(data = pts) +
    coord_spilhaus(datum = 4326) +
    ggplot2::scale_x_continuous(breaks = c(-10, 0, 10)) +
    ggplot2::scale_y_continuous(breaks = c(-20, 0, 20),
                                labels = function(v) paste0(v, "deg"))
  grat <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$graticule
  expect_setequal(unique(grat$degree[grat$type == "E"]), c(-10, 0, 10))
  expect_true(all(unlist(grat$degree_label[grat$type == "N"]) %in%
                    c("-20deg", "0deg", "20deg")))
})

# Graticule: splitting and inline labels --------------------------------------

test_that("split_graticule cuts lines at jumps and keeps attributes", {
  line <- sf::st_linestring(rbind(
    cbind(seq(0, 0.4, by = 0.01), 0.5),   # left part
    cbind(seq(0.8, 1, by = 0.01), 0.5)    # right part after a jump
  ))
  grat <- sf::st_sf(
    type = "N", degree = 0, degree_label = "0",
    x_start = 0, y_start = 0.5, angle_start = 0,
    x_end = 1, y_end = 0.5, angle_end = 0,
    geometry = sf::st_sfc(line)
  )
  out <- split_graticule(grat)
  expect_equal(nrow(out), 2)
  expect_equal(out$x_end, c(0.4, 1))
  expect_equal(out$x_start, c(0, 0.8))
  expect_identical(out$degree_label, c("0", "0"))
})

test_that("split_graticule keeps continuous lines intact", {
  line <- sf::st_linestring(cbind(seq(0, 1, by = 0.01), sin(seq(0, 1, by = 0.01))))
  grat <- sf::st_sf(type = "E", degree = 10, degree_label = "10",
                    geometry = sf::st_sfc(line))
  expect_equal(nrow(split_graticule(grat)), 1)
  expect_equal(nrow(split_graticule(grat[0, ])), 0)
})

test_that("split_graticule removes pieces that run back (reversals)", {
  # a line to the border and back onto itself, as left by st_graticule()
  # the last segment is only 3x as long as the others, so it is no jump
  xy <- rbind(cbind(seq(0.5, 0.9, by = 0.02), 0.5), c(0.92, 0.49), c(0.86, 0.505))
  grat <- sf::st_sf(type = "E", degree = 120, degree_label = "120",
                    geometry = sf::st_sfc(sf::st_linestring(xy)))
  out <- split_graticule(grat)
  expect_equal(nrow(out), 1)
  end <- sf::st_coordinates(out)[, "X"]
  expect_equal(end[length(end)], 0.92)
})

test_that("split_graticule drops two-point leftovers on the same line", {
  main <- sf::st_linestring(cbind(seq(0, 0.6, by = 0.02), 0.5))
  stub <- sf::st_linestring(rbind(c(1, 0.2), c(0.3, 0.5)))  # ends on `main`
  grat <- sf::st_sf(type = "E", degree = 120, degree_label = "120",
                    geometry = sf::st_sfc(main, stub))
  expect_equal(nrow(split_graticule(grat)), 1)
})

test_that("the graticule of a full map has no reversals or leftovers", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  for (step in c(15, 30)) {
    p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) +
      ggplot2::scale_x_continuous(breaks = seq(-180, 180, step)) +
      ggplot2::scale_y_continuous(breaks = seq(-90, 90, step))
    g <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$graticule
    for (i in seq_len(nrow(g))) {
      xy <- sf::st_coordinates(g[i, ])[, 1:2, drop = FALSE]
      if (nrow(xy) < 3) next
      a <- atan2(diff(xy[, 2]), diff(xy[, 1]))
      turn <- abs(((diff(a) + pi) %% (2 * pi)) - pi) * 180 / pi
      expect_true(all(turn <= 90), info = paste(g$type[i], g$degree[i], step))
    }
  }
})

test_that("zoomed graticules follow their lines, without jump pieces", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  zooms <- list(c(5e6, 16e6, 5e6, 16e6), c(-16e6, -6e6, -16e6, -6e6),
                c(-4e6, 4e6, -4e6, 4e6))
  for (l in zooms) {
    p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) +
      ggplot2::scale_x_continuous(breaks = seq(-180, 180, 30)) +
      ggplot2::scale_y_continuous(breaks = seq(-90, 90, 15)) +
      coord_spilhaus(xlim = l[1:2], ylim = l[3:4])
    pp <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
    g <- pp$graticule
    for (i in seq_len(nrow(g))) {
      xy <- sf::st_coordinates(g[i, ])[, 1:2, drop = FALSE]
      m <- cbind(pp$x_range[1] + xy[, 1] * diff(pp$x_range),
                 pp$y_range[1] + xy[, 2] * diff(pp$y_range))
      ll <- sf::sf_project("ESRI:54099", "OGC:CRS84", m, keep = TRUE,
                           warn = FALSE)
      on_line <- if (g$type[i] == "E") ll[, 1] else ll[, 2]
      # every vertex lies on its meridian / parallel
      diff <- ((on_line - g$degree[i] + 180) %% 360) - 180  # 180 = -180
      expect_true(all(abs(diff) < 0.01, na.rm = TRUE),
                  info = paste(g$type[i], g$degree[i]))
    }
  }
})

test_that("zoomed maps sample the graticule more finely", {
  h <- spilhaus_half_side
  expect_equal(zoomed_ndiscr(100, c(-h, -h, h, h)), 100)
  expect_equal(zoomed_ndiscr(100, c(0, 0, h / 2, h / 2)), 400)
  expect_equal(zoomed_ndiscr(100, c(0, 0, 1000, 1000)), 2000)
  expect_equal(zoomed_ndiscr(5000, c(0, 0, 1000, 1000)), 5000)
})

test_that("inline label positions respect the spacing", {
  lines <- sf::st_sfc(
    sf::st_linestring(cbind(seq(0, 1, by = 0.01), 0.3)),
    sf::st_linestring(cbind(seq(0, 1, by = 0.01), 0.7))
  )
  grat <- sf::st_sf(type = "N", degree = c(-30, 30), degree_label = c("a", "b"),
                    geometry = lines)
  pos <- graticule_label_positions(grat, spacing = 0.2)
  expect_setequal(unique(pos$row), 1:2)
  d <- as.matrix(stats::dist(pos[, c("x", "y")]))
  expect_true(all(d[upper.tri(d)] >= 0.2))
  expect_true(all(pos$x > 0 & pos$x < 1))
})

test_that("graticule_labels modes control axis and inline labels", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_identical(coord_spilhaus()$graticule_labels, "auto")
  expect_error(coord_spilhaus(graticule_labels = "left"))
  expect_error(coord_spilhaus(label_spacing = 0), "positive")

  pts <- sf::st_as_sf(data.frame(x = c(-150, 150), y = c(-60, 60)),
                      coords = c("x", "y"), crs = 4326)
  pp <- function(coord) {
    p <- ggplot2::ggplot() + geom_spilhaus(data = pts) + coord
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  }
  full <- pp(coord_spilhaus(xlim = c(-1.6e7, 1.6e7), ylim = c(-1.6e7, 1.6e7)))
  expect_identical(full$graticule_labels, "inline")
  zoom <- pp(coord_spilhaus(xlim = c(-1e6, 1e6), ylim = c(-1e6, 1e6)))
  expect_identical(zoom$graticule_labels, "axes")
  # no axis labels in "inline" and "none" mode
  n_axis_breaks <- function(x) {
    sum(vapply(c("x", "y", "x.sec", "y.sec"),
               function(v) length(x[[v]]$get_breaks()), numeric(1)))
  }
  expect_equal(n_axis_breaks(full), 0)
  none <- pp(coord_spilhaus(xlim = c(-1e6, 1e6), ylim = c(-1e6, 1e6),
                            graticule_labels = "none"))
  expect_equal(n_axis_breaks(none), 0)

  # inline labels render without error
  p <- ggplot2::ggplot() + geom_spilhaus(data = pts) +
    coord_spilhaus(graticule_labels = "inline")
  f <- tempfile(fileext = ".png")
  ggplot2::ggsave(f, p, width = 4, height = 4)
  expect_true(file.exists(f))
})

test_that("zoomed maps get axis labels from the Spilhaus graticule", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  build <- function(coord) {
    p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) + coord +
      ggplot2::scale_x_continuous(breaks = seq(-180, 180, by = 20)) +
      ggplot2::scale_y_continuous(breaks = seq(-80, 80, by = 10))
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  }
  sw <- build(coord_spilhaus(xlim = c(-6e6, 2e6), ylim = c(-4e6, 4e6),
                             label_graticule = "SW", expand = FALSE))
  expect_gt(length(sw$x$get_breaks()), 0)
  expect_gt(length(sw$y$get_breaks()), 0)
  expect_length(sw$x.sec$get_breaks(), 0)
  expect_length(sw$y.sec$get_breaks(), 0)
  # breaks are in metres, inside the panel
  expect_true(all(sw$x$get_breaks() >= -6e6 & sw$x$get_breaks() <= 2e6))
  expect_length(sw$x$get_labels(), length(sw$x$get_breaks()))

  # the default (as coord_sf()) also labels the axes
  def <- build(coord_spilhaus(xlim = c(-6e6, 2e6), ylim = c(-4e6, 4e6)))
  expect_gt(length(def$x$get_breaks()) + length(def$y$get_breaks()), 0)

  # and the plot renders
  p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) +
    coord_spilhaus(xlim = c(-6e6, 2e6), ylim = c(-4e6, 4e6), label_graticule = "SW")
  expect_no_error(ggplot2::ggplotGrob(p))
})

test_that("graticule_on_top moves the graticule into the foreground", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  expect_true(coord_spilhaus()$graticule_on_top)
  expect_false(coord_spilhaus(graticule_on_top = FALSE)$graticule_on_top)
  pts <- sf::st_as_sf(data.frame(x = c(-150, 150), y = c(-60, 60)),
                      coords = c("x", "y"), crs = 4326)
  for (top in c(TRUE, FALSE)) {
    p <- ggplot2::ggplot() + geom_spilhaus(data = pts) +
      coord_spilhaus(graticule_on_top = top)
    f <- tempfile(fileext = ".png")
    expect_no_error(ggplot2::ggsave(f, p, width = 4, height = 4))
  }
})

test_that("clamp_to_square restricts a bbox to the Spilhaus square", {
  h <- 16692000
  out <- clamp_to_square(c(-2e7, -1e6, 2e7, 1e6))
  expect_true(out[1] > -h && out[3] < h)
  expect_equal(out[c(2, 4)], c(-1e6, 1e6))
  expect_null(clamp_to_square(c(1.8e7, 1.8e7, 2e7, 2e7)))
})

test_that("coord_spilhaus works on panels reaching beyond the square", {
  # Outside the square the projection is undefined (PROJ returns Inf);
  # the graticule must be computed inside the square only.
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  pts <- sf::st_as_sf(data.frame(x = c(-150, 150), y = c(-60, 60)),
                      coords = c("x", "y"), crs = 4326)
  for (lims in list(c(-1.94e7, 1.94e7), c(1.7e7, 1.9e7))) {
    p <- ggplot2::ggplot() + geom_spilhaus(data = pts) +
      coord_spilhaus(xlim = lims, ylim = lims, expand = FALSE) +
      ggplot2::scale_y_continuous(breaks = c(-30, 0, 30),
                                  labels = function(v) paste0(v, "deg"))
    f <- tempfile(fileext = ".png")
    expect_no_error(ggplot2::ggsave(f, p, width = 4, height = 4))
  }
})

test_that("custom scale labels work without graticule", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  pts <- sf::st_as_sf(data.frame(x = 0, y = 0), coords = c("x", "y"), crs = 4326)
  p <- ggplot2::ggplot() + geom_spilhaus(data = pts) +
    coord_spilhaus(datum = NA) +
    ggplot2::scale_y_continuous(breaks = c(-30, 0, 30),
                                labels = function(v) paste0(v, "deg"))
  expect_no_error(ggplot2::ggsave(tempfile(fileext = ".png"), p, width = 4, height = 4))
})

test_that("zoomed graticules drop jump pieces cut at the panel border", {
  skip_if_not(proj_supports_spilhaus(), "PROJ too old for Spilhaus")
  p <- ggplot2::ggplot() + geom_spilhaus(data = world_land) +
    coord_spilhaus(xlim = c(-16.6e6, -13e6), ylim = c(-4e6, 8e6), expand = FALSE)
  g <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$graticule
  # each parallel is one line, without straight extra pieces
  expect_false(any(duplicated(g$degree[g$type == "N"])))
  expect_equal(degree_sequence(c(-70, -65, -60), 180)[1:3], c(-180, -175, -170))
  expect_equal(degree_sequence(c(-20, 0, 20), 90), seq(-80, 80, by = 20))
  expect_null(degree_sequence(10, 90))
})
