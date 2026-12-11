test_that("islemap_palette returns the anchor tables", {
  for (st in c("medium", "light", "strong")) {
    for (nm in c("topography", "bathymetry", "ice", "topobathy")) {
      pal <- islemap_palette(nm, style = st)
      expect_named(pal, c("value", "colour"))
      expect_false(is.unsorted(pal$value, strictly = TRUE))
      expect_true(all(grepl("^#[0-9A-F]{6}$", pal$colour)))
    }
  }
  pal <- islemap_palette("topography", n = 7)
  expect_named(pal, c("value", "colour"))
  expect_equal(nrow(pal), 7)
  expect_equal(pal$value, seq(-1500, 9000, length.out = 7))
  # n values hitting anchors get exactly the anchor colours
  anchors <- islemap_palette("bathymetry", style = "strong")
  pal <- islemap_palette("bathymetry", n = 12, style = "strong")
  hit <- match(anchors$value, pal$value)
  expect_identical(pal$colour[hit[!is.na(hit)]],
                   anchors$colour[!is.na(hit)])
  expect_error(islemap_palette("rainbow"), "palette")
  expect_error(islemap_palette(), "Choose a `palette`")
})

test_that("topobathy switches from blue to green at the coast", {
  pal <- islemap_palette("topobathy", style = "strong")
  expect_identical(pal$colour[pal$value == 0], "#D6F1FA")
  expect_identical(pal$colour[pal$value == 1], "#6FA86A")
  pal <- islemap_palette("topobathy")
  expect_identical(pal$colour[pal$value == 0], "#D8F2FE")
  expect_identical(pal$colour[pal$value == 1], "#ACD0A5")
})

test_that("styles differ and medium is the default", {
  expect_identical(islemap_palette("bathymetry"),
                   islemap_palette("bathymetry", style = "medium"))
  for (nm in c("topography", "bathymetry", "ice")) {
    cols <- lapply(c("light", "medium", "strong"),
                   function(st) islemap_palette(nm, n = 30, style = st)$colour)
    expect_false(identical(cols[[1]], cols[[2]]))
    expect_false(identical(cols[[2]], cols[[3]]))
  }
  # white starts at 7000 m in the medium style, at 6000 m in the light one
  topo <- islemap_palette("topography")
  expect_identical(topo$colour[topo$value == 7000], "#F5F4F2")
  expect_false(any(topo$value == 6000 & topo$colour == "#F5F4F2"))
  expect_error(islemap_palette("topography", style = "dark"), "style")
})

test_that("scales use the chosen style", {
  pal <- islemap_palette("bathymetry", style = "light")
  sc <- scale_fill_islemap("bathymetry", style = "light")
  sc$train(range(pal$value))
  expect_identical(toupper(sc$map(pal$value)), pal$colour)
  expect_error(scale_fill_islemap("bathymetry", style = "dark"), "style")
})

test_that("scales map anchor values to the anchor colours", {
  for (nm in c("topography", "bathymetry", "topobathy", "ice")) {
    pal <- islemap_palette(nm)
    sc <- scale_fill_islemap(nm)
    sc$train(range(pal$value))
    expect_identical(toupper(sc$map(pal$value)), pal$colour)
  }
  expect_identical(scale_fill_islemap("ice")$aesthetics[1], "fill")
})

test_that("colours stay attached to metres, whatever the data range", {
  pal <- islemap_palette("topography")
  sc <- scale_fill_islemap("topography")
  sc$train(c(0, 2000))
  expect_identical(toupper(sc$map(c(0, 1000, 2000))),
                   pal$colour[match(c(0, 1000, 2000), pal$value)])
  sc <- scale_fill_islemap("topography", limits = c(0, 2000))
  sc$train(c(0, 2000))
  # out of range values are squished to the end colours
  expect_identical(toupper(sc$map(5000)), pal$colour[pal$value == 2000])
  # values beyond the ramp get its end colour
  sc <- scale_fill_islemap("bathymetry", limits = c(-12000, 100))
  sc$train(c(-12000, 100))
  expect_identical(toupper(sc$map(c(-12000, 100))),
                   islemap_palette("bathymetry")$colour[c(1, 12)])
})

test_that("colour and color variants exist and use colour", {
  expect_identical(scale_color_islemap, scale_colour_islemap)
  expect_identical(scale_colour_islemap("bathymetry")$aesthetics[1], "colour")
  expect_false(exists("scale_fill_topography",
                      envir = asNamespace("islemapR"), inherits = FALSE))
})

test_that("legend titles depend on the palette", {
  expect_identical(scale_fill_islemap("bathymetry")$name, "Depth (m)")
  expect_identical(scale_fill_islemap("ice")$name, "Ice surface (m)")
  expect_identical(scale_fill_islemap("topobathy")$name, "Elevation (m)")
  expect_identical(scale_fill_islemap("ice", name = "x")$name, "x")
})

test_that("NA values are transparent", {
  sc <- scale_fill_islemap("topography")
  sc$train(c(-1500, 9000))
  expect_true(is.na(sc$map(NA_real_)))
})

test_that("invalid arguments are rejected", {
  expect_error(scale_fill_islemap(), "Choose a `palette`")
  expect_error(scale_fill_islemap("rainbow"), "palette")
  expect_error(scale_fill_islemap("ice", limits = c(10, 0)), "increasing")
  expect_error(scale_fill_islemap("ice", classes = 2.5), "whole number")
  expect_error(scale_fill_islemap("ice", classes = c(3, 1)), "increasing")
  expect_error(scale_fill_islemap("ice", stretch = "yes"), "stretch")
})

test_that("islemap_palette(n) gives the colours the scale draws", {
  for (st in c("light", "medium", "strong")) {
    pal <- islemap_palette("topobathy", n = 37, style = st)
    sc <- scale_fill_islemap("topobathy", style = st)
    sc$train(range(pal$value))
    expect_identical(toupper(sc$map(pal$value)), pal$colour)
  }
})

test_that("own palette tables are checked and used", {
  # the colour column may also be called `color`
  sc <- scale_fill_islemap(data.frame(value = c(0, 100),
                                      color = c("#FFFFFF", "red")))
  sc$train(c(0, 100))
  expect_identical(toupper(sc$map(c(0, 100))), c("#FFFFFF", "#FF0000"))
  pal <- data.frame(value = c(100, 0), color = c("red", "#FFFFFF"))
  sc <- scale_fill_islemap(pal)
  sc$train(c(0, 100))
  expect_identical(toupper(sc$map(c(0, 100))), c("#FFFFFF", "#FF0000"))
  expect_error(scale_fill_islemap(data.frame(value = 1, color = "red")),
               "two different")
  expect_error(scale_fill_islemap(data.frame(value = 1:2, color = c("red", "nocolour"))),
               "invalid colours")
  expect_error(scale_fill_islemap(data.frame(v = 1:2, color = "red")),
               "columns")
  # an edited result of islemap_palette() works
  pal <- islemap_palette("bathymetry")
  pal$colour <- grDevices::colorRampPalette(c("#B00000", "#FFE0B0"))(nrow(pal))
  sc <- scale_fill_islemap(pal)
  sc$train(c(-11000, 0))
  expect_identical(toupper(sc$map(c(-11000, 0))), c("#B00000", "#FFE0B0"))
})

test_that("classes give one colour per class", {
  pal <- islemap_palette("topography")
  sc <- scale_colour_islemap("topography", classes = c(0, 1000, 2000))
  expect_s3_class(sc, "ScaleBinned")
  sc$train(c(0, 2000))
  cols <- sc$map(c(10, 900, 1100, 1900))
  expect_identical(cols[1], cols[2])
  expect_identical(cols[3], cols[4])
  expect_false(cols[1] == cols[3])
  # the colour of a class is the ramp colour at its centre (500 m)
  expect_identical(toupper(cols[1]), pal$colour[pal$value == 500])
  # a number gives equal-width classes over the data range
  sc <- scale_colour_islemap("topography", classes = 4)
  sc$train(c(0, 4000))
  expect_equal(sc$get_breaks(), c(0, 1000, 2000, 3000, 4000))
  expect_length(unique(sc$map(seq(0, 4000, by = 100))), 4)
})

test_that("stretch spreads the whole ramp over the value range", {
  pal <- islemap_palette("topography")
  sc <- scale_fill_islemap("topography", stretch = TRUE, limits = c(0, 1000))
  sc$train(c(0, 1000))
  # land values: 0 m gets the 0 m colour (no depression colour), the top the
  # highest colour
  expect_identical(toupper(sc$map(c(0, 1000))),
                   pal$colour[pal$value %in% c(0, 9000)])
  # bathymetry
  bat <- islemap_palette("bathymetry")
  sc <- scale_fill_islemap("bathymetry", stretch = TRUE)
  sc$train(c(-200, 0))
  expect_identical(toupper(sc$map(c(-200, 0))), bat$colour[c(1, nrow(bat))])
  # topobathy keeps the coast at 0 m
  tb <- islemap_palette("topobathy")
  sc <- scale_fill_islemap("topobathy", stretch = TRUE)
  sc$train(c(-100, 1000))
  expect_identical(toupper(sc$map(c(-100, 0, 1000))),
                   tb$colour[c(1, which(tb$value == 0), nrow(tb))])
})
