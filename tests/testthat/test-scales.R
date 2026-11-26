test_that("islemap_palette returns the anchor tables", {
  for (nm in c("topography", "bathymetry", "ice", "topobathy")) {
    pal <- islemap_palette(nm)
    expect_named(pal, c("value", "color"))
    expect_false(is.unsorted(pal$value, strictly = TRUE))
  }
  expect_length(islemap_palette("topography", n = 7), 7)
  expect_error(islemap_palette("rainbow"))
})

test_that("topobathy switches from blue to green at the coast", {
  pal <- islemap_palette("topobathy")
  expect_identical(pal$color[pal$value == 0], "#D6F1FA")
  expect_identical(pal$color[pal$value == 1], "#6FA86A")
})

test_that("scales map anchor values to the anchor colours", {
  pal <- islemap_palette("bathymetry")
  sc <- scale_fill_bathymetry()
  sc$train(range(pal$value))
  expect_identical(toupper(sc$map(pal$value)), pal$color)
  expect_identical(sc$aesthetics[1], "fill")
})

test_that("custom limits keep colours attached to values", {
  pal <- islemap_palette("topography")
  sc <- scale_fill_topography(limits = c(0, 2000))
  sc$train(c(0, 2000))
  expect_identical(toupper(sc$map(c(0, 1000, 2000))),
                   pal$color[match(c(0, 1000, 2000), pal$value)])
  # out of range values are squished to the end colours
  expect_identical(toupper(sc$map(5000)), pal$color[pal$value == 2000])
})

test_that("colour and color variants exist and use colour", {
  expect_identical(scale_color_topography, scale_colour_topography)
  expect_identical(scale_colour_bathymetry()$aesthetics[1], "colour")
  expect_identical(scale_color_ice()$aesthetics[1], "colour")
  expect_identical(scale_fill_topobathy()$aesthetics[1], "fill")
})

test_that("NA values are transparent", {
  sc <- scale_fill_topography()
  sc$train(c(-1500, 9000))
  expect_true(is.na(sc$map(NA_real_)))
})

test_that("invalid limits are rejected", {
  expect_error(scale_fill_ice(limits = c(10, 0)), "increasing")
})
