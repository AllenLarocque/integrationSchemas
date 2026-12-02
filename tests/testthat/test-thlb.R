tmpl <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4)

test_that("valid THLB passes", {
  r <- terra::rast(tmpl)
  terra::values(r) <- rep_len(c(0, 0.5, 1, NA), 16)
  expect_identical(validateThlb(r, tmpl), r)
})

test_that("invalid THLB stops", {
  r <- terra::rast(tmpl); terra::values(r) <- 1.2
  expect_error(validateThlb(r, tmpl), "\\[0, 1\\]")
  r <- terra::rast(tmpl); terra::values(r) <- -0.1
  expect_error(validateThlb(r, tmpl), "\\[0, 1\\]")
  r2 <- c(terra::rast(tmpl), terra::rast(tmpl))
  terra::values(r2) <- 1
  expect_error(validateThlb(r2, tmpl), "one layer")
  r3 <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 8, ymin = 0, ymax = 4)
  terra::values(r3) <- 1
  expect_error(validateThlb(r3, tmpl), "geometry")
  r4 <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 4, ymin = 0, ymax = 4)
  terra::values(r4) <- 1
  expect_error(validateThlb(r4, tmpl), "geometry")
  expect_error(validateThlb(1, tmpl), "SpatRaster")
})

test_that("empty raster and bad template stop", {
  expect_error(validateThlb(terra::rast(tmpl), tmpl), "thlb.*no values")
  r <- terra::rast(tmpl); terra::values(r) <- 1
  expect_error(validateThlb(r, 1), "template.*SpatRaster")
})
