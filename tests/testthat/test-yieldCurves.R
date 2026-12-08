test_that("a valid table passes and extra columns are allowed", {
  x <- toyYieldCurves()
  expect_invisible(validateYieldCurves(x))
})

test_that("rules", {
  x <- toyYieldCurves()
  expect_error(validateYieldCurves(data.table::copy(x)[, age := as.numeric(age)]),
               "age must be of class integer")
  expect_error(validateYieldCurves(rbind(x, x[1])), "duplicate .*curveID, age")
  expect_error(validateYieldCurves(data.table::copy(x)[1, volume := NA]),
               "volume must not contain NA")
  expect_error(validateYieldCurves(data.table::copy(x)[1, volume := -1]),
               "volume must not be negative")
  expect_error(validateYieldCurves(data.table::copy(x)[1, age := -1L]),
               "age must not be negative")
  expect_error(validateYieldCurves(data.table::copy(x)[1, native := "carbon"]),
               "native must be one of")
  expect_error(validateYieldCurves(data.table::copy(x)[1, volumeBasis := "nett"]),
               "volumeBasis must be one of")
  expect_error(validateYieldCurves(data.table::copy(x)[1, source := "other"]),
               "one source per curveID")
  expect_equal(names(newYieldCurves()), names(yieldCurvesColumns()))
})

test_that("NA is allowed in biomass and volumeTotal only", {
  x <- toyYieldCurves()
  expect_invisible(validateYieldCurves(data.table::copy(x)[1, volumeTotal := NA_real_]))
  expect_error(validateYieldCurves(data.table::copy(x)[1, curveID := NA]),
               "curveID must not contain NA")
  expect_error(validateYieldCurves(data.table::copy(x)[1, volumeTotal := -2]),
               "volumeTotal must not be negative")
  expect_invisible(validateYieldCurves(newYieldCurves()))
  expect_error(validateYieldCurves(data.frame()), "data.table")
})

test_that("non-finite values and blank curveID are rejected", {
  x <- toyYieldCurves()
  bad <- function(col, val) validateYieldCurves(data.table::copy(x)[1, (col) := val])
  expect_error(bad("volume", Inf), "volume must be finite")
  expect_error(bad("volume", NaN), "volume must be finite")
  expect_error(bad("biomass", Inf), "biomass must be finite")
  expect_error(bad("volumeTotal", NaN), "volumeTotal must be finite")
  expect_error(bad("curveID", ""), "curveID must not be empty")
  expect_error(bad("curveID", "  "), "curveID must not be empty")
  expect_invisible(bad("biomass", NA_real_))
})
