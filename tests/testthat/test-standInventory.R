mk <- function() {
  data.table::data.table(
    pixelIndex = 1:3, standID = c(1L, 1L, 2L), year = 2020L,
    age = c(10, 20, NA), yearsSinceDisturbance = c(NA, 0L, 5L),
    leadingSpecies = c("Pice_mar", NA, "Pinu_ban"),
    stratum = c("a", "b", NA), curveID = c(NA, "c1", "c2"),
    volume = c(100, NA, 0)
  )
}

# a data.table whose column `nm` is a one-column matrix (bypasses data.table's
# own column splitting by editing the underlying list)
withMatrix <- function(nm) {
  x <- mk()
  l <- unclass(x)
  l[[nm]] <- matrix(c(1, 2, 3), ncol = 1)
  attr(l, ".internal.selfref") <- NULL
  data.table::setattr(l, "class", c("data.table", "data.frame"))
  data.table::setalloccol(l)
}

test_that("columns and empty table", {
  expect_identical(
    standInventoryColumns(),
    c(pixelIndex = "integer", standID = "integer", year = "integer",
      age = "numeric", yearsSinceDisturbance = "integer",
      leadingSpecies = "character", stratum = "character",
      curveID = "character", volume = "numeric"))
  e <- newStandInventory()
  expect_equal(nrow(e), 0L)
  expect_named(e, names(standInventoryColumns()))
  expect_invisible(validateStandInventory(e))
})

test_that("valid tables pass, extra columns allowed", {
  x <- mk()
  expect_identical(validateStandInventory(x), x)
  x[, myCol := "z"]
  expect_silent(validateStandInventory(x))
})

test_that("rules are enforced", {
  x <- mk(); x[, volume := NULL]
  expect_error(validateStandInventory(x), "volume")
  x <- mk(); x[, age := as.character(age)]
  expect_error(validateStandInventory(x), "age.*numeric")
  x <- mk(); x[, pixelIndex := c(1L, 1L, 2L)]
  expect_error(validateStandInventory(x), "pixelIndex.*duplicate")
  x <- mk(); x[1, pixelIndex := NA_integer_]
  expect_error(validateStandInventory(x), "pixelIndex.*NA")
  x <- mk(); x[1, standID := NA_integer_]
  expect_error(validateStandInventory(x), "standID.*NA")
  x <- mk(); x[1, pixelIndex := 0L]
  expect_error(validateStandInventory(x), "pixelIndex.*>= 1")
  x <- mk(); x[2, year := 2021L]
  expect_error(validateStandInventory(x), "year.*one")
  x <- mk(); x[1, age := -1]
  expect_error(validateStandInventory(x), "age.*negative")
  x <- mk(); x[1, yearsSinceDisturbance := -1L]
  expect_error(validateStandInventory(x), "yearsSinceDisturbance.*negative")
  x <- mk(); x[, yearsSinceDisturbance := c(1, 2, 3)]
  expect_error(validateStandInventory(x), "yearsSinceDisturbance.*integer")
  x <- mk(); x[, yearsSinceDisturbance := NULL]
  expect_error(validateStandInventory(x), "missing.*yearsSinceDisturbance")
  x <- mk(); x[, yearsSinceDisturbance := NA_integer_]
  expect_silent(validateStandInventory(x))
  x <- mk(); x[, yearsSinceDisturbance := c(0L, 0L, 5L)]
  expect_silent(validateStandInventory(x))
  x <- mk(); x[1, volume := -1]
  expect_error(validateStandInventory(x), "volume.*negative")
  expect_error(validateStandInventory(data.frame(pixelIndex = 1L)), "data.table")
})

test_that("pixelIndex is checked against the template", {
  tmpl <- terra::rast(nrows = 1, ncols = 3)
  expect_silent(validateStandInventory(mk(), template = tmpl))
  x <- mk(); x[3, pixelIndex := 4L]
  expect_error(validateStandInventory(x, template = tmpl), "pixelIndex.*ncell")
})

test_that("duplicate shared columns, matrix columns, NA year, bad template", {
  x <- mk(); x <- cbind(x, pixelIndex = 4:6)
  expect_error(validateStandInventory(x), "pixelIndex.*duplicated|duplicated.*pixelIndex")
  x <- withMatrix("age")
  expect_error(validateStandInventory(x), "age.*one-dimensional")
  x <- withMatrix("volume")
  expect_error(validateStandInventory(x), "volume.*one-dimensional")
  x <- mk(); x[, year := c(2020L, NA, 2020L)]
  expect_error(validateStandInventory(x), "year.*NA")
  expect_error(validateStandInventory(mk(), template = 1), "template.*SpatRaster")
})

test_that("an extra column named NA does not trip the duplicate check", {
  l <- unclass(mk())
  l$extra <- 1
  attr(l, ".internal.selfref") <- NULL
  nm <- names(l); nm[10] <- NA_character_
  attr(l, "names") <- nm
  data.table::setattr(l, "class", c("data.table", "data.frame"))
  x <- data.table::setalloccol(l)
  expect_true(anyNA(names(x)))
  expect_silent(validateStandInventory(x))
})
