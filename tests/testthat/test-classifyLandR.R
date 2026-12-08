test_that("keys match ws3's inventory path on a toy landscape", {
  toy <- toyLandR()
  cdBefore <- data.table::copy(toy$cohortData)
  inv <- classifyStandsLandR(toy$inventory, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap)
  expect_equal(inv$curveID, toy$expectedKeys)   # computed by hand in the helper, tie included
  expect_identical(inv$stratum, inv$curveID)
  expect_type(inv$curveID, "character")
  expect_true(all(is.na(inv$curveID[is.na(inv$leadingSpecies)])))
  expect_false(any(grepl("^[0-9]+$", sub(".*\\|", "", na.omit(inv$curveID)))))  # labels, not codes
  expect_equal(inv[, setdiff(names(inv), c("stratum", "curveID")), with = FALSE],
               toy$inventory[, setdiff(names(toy$inventory), c("stratum", "curveID")), with = FALSE])
  expect_equal(toy$cohortData, cdBefore)        # inputs not modified
  expect_true(all(is.na(toy$inventory$curveID)))
})
test_that("the B tie is decided by the binned table's order, not cohortData's", {
  toy <- toyLandR()
  # in cohortData the E1 (high) cohort comes first; the rule still gives E2 (med)
  expect_equal(toy$cohortData[pixelGroup == 2L, as.character(ecoregionGroup)], c("E1", "E2"))
  inv <- classifyStandsLandR(toy$inventory, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap)
  expect_equal(inv$curveID[4], "Pice_mar|med|E2")
})
test_that("classifyStandsLandR stops on pixels it cannot classify", {
  toy <- toyLandR()
  bad <- data.table::copy(toy$inventory)
  bad[9, `:=`(leadingSpecies = "Pice_mar", age = 50)]   # pixel group 0
  expect_error(classifyStandsLandR(bad, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap),
               "no pixel group")
  bad <- data.table::copy(toy$inventory)
  bad[4, leadingSpecies := "Pinu_con"]   # no Pinu_con in pixel group 2
  expect_error(classifyStandsLandR(bad, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap),
               "no cohort of their leadingSpecies")
})
test_that("landrCurveKey is vectorised, uses factor labels and stops on NA", {
  f <- factor(c("E2", "E1"), levels = c("E2", "E1"))
  expect_equal(landrCurveKey(c("a", "b"), c("low", "high"), f), c("a|low|E2", "b|high|E1"))
  expect_error(landrCurveKey("a", NA, "E1"), "NA")
})
test_that("binSiteQuality is the module's function", {
  skip_if_not(dir.exists(ws3 <- "../../../biomass_ws3Harvest/R"))
  env <- new.env(); sys.source(file.path(ws3, "siteQuality.R"), env)
  expect_identical(deparse(body(env$binSiteQuality)), deparse(body(binSiteQuality)))
  expect_identical(deparse(formals(env$binSiteQuality)), deparse(formals(binSiteQuality)))
})
test_that("landrCurveKey equals the module's devTypeTupleKey", {
  skip_if_not(dir.exists(ws3 <- "../../../biomass_ws3Harvest/R"))
  env <- new.env(); sys.source(file.path(ws3, "devTypeKey.R"), env)
  f <- factor("E2", levels = c("E2", "E1"))
  expect_identical(landrCurveKey("a", "low", f), env$devTypeTupleKey("a", "low", f))
})
test_that("user columns named like internal temporaries are untouched", {
  toy <- toyLandR()
  inv0 <- data.table::copy(toy$inventory)
  inv0[, `:=`(key = "mine", topRow = 99L, look = "x", has = TRUE, pix = 0L)]
  cd <- data.table::copy(toy$cohortData)
  cd[, `:=`(topRow = 7L, key = "c")]
  inv <- classifyStandsLandR(inv0, cd, toy$speciesEcoregion, toy$pixelGroupMap)
  expect_equal(inv$curveID, toy$expectedKeys)
  expect_identical(inv$stratum, inv$curveID)
  for (nm in c("key", "topRow", "look", "has", "pix")) expect_identical(inv[[nm]], inv0[[nm]])
})
test_that("pixels with NA age or NA leadingSpecies are left out; others still stop", {
  toy <- toyLandR()
  inv0 <- data.table::copy(toy$inventory)
  inv0[9, leadingSpecies := "Pice_mar"]   # pixel group 0 but age NA: not classified, no error
  inv <- classifyStandsLandR(inv0, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap)
  expect_equal(inv$curveID, toy$expectedKeys)
  inv0[9, age := 50]                      # age present, no pixel group: stops, with the index
  expect_error(classifyStandsLandR(inv0, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap),
               "no pixel group.*pixelIndex 9")
  inv1 <- data.table::copy(toy$inventory)
  inv1[4, leadingSpecies := "Pinu_con"]   # no cohort of the species in pixel group 2
  expect_error(classifyStandsLandR(inv1, toy$cohortData, toy$speciesEcoregion, toy$pixelGroupMap),
               "no cohort of their leadingSpecies.*pixelIndex 4")
  inv1[4, age := NA_real_]                # NA age: left out instead
  expect_equal(classifyStandsLandR(inv1, toy$cohortData, toy$speciesEcoregion,
                                   toy$pixelGroupMap)$curveID[4], NA_character_)
})
