test_that("fallback order and actions", {
  av <- c("Pice_mar|low|E1", "Pice_mar|high|E2", "Pinu_con|med|E1")
  expect_equal(curveFallbacksLandR("Pice_mar|med|E1", av)[1], "Pice_mar|low|E1")
  r <- resolveCurves(c("Pice_mar|med|E1", "Abie_las|med|E1"), area = c(10, 5), available = av)
  expect_equal(r$usedCurveID, c("Pice_mar|low|E1", "Pinu_con|med|E1"))
  expect_equal(r$reason, c("site quality", "generic"))
  expect_error(resolveCurves("Abie_las|med|E1", 5, av, action = "stop"), "Abie_las\\|med\\|E1")
  expect_true(is.na(resolveCurves("Abie_las|med|E1", 5, av, action = "skip")$usedCurveID))
  expect_equal(nrow(resolveCurves(av[1], 1, av)), 0L)
})
test_that("candidates go site quality, ecoregion, species", {
  av <- c("Pice_mar|high|E2", "Pice_mar|med|E3", "Pice_mar|med|E2", "Pice_mar|low|E4", "Pinu_con|med|E1")
  f <- curveFallbacksLandR("Pice_mar|med|E1", av)
  expect_equal(as.vector(f), c("Pice_mar|low|E1", "Pice_mar|high|E1",
                               "Pice_mar|med|E2", "Pice_mar|med|E3",
                               "Pice_mar|high|E2", "Pice_mar|low|E4"))
  expect_equal(attr(f, "reason"), c("site quality", "site quality", "ecoregion", "ecoregion",
                                    "species", "species"))
  expect_equal(curveFallbacksLandR("Pice_mar|low|E1", av)[1:2], c("Pice_mar|med|E1", "Pice_mar|high|E1"))
  r <- resolveCurves("Pice_mar|med|E1", 3, av)
  expect_equal(c(r$usedCurveID, r$reason), c("Pice_mar|med|E2", "ecoregion"))
  r <- resolveCurves("Pice_mar|med|E1", 3, c("Pice_mar|high|E2", "Pinu_con|med|E1"))
  expect_equal(c(r$usedCurveID, r$reason), c("Pice_mar|high|E2", "species"))
})
test_that("generic takes the available curve with the most requested area", {
  av <- c("A|med|E1", "B|med|E1")
  r <- resolveCurves(c("B|med|E1", "B|med|E1", "A|med|E1", "C|low|E9"), c(1, 1, 5, 2), av)
  expect_equal(r$curveID, "C|low|E9")
  expect_equal(r$usedCurveID, "A|med|E1")   # A has area 5, B has 2
  expect_equal(r$reason, "generic")
  expect_equal(r$area, 2)
})
test_that("stop lists every missing ID with its area; duplicates are summed", {
  av <- "A|med|E1"
  expect_error(resolveCurves(c("X|med|E1", "Y|med|E1", "X|med|E1"), c(1, 2, 3), av, action = "stop"),
               "X\\|med\\|E1 \\(area 4\\).*Y\\|med\\|E1 \\(area 2\\)")
  r <- resolveCurves(c("X|med|E1", "X|med|E1"), c(1, 3), av, action = "skip")
  expect_equal(r$area, 4); expect_equal(r$reason, "skipped")
})
test_that("a custom fallbacks function is used", {
  r <- resolveCurves("X", 1, c("A", "B"), fallbacks = function(id, available) "B")
  expect_equal(c(r$usedCurveID, r$reason), c("B", "fallback"))
})
test_that("inputs are checked", {
  av <- c("A|med|E1", "B|med|E1")
  expect_error(resolveCurves("X", 1, c(av, NA)), "available")
  expect_error(resolveCurves("X", 1, c(av, "")), "available")
  expect_error(resolveCurves("X", 1, c(av, "  ")), "available")
  expect_error(resolveCurves("X", -1, av), "area")
  expect_error(resolveCurves("X", Inf, av), "area")
  expect_error(resolveCurves("X", NA_real_, av), "area")
  expect_error(resolveCurves("X", "1", av), "area")
  expect_error(resolveCurves(c("X", "Y"), c(1, 2, 3), av), "area")
  expect_error(resolveCurves("X", 1, av, fallbacks = "f"), "fallbacks")
  expect_error(resolveCurves("X", 1, av, fallbacks = function(id, available) 1L), "fallbacks")
  expect_error(resolveCurves("X", 1, av, fallbacks = function(id, available) NULL), "fallbacks")
  # checks apply even when nothing is missing
  expect_error(resolveCurves("A|med|E1", -1, av), "area")
  # valid zero area and plan-1 results unchanged
  expect_equal(resolveCurves("X|med|E1", 0, av)$area, 0)
})
test_that("area is validated before recycling, also with no curve IDs", {
  av <- "A|med|E1"
  expect_error(resolveCurves(character(0), -1, av), "area")
  expect_error(resolveCurves(character(0), Inf, av), "area")
  expect_error(resolveCurves(character(0), NA_real_, av), "area")
  expect_equal(nrow(resolveCurves(character(0), 1, av)), 0L)
})
