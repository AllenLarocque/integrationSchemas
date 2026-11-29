tmpl <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4)

mkZones <- function(...) {
  lyrs <- list(...)
  do.call(c, lapply(names(lyrs), function(n) {
    r <- terra::rast(tmpl); terra::values(r) <- lyrs[[n]]; names(r) <- n; r
  }))
}

rule <- function(ruleID, zoneLayer, type, category = "protected", minAge = NA_real_,
                 maxShare = NA_real_, belowAge = NA_real_, source = "cat") {
  data.table::data.table(ruleID = ruleID, zoneLayer = zoneLayer, type = type,
                         category = category, minAge = minAge, maxShare = maxShare,
                         belowAge = belowAge, source = source)
}

goodZones <- function() {
  mkZones(park = rep_len(c(1, NA), 16), vqo_PR = rep_len(c(NA, 1), 16))
}
goodRules <- function() {
  rbind(rule("r1", "park", "noHarvest"),
        rule("r2", "vqo_PR", "maxShareBelowAge", category = "visual",
             maxShare = 0.1, belowAge = 18))
}
good <- function() newHarvestConstraints(goodZones(), goodRules())

test_that("registry and columns are as specified", {
  reg <- harvestConstraintTypes()
  expect_identical(reg$type, c("noHarvest", "minAge", "maxShareBelowAge"))
  expect_identical(reg$class, c("pixel", "pixel", "zone"))
  expect_identical(reg$params, list(character(0), "minAge", c("maxShare", "belowAge")))
  expect_identical(names(harvestConstraintRuleColumns()),
                   c("ruleID", "zoneLayer", "type", "category", "minAge",
                     "maxShare", "belowAge", "source"))
})

test_that("empty and valid examples pass", {
  x <- newHarvestConstraints()
  expect_identical(validateHarvestConstraints(x), x)
  expect_identical(nrow(x$rules), 0L)
  expect_identical(validateHarvestConstraints(x, tmpl), x)
  g <- good()
  expect_identical(validateHarvestConstraints(g, tmpl), g)
  g$rules <- rbind(g$rules, rule("r3", "park", "minAge", minAge = 80))
  expect_silent(validateHarvestConstraints(g, tmpl))
})

test_that("extra column does not fail", {
  g <- good()
  g$rules[, maxDistance_m := 100]
  expect_silent(validateHarvestConstraints(g, tmpl))
})

test_that("rule problems stop with a naming message", {
  chk <- function(mod, msg) {
    g <- good(); mod(g)
    expect_error(validateHarvestConstraints(g, tmpl), msg)
  }
  chk(function(g) g$rules[1, type := "bogus"], "type")
  chk(function(g) g$rules[2, ruleID := "r1"], "ruleID.*duplicate")
  chk(function(g) g$rules[1, ruleID := ""], "ruleID")
  chk(function(g) g$rules[1, category := ""], "category")
  chk(function(g) g$rules[1, minAge := 50], "minAge")
  chk(function(g) g$rules[2, maxShare := 0], "maxShare")
  chk(function(g) g$rules[2, maxShare := 1.5], "maxShare")
  chk(function(g) g$rules[2, belowAge := NA_real_], "belowAge")
  chk(function(g) g$rules[2, belowAge := Inf], "belowAge")
  chk(function(g) g$rules[2, minAge := 5], "minAge")
  chk(function(g) g$rules[1, zoneLayer := "nowhere"], "nowhere")
  chk(function(g) g$rules[1, source := ""], "source")
  chk(function(g) g$rules[1, source := NA_character_], "source")
  chk(function(g) g$rules[2, zoneLayer := "park"], "vqo_PR")
  chk(function(g) g$rules[, maxShare := NULL], "maxShare")
})

test_that("zone problems stop", {
  g <- good()
  g$zones <- c(goodZones(), mkZones(park = 1))
  expect_error(validateHarvestConstraints(g, tmpl), "duplicate.*layer")
  g <- good(); g$zones <- mkZones(park = rep_len(c(1, 2), 16), vqo_PR = 1)
  expect_error(validateHarvestConstraints(g, tmpl), "park.*1 or NA")
  r <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 8, ymin = 0, ymax = 4)
  terra::values(r) <- 1
  r2 <- r; names(r) <- "park"; names(r2) <- "vqo_PR"
  g <- good(); g$zones <- c(r, r2)
  expect_error(validateHarvestConstraints(g, tmpl), "geometry")
  expect_error(validateHarvestConstraints(good()), "template")
  g <- newHarvestConstraints(NULL, goodRules())
  expect_error(validateHarvestConstraints(g, tmpl), "zones")
  g <- newHarvestConstraints(goodZones(), NULL)
  expect_error(validateHarvestConstraints(g, tmpl), "no rules")
  expect_error(validateHarvestConstraints(list(zones = NULL), tmpl), "rules")
  expect_error(validateHarvestConstraints(good(), 1), "template.*SpatRaster")
})
