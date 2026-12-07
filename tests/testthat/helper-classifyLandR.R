# 3x3 landscape: pixel groups 1-3 (cells 1-3, 4-6, 7-8), cell 9 is non-forest (pixel group 0).
# Ecoregion factor levels are c("E2", "E1"), so the codes (1, 2) differ from the labels and from
# alphabetical order. speciesEcoregion maxANPP gives site quality by hand:
#   Pice_mar ceiling 100: E1 100 -> high, E2 60 -> med
#   Pinu_con ceiling 80:  E1 80 -> high, E2 20 -> low (0.25)
# Pixel group 2 holds two Pice_mar cohorts with the same B (400): E1 (high), listed first, and
# E2 (med). binSiteQuality() merges on speciesCode then ecoregionGroup, which sorts a factor by
# its integer codes, so in the binned table E2 (code 1) comes before E1 (code 2): the first
# maximum is E2/med, not the first row of cohortData (E1/high) and not alphabetical (E1).
toyLandR <- function() {
  eco <- function(x) factor(x, levels = c("E2", "E1"))
  cohortData <- data.table::data.table(
    pixelGroup = c(1L, 1L, 2L, 2L, 3L, 3L),
    speciesCode = c("Pice_mar", "Pinu_con", "Pice_mar", "Pice_mar", "Pinu_con", "Pice_mar"),
    ecoregionGroup = eco(c("E1", "E1", "E1", "E2", "E2", "E2")),
    age = c(80L, 60L, 90L, 90L, 40L, 30L),
    B = c(500L, 300L, 400L, 400L, 200L, 100L))
  speciesEcoregion <- data.table::data.table(
    speciesCode = c("Pice_mar", "Pice_mar", "Pinu_con", "Pinu_con"),
    ecoregionGroup = eco(c("E1", "E2", "E1", "E2")),
    maxANPP = c(100, 60, 80, 20))
  pgm <- terra::rast(nrows = 3, ncols = 3, vals = c(1, 1, 1, 2, 2, 2, 3, 3, 0))
  names(pgm) <- "pixelGroup"
  lead <- c("Pice_mar", "Pinu_con", "Pice_mar", "Pice_mar", "Pice_mar", "Pice_mar",
            "Pinu_con", "Pice_mar", NA)
  inventory <- data.table::data.table(
    pixelIndex = 1:9, standID = 1:9, year = 2020L, age = c(80, 60, 80, 90, 90, 90, 40, 30, NA),
    yearsSinceDisturbance = NA_integer_, leadingSpecies = lead,
    stratum = NA_character_, curveID = NA_character_, volume = seq(10, 90, by = 10))
  expectedKeys <- c("Pice_mar|high|E1",  # pg 1, Pice_mar
                    "Pinu_con|high|E1",  # pg 1, Pinu_con
                    "Pice_mar|high|E1",  # pg 1
                    "Pice_mar|med|E2",   # pg 2, B tie: first in the binned table (E2)
                    "Pice_mar|med|E2",
                    "Pice_mar|med|E2",
                    "Pinu_con|low|E2",   # pg 3
                    "Pice_mar|med|E2",   # pg 3
                    NA_character_)       # non-forest
  list(inventory = inventory, cohortData = cohortData, speciesEcoregion = speciesEcoregion,
       pixelGroupMap = pgm, expectedKeys = expectedKeys)
}
