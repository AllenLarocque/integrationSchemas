#' LandR stand classification
#'
#' The rule that names a stand's yield curve from LandR's cohorts: the curve
#' ID is `speciesCode|siteQuality|ecoregion` of the leading species' largest
#' cohort in the stand's pixel group. It is the rule `biomass_ws3Harvest` and
#' `biomass_yieldTablesWS3` use for their development type keys, kept here so
#' every consumer of a stand inventory builds the same keys.
#'
#' `classifyStandsLandR()` follows `biomass_ws3Harvest`'s inventory path step
#' for step: `speciesMaxANPP` is the maximum `maxANPP` by species over
#' `speciesEcoregion`; the cohorts are binned with `binSiteQuality()`; per
#' pixel group and species the row with the largest `B` of the *binned* table
#' is taken (the first one, in the binned table's row order, on a tie); each
#' inventory pixel takes the row of its `leadingSpecies` in its pixel group
#' (from `pixelGroupMap`).
#'
#' @param cohortData A `data.table` of LandR cohorts with columns `pixelGroup`,
#'   `speciesCode`, `ecoregionGroup` and `B`.
#' @param speciesEcoregion A `data.table` with columns `speciesCode`,
#'   `ecoregionGroup` and `maxANPP`.
#' @param speciesMaxANPP A `data.table` with columns `speciesCode` and
#'   `globalMaxANPP`, the species' ceiling `maxANPP`.
#' @param bins Two increasing ratio thresholds: a cohort whose local `maxANPP`
#'   is below `bins[1]` of the species' ceiling is `"low"`, below `bins[2]`
#'   `"med"`, otherwise `"high"`. Cohorts whose ecoregion is not in
#'   `speciesEcoregion` are `"low"`, with a warning.
#' @return `binSiteQuality()`: `cohortData` (a copy) with a character column
#'   `site_quality`, in the row order the merges give.
#' @importFrom data.table copy fcase
#' @export
#' @rdname classifyLandR
binSiteQuality <- function(cohortData, speciesEcoregion, speciesMaxANPP,
                           bins = c(0.33, 0.67)) {
  cd <- copy(cohortData)

  # join local maxANPP from speciesEcoregion
  cd <- merge(cd, speciesEcoregion[, .(speciesCode, ecoregionGroup, maxANPP)],
              by = c("speciesCode", "ecoregionGroup"), all.x = TRUE)

  # identify unmatched rows before any imputation
  cd[, .missing_eco := is.na(maxANPP)]

  # warn on unmatched rows and assign fallback for ratio computation
  n_missing <- sum(cd$.missing_eco)
  if (n_missing > 0) {
    warning("binSiteQuality: ", n_missing,
            " cohorts have unrecognised ecoregion \u2014 assigned 'low'")
    cd[(.missing_eco), maxANPP := 0]
  }

  # join species-level ceiling maxANPP
  cd <- merge(cd, speciesMaxANPP[, .(speciesCode, globalMaxANPP)],
              by = "speciesCode", all.x = TRUE)
  cd[is.na(globalMaxANPP), globalMaxANPP := 1]  # avoid div/0

  cd[, ratio := maxANPP / globalMaxANPP]
  cd[, site_quality := fcase(
    ratio < bins[1], "low",
    ratio < bins[2], "med",
    default         = "high"
  )]

  # overwrite with "low" for missing-ecoregion rows regardless of bins
  cd[(.missing_eco), site_quality := "low"]

  cd[, c("maxANPP", "globalMaxANPP", "ratio", ".missing_eco") := NULL]
  cd[]
}

#' @param speciesCode,siteQuality,ecoregion Vectors of equal length (or
#'   length one); `ecoregion` may be a factor, whose labels are used.
#' @return `landrCurveKey()`: character, `speciesCode|siteQuality|ecoregion`.
#'   Stops on `NA`. The vectorised form of `devTypeTupleKey()` in
#'   `biomass_ws3Harvest`, with identical strings.
#' @export
#' @rdname classifyLandR
landrCurveKey <- function(speciesCode, siteQuality, ecoregion) {
  if (anyNA(speciesCode) || anyNA(siteQuality) || anyNA(ecoregion)) {
    stop("landrCurveKey: speciesCode, siteQuality and ecoregion must not contain NA")
  }
  paste(speciesCode, siteQuality, ecoregion, sep = "|")
}

#' @param standInventory A stand inventory `data.table` (see
#'   [standInventoryColumns()]); needs `pixelIndex` and `leadingSpecies`.
#' @param pixelGroupMap A `SpatRaster` of pixel groups; `pixelIndex` indexes
#'   its cells.
#' @return `classifyStandsLandR()`: `standInventory` (a copy) with `stratum`
#'   and `curveID` filled with the same character keys, `NA` where
#'   `leadingSpecies` or `age` is `NA` (as the planner leaves such pixels out); other columns are untouched. It is validated
#'   with [validateStandInventory()]. Stops when a pixel with a leading species
#'   has no pixel group (`NA` or 0) or no cohort of that species in its pixel
#'   group.
#' @export
#' @rdname classifyLandR
classifyStandsLandR <- function(standInventory, cohortData, speciesEcoregion,
                                pixelGroupMap, bins = c(0.33, 0.67)) {
  if (!data.table::is.data.table(standInventory)) stop("standInventory must be a data.table")
  if (!data.table::is.data.table(cohortData)) stop("cohortData must be a data.table")
  if (!inherits(pixelGroupMap, "SpatRaster")) stop("pixelGroupMap must be a SpatRaster")
  need <- setdiff(c("pixelGroup", "speciesCode", "ecoregionGroup", "B"), names(cohortData))
  if (length(need)) stop("cohortData is missing column(s): ", paste(need, collapse = ", "))
  need <- setdiff(c("pixelIndex", "leadingSpecies"), names(standInventory))
  if (length(need)) stop("standInventory is missing column(s): ", paste(need, collapse = ", "))

  inv <- data.table::copy(standInventory)
  key <- rep(NA_character_, nrow(inv))
  lead <- as.character(inv$leadingSpecies)
  # as ws3's inventoryPixels(): pixels with NA age or NA leadingSpecies are not classified
  has <- which(!is.na(lead) & if ("age" %in% names(inv)) !is.na(inv$age) else TRUE)
  if (length(has)) {
    nCells <- terra::ncell(pixelGroupMap)
    pix <- inv$pixelIndex[has]
    if (anyNA(pix) || any(pix < 1L | pix > nCells)) {
      stop("standInventory: pixelIndex outside 1..", nCells, " (the cells of pixelGroupMap)")
    }

    # 1. site quality, with the species' ceiling maxANPP over all ecoregions
    speciesMaxANPP <- speciesEcoregion[, list(globalMaxANPP = max(maxANPP, na.rm = TRUE)),
                                       by = speciesCode]
    cd <- binSiteQuality(cohortData, speciesEcoregion, speciesMaxANPP, bins = bins)

    # 2. per pixel group and species, the largest cohort of the binned table (first on a tie)
    top <- cd[cd[, .I[which.max(B)], by = list(pixelGroup, speciesCode)]$V1]

    # 3. each pixel's leading species in its pixel group
    pg <- terra::values(pixelGroupMap, mat = FALSE)[pix]
    noGroup <- is.na(pg) | pg == 0
    if (any(noGroup)) {
      stop("standInventory: ", sum(noGroup), " pixel(s) with a leadingSpecies have no pixel ",
           "group in pixelGroupMap (NA or 0), e.g. pixelIndex ",
           paste(utils::head(pix[noGroup], 5), collapse = ", "))
    }
    look <- data.table::data.table(pixelGroup = as.integer(pg), speciesCode = lead[has])
    topRow <- top[look, on = c("pixelGroup", "speciesCode"), which = TRUE]
    if (anyNA(topRow)) {
      stop("standInventory: ", sum(is.na(topRow)), " pixel(s) have no cohort of their ",
           "leadingSpecies in their pixel group (cohortData), e.g. pixelIndex ",
           paste(utils::head(pix[is.na(topRow)], 5), collapse = ", "))
    }
    key[has] <- landrCurveKey(lead[has], top$site_quality[topRow], top$ecoregionGroup[topRow])
  }
  data.table::set(inv, j = "stratum", value = key)
  data.table::set(inv, j = "curveID", value = key)
  validateStandInventory(inv)
  inv[]
}

utils::globalVariables(c(".", ":=", ".missing_eco", "maxANPP", "globalMaxANPP", "ratio", "site_quality",
                         "speciesCode", "ecoregionGroup", "B", "pixelGroup", ".I", "V1"))
