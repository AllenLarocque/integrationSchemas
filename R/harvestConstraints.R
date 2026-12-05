# Value domain of each known parameter column; a parameter without an entry is
# only required to be numeric (and non-NA where its type needs it).
.harvestConstraintParamDomains <- list(
  minAge = list(lower = 0, lowerOpen = TRUE, upper = Inf, upperClosed = TRUE,
                finite = TRUE, label = "(0, Inf)"),
  maxShare = list(lower = 0, lowerOpen = TRUE, upper = 1, upperClosed = TRUE,
                  finite = FALSE, label = "(0, 1]"),
  belowAge = list(lower = 0, lowerOpen = TRUE, upper = Inf, upperClosed = TRUE,
                  finite = TRUE, label = "(0, Inf)"),
  rotationAge = list(lower = 0, lowerOpen = TRUE, upper = Inf, upperClosed = TRUE,
                     finite = TRUE, label = "(0, Inf)")
)

#' Harvest constraints schema
#'
#' Harvest constraints are a list with two elements: `zones`, a multi-layer
#' `SpatRaster` on the template grid with one uniquely named layer per zone
#' (value 1 inside the zone, `NA` outside), and `rules`, a `data.table` with
#' one row per rule (a zone may have several rules). The rule types, and the
#' parameter columns each one uses, are listed in a registry.
#'
#' @return `harvestConstraintTypes()`: the registry, a `data.table` with
#'   columns `type`, `class` (`"pixel"` or `"zone"`), `params` (a list column
#'   of the parameter column names the type uses) and `description`.
#'   A new rule type is one more row, plus its parameter columns.
#' @export
#' @rdname harvestConstraints
harvestConstraintTypes <- function() {
  data.table::data.table(
    type = c("noHarvest", "minAge", "maxShareBelowAge", "rotation"),
    class = c("pixel", "pixel", "zone", "zone"),
    params = list(character(0), "minAge", c("maxShare", "belowAge"), "rotationAge"),
    description = c(
      "No harvest in the zone.",
      "Pixels in the zone younger than minAge (years) are not harvested.",
      "At most maxShare of the zone may be younger than belowAge (years).",
      paste("The zone is harvested on a rotation of rotationAge (years),",
            "e.g. a conditional-harvest wildlife range.")
    )
  )
}

#' @return `harvestConstraintRuleColumns()`: a named character vector of the
#'   rule table's column classes. Columns beyond these are allowed.
#' @export
#' @rdname harvestConstraints
harvestConstraintRuleColumns <- function() {
  c(ruleID = "character", zoneLayer = "character", type = "character",
    category = "character", minAge = "numeric", maxShare = "numeric",
    belowAge = "numeric", rotationAge = "numeric", source = "character")
}

#' @param zones A multi-layer `SpatRaster`, or `NULL` when there are no zones.
#' @param rules A `data.table` of rules, or `NULL` for a zero-row table.
#' @return `newHarvestConstraints()`: `list(zones, rules)`.
#' @export
#' @rdname harvestConstraints
newHarvestConstraints <- function(zones = NULL, rules = NULL) {
  if (is.null(rules)) {
    cols <- harvestConstraintRuleColumns()
    rules <- data.table::as.data.table(lapply(cols, function(cl) vector(cl, 0L)))
  }
  list(zones = zones, rules = rules)
}

#' @param x A list as made by `newHarvestConstraints()`.
#' @param template A `SpatRaster` whose geometry `zones` must match. Required
#'   when `x$zones` is not `NULL`.
#' @return `validateHarvestConstraints()`: `x`, invisibly, or an error naming
#'   the column, layer or rule broken. For each rule, the parameters of its
#'   type (from the registry) must be non-`NA` and every other known parameter
#'   column must be `NA`. `minAge`, `belowAge` and `rotationAge` must be
#'   positive and finite,
#'   `maxShare` in (0, 1]. `ruleID` is unique and non-empty; `category` and
#'   `source` are non-empty. Every rule names a zone layer, and every zone
#'   layer has a rule.
#' @export
#' @rdname harvestConstraints
validateHarvestConstraints <- function(x, template) {
  if (!is.list(x) || is.data.frame(x) || !all(c("zones", "rules") %in% names(x))) {
    stop("x must be a list with elements zones and rules")
  }
  zones <- x$zones
  rules <- x$rules
  if (!is.null(zones) && !inherits(zones, "SpatRaster")) {
    stop("zones must be a SpatRaster or NULL")
  }
  if (!missing(template) && !is.null(template) && !inherits(template, "SpatRaster")) {
    stop("template must be a SpatRaster")
  }
  if (!data.table::is.data.table(rules)) stop("rules must be a data.table")

  cols <- harvestConstraintRuleColumns()
  checkColumns(rules, cols, "rules")
  nmr <- names(rules)

  # zones
  if (is.null(zones)) {
    if (nrow(rules)) stop("rules exist but zones is NULL; every rule needs a zone layer")
  } else {
    if (missing(template) || is.null(template)) {
      stop("template (a SpatRaster) is required when zones is given")
    }
    if (!terra::hasValues(zones)) stop("zones has no values")
    lyr <- names(zones)
    if (anyDuplicated(lyr)) {
      stop("duplicate zone layer name(s): ",
           paste(unique(lyr[duplicated(lyr)]), collapse = ", "))
    }
    if (any(is.na(lyr) | !nzchar(lyr))) stop("zone layer names must be non-empty")
    if (!terra::compareGeom(zones, template, stopOnError = FALSE)) {
      stop("zones geometry (extent, resolution or CRS) differs from the template")
    }
    rng <- terra::global(zones, "range", na.rm = TRUE)
    empty <- which(is.na(rng[[1L]]))
    if (length(empty)) {
      stop("zone layer(s) ", paste(lyr[empty], collapse = ", "),
           " have no pixel in the zone (all NA)")
    }
    bad <- which(rng[[1L]] != 1 | rng[[2L]] != 1)
    if (length(bad)) {
      stop("zone layer(s) ", paste(lyr[bad], collapse = ", "),
           " must hold values 1 or NA only")
    }
    if (!nrow(rules)) stop("zones are present but there are no rules")
  }

  # rules
  if (nrow(rules)) {
    for (nm in c("ruleID", "category", "source")) {
      v <- rules[[nm]]
      if (anyNA(v) || any(!nzchar(v))) stop("column ", nm, " must be non-empty and not NA")
    }
    if (anyDuplicated(rules$ruleID)) {
      stop("column ruleID has duplicate values: ",
           paste(unique(rules$ruleID[duplicated(rules$ruleID)]), collapse = ", "))
    }
    reg <- harvestConstraintTypes()
    if (anyNA(rules$type) || !all(rules$type %in% reg$type)) {
      stop("column type has unknown value(s): ",
           paste(setdiff(unique(rules$type), reg$type), collapse = ", "),
           "; known types are ", paste(reg$type, collapse = ", "))
    }
    if (anyNA(rules$zoneLayer)) stop("column zoneLayer must not contain NA")
    unknownZone <- setdiff(rules$zoneLayer, names(zones))
    if (length(unknownZone)) {
      stop("rule(s) name zone layer(s) not in zones: ", paste(unknownZone, collapse = ", "))
    }
    noRule <- setdiff(names(zones), rules$zoneLayer)
    if (length(noRule)) {
      stop("zone layer(s) with no rule: ", paste(noRule, collapse = ", "))
    }

    allParams <- unique(unlist(reg$params))
    for (p in allParams) {
      if (!p %in% nmr) stop("rules is missing parameter column ", p)
      if (!is.numeric(rules[[p]])) stop("column ", p, " must be numeric")
    }
    for (i in seq_len(nrow(rules))) {
      need <- reg$params[[match(rules$type[i], reg$type)]]
      for (p in allParams) {
        val <- rules[[p]][i]
        id <- paste0("rule ", rules$ruleID[i], " (", rules$type[i], "): ")
        if (p %in% need) {
          if (is.na(val)) stop(id, "column ", p, " must be set")
          dom <- .harvestConstraintParamDomains[[p]]
          if (!is.null(dom)) {
            lowOk <- if (dom$lowerOpen) val > dom$lower else val >= dom$lower
            upOk <- if (dom$upperClosed) val <= dom$upper else val < dom$upper
            if (!(lowOk && upOk && (!dom$finite || is.finite(val)))) {
              stop(id, "column ", p, " must be in ", dom$label,
                   if (dom$finite) " and finite")
            }
          }
        } else if (!is.na(val)) {
          stop(id, "column ", p, " must be NA for this type")
        }
      }
    }
  }
  invisible(x)
}
