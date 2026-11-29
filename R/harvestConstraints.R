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
    type = c("noHarvest", "minAge", "maxShareBelowAge"),
    class = c("pixel", "pixel", "zone"),
    params = list(character(0), "minAge", c("maxShare", "belowAge")),
    description = c(
      "No harvest in the zone.",
      "Pixels younger than minAge (years) in the zone are not harvested.",
      "At most maxShare of the zone may be younger than belowAge (years)."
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
    belowAge = "numeric", source = "character")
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
#'   column must be `NA`. `minAge` and `belowAge` must be positive and finite,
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
  nmr <- names(rules)
  dup <- names(cols)[vapply(names(cols), function(n) sum(nmr == n, na.rm = TRUE) > 1L, logical(1))]
  if (length(dup)) stop("rules has duplicated column(s): ", paste(dup, collapse = ", "))
  miss <- setdiff(names(cols), nmr)
  if (length(miss)) stop("rules is missing column(s): ", paste(miss, collapse = ", "))
  for (nm in names(cols)) {
    v <- rules[[nm]]
    if (!is.atomic(v) || !is.null(dim(v))) {
      stop("column ", nm, " must be a plain one-dimensional vector")
    }
    ok <- if (cols[[nm]] == "numeric") is.numeric(v) else identical(class(v)[1L], cols[[nm]])
    if (!ok) stop("column ", nm, " must be of class ", cols[[nm]], ", not ", class(v)[1L])
  }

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
    bad <- which(!is.na(rng[[1L]]) & (rng[[1L]] != 1 | rng[[2L]] != 1))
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
          if (p == "maxShare" && !(val > 0 && val <= 1)) {
            stop(id, "column maxShare must be in (0, 1]")
          }
          if (p != "maxShare" && !(val > 0 && is.finite(val))) {
            stop(id, "column ", p, " must be positive and finite")
          }
        } else if (!is.na(val)) {
          stop(id, "column ", p, " must be NA for this type")
        }
      }
    }
  }
  invisible(x)
}
