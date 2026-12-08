#' Yield curves schema
#'
#' The yield curves are a long `data.table` with one row per curve and stand
#' age. Curve providers (one per source) create it, and harvest planners read
#' it, so a source of curves can be swapped without changing the planner. These
#' functions give its column schema, an empty table, and a validator.
#'
#' The columns are:
#' * `curveID` (character): key matched against `curveID` in the stand
#'   inventory.
#' * `age` (integer): stand age in years, 0 or more.
#' * `volume` (numeric): merchantable volume in m3/ha, at the utilisation
#'   standard given in `utilisation`. No `NA`.
#' * `biomass` (numeric): aboveground biomass in Mg/ha. `NA` where the source
#'   has none.
#' * `source` (character): provider and version, for example
#'   `RSYC 0.2.0 / v20260923`.
#' * `volumeTotal` (numeric): total stem volume in m3/ha. `NA` unless the
#'   source gives it.
#' * `native` (character): the quantity the source gave, one of `volume`,
#'   `volumeTotal` or `biomass`. The other columns were derived from it.
#' * `conversion` (character): the method that derived the other columns, for
#'   example `Boudewyn2007/CBMutils`.
#' * `utilisation` (character): the utilisation standard of `volume` (minimum
#'   diameter at breast height, top diameter and stump height), for example
#'   `12.5/10/30`.
#' * `volumeBasis` (character): `gross`, `net` (net of decay, waste and
#'   breakage) or `unknown`.
#'
#' `source`, `native`, `conversion`, `utilisation` and `volumeBasis` describe
#' a curve as a whole, so each has one value within a `curveID`.
#'
#' @return `yieldCurvesColumns()`: a named character vector of column classes.
#'   `newYieldCurves()`: a zero-row `data.table`.
#' @export
#' @rdname yieldCurves
yieldCurvesColumns <- function() {
  c(curveID = "character", age = "integer", volume = "numeric",
    biomass = "numeric", source = "character", volumeTotal = "numeric",
    native = "character", conversion = "character",
    utilisation = "character", volumeBasis = "character")
}

#' @export
#' @rdname yieldCurves
newYieldCurves <- function() {
  cols <- yieldCurvesColumns()
  data.table::as.data.table(lapply(cols, function(cl) vector(cl, 0L)))
}

#' @param x A `data.table` to validate.
#' @return `validateYieldCurves()`: `x`, invisibly, or an error naming the
#'   column or rule broken. Columns beyond the shared ones are allowed.
#'   `curveID`, `age` and `volume` must not contain `NA`; `curveID` must not
#'   be the empty string or only whitespace; `age` must be 0 or more;
#'   `volume` must be finite (no `Inf`, `-Inf` or `NaN`); `biomass` and
#'   `volumeTotal` may be `NA` but otherwise must be finite, and `NaN` counts
#'   as invalid, not as `NA`; `volume`, `biomass` and `volumeTotal` must not
#'   be negative; each (`curveID`, `age`) pair may appear once only; `native`
#'   and `volumeBasis` must hold allowed values. `source`, `native`,
#'   `conversion`, `utilisation` and `volumeBasis` must each be constant
#'   within a `curveID`, where `NA` counts as a value (a curve with both `NA`
#'   and text in `source` fails).
#' @export
#' @rdname yieldCurves
validateYieldCurves <- function(x) {
  if (!data.table::is.data.table(x)) stop("x must be a data.table")
  checkColumns(x, yieldCurvesColumns(), "yield curves")
  for (nm in c("volume", "biomass", "volumeTotal")) {
    v <- x[[nm]]
    if (any(is.nan(v)) || any(is.infinite(v))) {
      stop("column ", nm, " must be finite (no Inf or NaN)", call. = FALSE)
    }
  }
  for (nm in c("curveID", "age", "volume")) {
    if (anyNA(x[[nm]])) stop("column ", nm, " must not contain NA", call. = FALSE)
  }
  if (any(!nzchar(trimws(x$curveID)))) {
    stop("column curveID must not be empty or whitespace", call. = FALSE)
  }
  if (any(x$age < 0L)) stop("column age must not be negative", call. = FALSE)
  for (nm in c("volume", "biomass", "volumeTotal")) {
    if (any(x[[nm]] < 0, na.rm = TRUE)) {
      stop("column ", nm, " must not be negative", call. = FALSE)
    }
  }
  if (anyDuplicated(x[, c("curveID", "age")])) {
    stop("yield curves have duplicate (curveID, age) rows", call. = FALSE)
  }
  allowed <- list(native = c("volume", "volumeTotal", "biomass"),
                  volumeBasis = c("gross", "net", "unknown"))
  for (nm in names(allowed)) {
    if (!all(x[[nm]] %in% allowed[[nm]])) {
      stop("column ", nm, " must be one of: ",
           paste(allowed[[nm]], collapse = ", "), call. = FALSE)
    }
  }
  for (nm in c("source", "native", "conversion", "utilisation", "volumeBasis")) {
    n <- tapply(x[[nm]], x$curveID, function(v) length(unique(v)))
    if (any(n > 1L)) {
      stop("column ", nm, " must hold one ", nm, " per curveID; curveID with ",
           "several: ", paste(utils::head(names(n)[n > 1L], 3L), collapse = ", "),
           call. = FALSE)
    }
  }
  invisible(x)
}
