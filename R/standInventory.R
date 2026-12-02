#' Stand inventory schema
#'
#' The stand inventory is a `data.table` with one row per forested pixel,
#' shared by harvest planners and growth models. These functions give its
#' column schema, an empty table, and a validator.
#'
#' @return `standInventoryColumns()`: a named character vector of column
#'   classes. `newStandInventory()`: a zero-row `data.table`.
#' @export
#' @rdname standInventory
standInventoryColumns <- function() {
  c(pixelIndex = "integer", standID = "integer", year = "integer",
    age = "numeric", yearsSinceDisturbance = "integer",
    leadingSpecies = "character", stratum = "character",
    curveID = "character", volume = "numeric")
}

#' @export
#' @rdname standInventory
newStandInventory <- function() {
  cols <- standInventoryColumns()
  data.table::as.data.table(lapply(cols, function(cl) vector(cl, 0L)))
}

#' @param x A `data.table` to validate.
#' @param template Optional `SpatRaster`; when given, `pixelIndex` must not
#'   exceed `terra::ncell(template)`.
#' @return `validateStandInventory()`: `x`, invisibly, or an error naming the
#'   column or rule broken. Columns beyond the shared ones are allowed.
#'   `age`, `yearsSinceDisturbance`, `leadingSpecies`, `stratum`, `curveID` and
#'   `volume` may be `NA`. `yearsSinceDisturbance` is the number of years since
#'   the last stand-replacing disturbance recorded in the run (`NA`: none
#'   recorded since the run started) and must not be negative.
#' @export
#' @rdname standInventory
validateStandInventory <- function(x, template = NULL) {
  if (!data.table::is.data.table(x)) stop("x must be a data.table")
  cols <- standInventoryColumns()
  if (!is.null(template) && !inherits(template, "SpatRaster")) {
    stop("template must be a SpatRaster")
  }
  checkColumns(x, cols, "stand inventory")
  for (nm in c("pixelIndex", "standID")) {
    if (anyNA(x[[nm]])) stop("column ", nm, " must not contain NA")
  }
  if (anyDuplicated(x$pixelIndex)) stop("column pixelIndex has duplicate values")
  if (any(x$pixelIndex < 1L)) stop("column pixelIndex must be >= 1")
  if (!is.null(template) && any(x$pixelIndex > terra::ncell(template))) {
    stop("column pixelIndex exceeds ncell(template)")
  }
  if (anyNA(x$year)) stop("column year must not contain NA")
  if (length(unique(x$year)) > 1L) stop("column year must hold one value only")
  if (any(x$age < 0, na.rm = TRUE)) stop("column age must not be negative")
  if (any(x$yearsSinceDisturbance < 0L, na.rm = TRUE)) {
    stop("column yearsSinceDisturbance must not be negative")
  }
  if (any(x$volume < 0, na.rm = TRUE)) stop("column volume must not be negative")
  invisible(x)
}
