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
    age = "numeric", leadingSpecies = "character", stratum = "character",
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
#'   `age`, `leadingSpecies`, `stratum`, `curveID` and `volume` may be `NA`.
#' @export
#' @rdname standInventory
validateStandInventory <- function(x, template = NULL) {
  if (!data.table::is.data.table(x)) stop("x must be a data.table")
  cols <- standInventoryColumns()
  if (!is.null(template) && !inherits(template, "SpatRaster")) {
    stop("template must be a SpatRaster")
  }
  nmx <- names(x)
  dup <- names(cols)[vapply(names(cols), function(n) sum(nmx == n, na.rm = TRUE) > 1L, logical(1))]
  if (length(dup)) {
    stop("stand inventory has duplicated column(s): ", paste(dup, collapse = ", "))
  }
  miss <- setdiff(names(cols), nmx)
  if (length(miss)) {
    stop("stand inventory is missing column(s): ", paste(miss, collapse = ", "))
  }
  for (nm in names(cols)) {
    if (!is.atomic(x[[nm]]) || !is.null(dim(x[[nm]]))) {
      stop("column ", nm, " must be a plain one-dimensional vector")
    }
    ok <- if (cols[[nm]] == "numeric") is.numeric(x[[nm]]) else
      identical(class(x[[nm]])[1L], cols[[nm]])
    if (!ok) {
      stop("column ", nm, " must be of class ", cols[[nm]], ", not ",
           class(x[[nm]])[1L])
    }
  }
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
  if (any(x$volume < 0, na.rm = TRUE)) stop("column volume must not be negative")
  invisible(x)
}
