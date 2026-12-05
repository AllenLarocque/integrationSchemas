#' Validate a timber harvesting land base (THLB) raster
#'
#' The THLB is a single-layer raster giving, per pixel, the fraction (0 to 1)
#' of the pixel available for harvest. `NA` is allowed.
#'
#' @param thlb A single-layer `SpatRaster`.
#' @param template A `SpatRaster` whose geometry (extent, resolution, CRS)
#'   `thlb` must match.
#' @return `thlb`, invisibly, or an error naming the rule broken.
#' @export
validateThlb <- function(thlb, template) {
  if (!inherits(thlb, "SpatRaster")) stop("thlb must be a SpatRaster")
  if (!inherits(template, "SpatRaster")) stop("template must be a SpatRaster")
  if (!terra::hasValues(thlb)) stop("thlb has no values")
  if (terra::nlyr(thlb) != 1L) stop("thlb must have one layer only")
  if (!terra::compareGeom(thlb, template, stopOnError = FALSE)) {
    stop("thlb geometry (extent, resolution or CRS) differs from the template")
  }
  rng <- terra::global(thlb, "range", na.rm = TRUE)
  if (!anyNA(rng) && (rng[[1L]] < 0 || rng[[2L]] > 1)) {
    stop("thlb values must be in [0, 1]; found range ", rng[[1L]], " to ", rng[[2L]])
  }
  invisible(thlb)
}
