#' Missing yield curves: fallback order and resolution
#'
#' When a stand's curve ID is not among the curves a provider supplies,
#' `resolveCurves()` names the curve to use instead, or stops, or skips the
#' stand. `curveFallbacksLandR()` is the default order of candidates for
#' LandR curve IDs (`species|siteQuality|ecoregion`, see [landrCurveKey()]).
#'
#' The candidates of `curveFallbacksLandR()`, best first: same species and
#' ecoregion with site quality `med`, then `low`, then `high` (the curve ID
#' itself left out; reason `"site quality"`); then same species and site
#' quality in other ecoregions, sorted (`"ecoregion"`); then same species, any
#' other curve, sorted (`"species"`). The first step's candidates are built
#' from the ID and may be absent from `available`; the others are taken from
#' `available`. The reasons are in attribute `"reason"`. An ID that is not
#' three `|`-separated parts has no candidates.
#'
#' `resolveCurves()` with `action = "fallback"` takes each missing ID's first
#' candidate present in `available`; with none, a generic curve: the
#' `available` curve with the most requested `area` (the area of the requested
#' IDs equal to it), and, among curves with the same area (including when none
#' was requested), the one sharing the most of site quality and ecoregion with
#' the missing ID, then the first in sorted order (`reason = "generic"`).
#'
#' @param curveID Character vector of requested curve IDs; may repeat.
#' @param available Character vector of the curve IDs that exist.
#' @return `curveFallbacksLandR()`: a character vector of candidate curve IDs,
#'   best first, with attribute `"reason"` of the same length.
#' @export
#' @rdname resolveCurves
curveFallbacksLandR <- function(curveID, available) {
  stopifnot(length(curveID) == 1L, !is.na(curveID))
  p <- strsplit(curveID, "|", fixed = TRUE)[[1L]]
  if (length(p) != 3L) return(structure(character(), reason = character()))
  available <- unique(available)
  ap <- strsplit(available, "|", fixed = TRUE)
  ok <- lengths(ap) == 3L
  available <- available[ok]
  ap <- do.call(rbind, ap[ok])
  if (is.null(ap)) ap <- matrix(character(), 0L, 3L)
  sameSp <- ap[, 1L] == p[1L]

  sq <- setdiff(c("med", "low", "high"), p[2L])
  c1 <- paste(p[1L], sq, p[3L], sep = "|")
  c2 <- sort(available[sameSp & ap[, 2L] == p[2L] & ap[, 3L] != p[3L]])
  c3 <- sort(setdiff(available[sameSp], c(curveID, c1, c2)))
  out <- c(c1, c2, c3)
  reason <- c(rep("site quality", length(c1)), rep("ecoregion", length(c2)),
              rep("species", length(c3)))
  keep <- !duplicated(out)
  structure(out[keep], reason = reason[keep])
}

#' @param area Numeric vector, the area of each requested ID (same length as
#'   `curveID`, or length one).
#' @param fallbacks A function `(curveID, available)` giving the candidates for
#'   one missing ID, best first; an attribute `"reason"` names each step. It
#'   must return a character vector, `character(0)` when it has no candidates
#'   (`NULL` stops).
#' @param action What to do with a missing ID: `"fallback"`, `"stop"` (error
#'   listing every missing ID with its area) or `"skip"` (`usedCurveID` is `NA`,
#'   `reason` `"skipped"`).
#'
#' Inputs are checked: `curveID` and `available` may not contain `NA` (nor, for
#' `available`, blank IDs), `area` must be finite and not negative, and
#' `fallbacks` must be a function returning a character vector.
#' @return `resolveCurves()`: a `data.table` with columns `curveID`,
#'   `usedCurveID`, `reason` and `area` (summed over repeats of the ID), one
#'   row per distinct requested ID absent from `available`, in order of first
#'   request; zero rows when none is missing.
#' @export
#' @rdname resolveCurves
resolveCurves <- function(curveID, area, available, fallbacks = curveFallbacksLandR,
                          action = c("fallback", "stop", "skip")) {
  action <- match.arg(action)
  if (anyNA(curveID)) stop("curveID must not contain NA")
  if (!is.numeric(area) || any(!is.finite(area)) || any(area < 0)) {
    stop("area must be finite and not negative")
  }
  if (length(area) == 1L) area <- rep(area, length(curveID))
  if (length(area) != length(curveID)) stop("area must have the length of curveID, or length one")
  if (!is.function(fallbacks)) stop("fallbacks must be a function")
  available <- as.character(available)
  if (anyNA(available) || any(!nzchar(trimws(available)))) {
    stop("available must not contain NA or blank curve IDs")
  }
  curveID <- as.character(curveID)
  available <- unique(available)

  req <- data.table::data.table(curveID = curveID, area = as.numeric(area))
  req <- req[, list(area = sum(area)), by = curveID]
  miss <- req[!curveID %in% available]
  if (nrow(miss) == 0L) {
    return(data.table::data.table(curveID = character(), usedCurveID = character(),
                                  reason = character(), area = numeric()))
  }
  if (action == "stop") {
    stop("yield curves missing for ", nrow(miss), " curve ID(s): ",
         paste0(miss$curveID, " (area ", format(miss$area), ")", collapse = ", "))
  }
  used <- rep(NA_character_, nrow(miss))
  reason <- rep("skipped", nrow(miss))
  if (action == "fallback") {
    for (i in seq_len(nrow(miss))) {
      cand <- fallbacks(miss$curveID[i], available)
      if (!is.character(cand)) {
        stop("fallbacks must return a character vector of curve IDs (for ", miss$curveID[i], ")")
      }
      why <- attr(cand, "reason")
      hit <- which(cand %in% available)[1L]
      if (!is.na(hit)) {
        used[i] <- cand[hit]
        reason[i] <- if (length(why) == length(cand)) why[hit] else "fallback"
      } else {
        if (length(available) == 0L) stop("no yield curves available to resolve ", miss$curveID[i])
        used[i] <- genericCurve(miss$curveID[i], req, available)
        reason[i] <- "generic"
      }
    }
  }
  data.table::data.table(curveID = miss$curveID, usedCurveID = used, reason = reason,
                         area = miss$area)
}

# genericCurve(): the available curve with the most requested area; ties by the number of the
# missing ID's site quality and ecoregion it shares, then sorted order
genericCurve <- function(id, req, available) {
  ord <- sort(available)
  a <- req$area[match(ord, req$curveID)]
  a[is.na(a)] <- 0
  p <- strsplit(id, "|", fixed = TRUE)[[1L]]
  shared <- vapply(strsplit(ord, "|", fixed = TRUE), function(q) {
    if (length(p) == 3L && length(q) == 3L) sum(q[2:3] == p[2:3]) else 0L
  }, integer(1L))
  ord[order(-a, -shared)][1L]
}
