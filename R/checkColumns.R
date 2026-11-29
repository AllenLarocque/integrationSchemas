# Internal: check that `x` has each column of `cols` (a named character vector
# of classes) exactly once (NA names ignored), as a plain 1-D atomic vector of
# the class given. `what` names the object in messages.
checkColumns <- function(x, cols, what) {
  nmx <- names(x)
  dup <- names(cols)[vapply(names(cols), function(n) sum(nmx == n, na.rm = TRUE) > 1L, logical(1))]
  if (length(dup)) {
    stop(what, " has duplicated column(s): ", paste(dup, collapse = ", "), call. = FALSE)
  }
  miss <- setdiff(names(cols), nmx)
  if (length(miss)) {
    stop(what, " is missing column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  for (nm in names(cols)) {
    v <- x[[nm]]
    if (!is.atomic(v) || !is.null(dim(v))) {
      stop("column ", nm, " must be a plain one-dimensional vector", call. = FALSE)
    }
    ok <- if (cols[[nm]] == "numeric") is.numeric(v) else
      identical(class(v)[1L], cols[[nm]])
    if (!ok) {
      stop("column ", nm, " must be of class ", cols[[nm]], ", not ",
           class(v)[1L], call. = FALSE)
    }
  }
  invisible(x)
}
