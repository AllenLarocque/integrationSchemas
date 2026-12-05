#' integrationSchemas: shared data schemas
#'
#' Schemas and validators for objects exchanged between swappable forest
#' planning, growth and fire models.
#'
#' @keywords internal
"_PACKAGE"

# Lets data.table's `[` work on tables handled in this package's namespace
# (and its tests) without importing data.table wholesale.
.datatable.aware <- TRUE
