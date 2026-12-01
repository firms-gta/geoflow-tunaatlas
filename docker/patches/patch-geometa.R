# Fixes geometa::GMLUnitDefinition$buildFrom() (NA or non-scalar unit).
# Idempotent: can be sourced several times without stacking the replacements.
if (requireNamespace("geometa", quietly = TRUE)) {
  local({
    GMLUD <- geometa::GMLUnitDefinition
    if (!isTRUE(attr(GMLUD$buildFrom, "gta_patched"))) {
      orig <- GMLUD$buildFrom
      patched <- function(x, by = "symbol", unitsystem = "udunits2") {
        if (is.null(x) || length(x) != 1 || is.na(x)) return(NULL)
        orig(x, by, unitsystem)
      }
      attr(patched, "gta_patched") <- TRUE
      GMLUD$buildFrom <- patched
      message("[patch] geometa::GMLUnitDefinition$buildFrom() patched (NA/non-scalar guard).")
    }
  })
}
