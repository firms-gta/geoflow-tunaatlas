# geoflow 1.3.0: lapply() loses the "source" attribute of the entities, so config$src_entities stays empty
# and exportPIDs() crashes. The attribute is set again before the return.
f <- file.path(find.package("geoflow"), "metadata", "entity", "entity_handler_dbi_df.R")
x <- readLines(f, warn = FALSE)
if (any(grepl("PATCH: keep source attribute", x, fixed = TRUE))) {
  message("[patch] entity_handler_dbi_df.R : source attribute already kept")
} else {
  i <- grep("^\\s*return\\(enriched_entities\\)", x)
  stopifnot(length(i) == 1)
  x <- append(x, c("  # PATCH: keep source attribute (lapply drops it)",
                   "  attr(enriched_entities, \"source\") <- attr(entities, \"source\")"), after = i - 1)
  writeLines(x, f)
  message("[patch] entity_handler_dbi_df.R : attribut source preserve")
}
