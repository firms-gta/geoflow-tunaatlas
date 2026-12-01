# =============================================================================
# workflow/launchers/rawdata_reports.R
#
# update_rawdata_reports(): rewrites the harmonisation reports of the raw
# datasets (docs/reports/rawdata/report_*.Rmd) from their core functions, and
# optionally renders them on a data folder. Used by the qa_rmd step (rendered
# on the complete data) and by the rawdata-reports pre-commit hook and the CI
# (render = FALSE). Only the .Rmd are versioned.
# =============================================================================

#' Rewrite the harmonisation reports of the raw datasets
#'
#' @param render Also render each report to HTML.
#' @param data_dir Folder of the raw files the rendered reports read (relative
#'   to the repository root, or absolute): the sample by default, e.g.
#'   data/GTA_2026 for the complete data.
#' @param output_dir Folder of the HTML and of the results of the rendered
#'   reports (one subfolder per report); by default a temporary folder.
#' @return The paths of the reports, invisibly.
update_rawdata_reports <- function(render = TRUE, data_dir = "tests/sample_data", output_dir = NULL) {
  if (!"gta" %in% loadedNamespaces()) {   # gta package of the repository
    pkgload::load_all(here::here(), export_all = TRUE, helpers = FALSE, quiet = TRUE)
  }

  # Raw dataset entities: dataset (action_option_dataset) and raw files
  raw <- gta_raw_datasets(here::here("config/entities"))
  datasets <- unique(data.frame(
    dataset = vapply(raw, `[[`, "", "dataset"),
    raw_files = vapply(raw, function(r) paste(basename(r$files), collapse = ","), ""),
    stringsAsFactors = FALSE, row.names = NULL
  ))
  # A dataset used by several entities: one report, from the first entity
  datasets <- datasets[!duplicated(datasets$dataset), ]

  if (render && is.null(output_dir)) output_dir <- tempfile("rawdata_reports_")
  reports <- character(0)
  for (i in seq_len(nrow(datasets))) {
    report <- gta_rawdata_report(datasets$dataset[i], strsplit(datasets$raw_files[i], ",")[[1]])
    reports <- c(reports, report)
    if (render) {
      out <- file.path(output_dir, tools::file_path_sans_ext(basename(report)))
      dir.create(out, recursive = TRUE, showWarnings = FALSE)
      # Each report in its own R session, as a reader would knit it: packages
      # attached by one report do not hide a missing library() in another
      tryCatch(
        callr::r(function(report, out, data_dir) {
          rmarkdown::render(report, output_dir = out, quiet = TRUE,
                            intermediates_dir = tempdir(), envir = new.env(),
                            params = list(data_dir = data_dir, output_dir = out))
        }, args = list(report = report, out = normalizePath(out), data_dir = data_dir), wd = here::here()),
        error = function(e) message("Rendering failed for ", report, ": ", conditionMessage(e))
      )
    }
  }
  if (render) message("Rendered reports and their results in ", output_dir)
  invisible(reports)
}
