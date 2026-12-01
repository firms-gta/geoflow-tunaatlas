#' Write the harmonisation report (R Markdown) of a raw dataset
#'
#' Builds, from a core function `gta_rawdata_*()`, the R Markdown document
#' given to the tRFMOs: it shows the documentation and the code of the core
#' function, runs it on the raw file, maps the codes to the global code lists
#' and saves the results. The code shown is the core function itself, so the
#' report always matches what the workflow runs.
#'
#' The report has two parameters: `data_dir`, the folder of the raw files
#' (by default the sample of the repository, `tests/sample_data`; e.g.
#' `data/GTA_2026` for the complete data), and `output_dir`, the folder of
#' its results (by default a temporary folder).
#'
#' @param dataset Dataset, `<tRFMO>/<catch|effort|nominal>/<dataset>` (option
#'   `action_option_dataset` of its entities), e.g. `"wcpfc/catch/ps"`. The core
#'   function is `gta_rawdata_<tRFMO>_<type>_<dataset>()`, in
#'   `R/rawdata_<tRFMO>_<type>_<dataset>.R`. A dataset already in the CWP
#'   format is `<tRFMO>/<type>/cwp_format`, with the shared core function
#'   `gta_rawdata_cwp_format()`.
#' @param raw_files Name(s) of the raw file(s), in the order of the arguments
#'   of the core function.
#' @param output_file Path of the `.Rmd` to write; by default
#'   `docs/reports/rawdata/report_<tRFMO>_<type>_<dataset>.Rmd`.
#' @param data_dir Default value of the parameter `data_dir` of the report
#'   (relative to the repository root, or absolute).
#' @return The path of the report, invisibly.
#' @export
gta_rawdata_report <- function(dataset, raw_files, output_file = NULL, data_dir = "tests/sample_data") {
  parts <- strsplit(dataset, "/", fixed = TRUE)[[1]]
  slug <- paste(parts, collapse = "_")
  type <- parts[2]
  cwp <- parts[3] == "cwp_format"   # already in CWP format: shared core function
  core <- if (cwp) "cwp_format" else slug
  fun_name <- paste0("gta_rawdata_", core)
  core_file <- file.path("R", paste0("rawdata_", core, ".R"))
  if (is.null(output_file)) {
    output_file <- here::here("docs", "reports", "rawdata", paste0("report_", slug, ".Rmd"))
  }
  lines <- readLines(here::here(core_file), warn = FALSE, encoding = "UTF-8")
  doc <- sub("^#' ?", "", lines[grepl("^#'", lines)])
  doc <- doc[!grepl("^@(export|noRd)\\b", doc)]   # package tags, not part of the report
  code <- lines[!grepl("^#'", lines)]
  title <- doc[1]
  description <- doc[-1]

  fact <- if (type == "effort") "effort" else "catch"
  base <- tools::file_path_sans_ext(raw_files[1])
  data_path <- function(file) sprintf("file.path(data_dir, '%s')", file)
  output_path <- function(file) sprintf("file.path(output_dir, '%s')", file)
  chunk <- function(...) c("```{r}", ..., "```", "")

  rmd <- c(
    "---",
    sprintf("title: \"%s\"", gsub("\"", "'", title)),
    "output:",
    "  html_document:",
    "    code_folding: hide",
    "params:",
    sprintf("  data_dir: \"%s\"", data_dir),
    "  output_dir: \"\"",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE)",
    "# Raw files (relative to the repository root, or absolute) and results",
    "data_dir <- params$data_dir",
    "if (!grepl(\"^(/|~|[A-Za-z]:)\", data_dir)) data_dir <- here::here(data_dir)",
    "output_dir <- if (nzchar(params$output_dir)) params$output_dir else tempfile(\"report_\")",
    "dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)",
    "```",
    "",
    "# Introduction",
    "",
    if (cwp) c(
      sprintf("This document shows the small changes made to the %s dataset, already in the CWP format", toupper(parts[1])),
      "and with the CWP codes, before it enters the Global Tuna Atlas (the changes are summarised below)."
    ) else c(
      "This document transforms a dataset that is not in the CWP format into the CWP format:",
      "it first changes the structure of the data, then maps its codes to the CWP code lists."
    ),
    sprintf("It is generated from the function `%s()` (`%s`), the code that the Global Tuna Atlas workflow runs.", fun_name, core_file),
    "",
    "The raw dataset is read from the folder given by the parameter `data_dir`: by default `tests/sample_data`",
    "of the repository, which holds the first lines of each file under the name given by the tRFMO",
    "at export (this name may change); `data/GTA_2026` for the complete data.",
    if (cwp) "The result is saved in the folder given by the parameter `output_dir` (by default a temporary folder)." else
      "A summary of the mapping is given at the end; the results are saved in the folder given by the parameter `output_dir` (by default a temporary folder).",
    "",
    "*Knit the document from the repository (here::here() locates its root), e.g.",
    "`rmarkdown::render(\"<this file>\", params = list(data_dir = \"data/GTA_2026\", output_dir = \"my_folder\"))`,",
    "or run it chunk by chunk.*",
    "",
    "# The function",
    "",
    description,
    "",
    chunk(
      "# Packages the function uses unqualified, attached as in the workflow",
      "suppressPackageStartupMessages({ library(data.table); library(reshape2); library(dplyr); library(tidyr); library(readxl) })",
      "pkgload::load_all(here::here(), export_all = TRUE, helpers = FALSE, quiet = TRUE)   # gta package of the repository",
      code
    ),
    "# Harmonisation",
    "",
    chunk(
      if (length(raw_files) == 1) {
        c(sprintf("path_to_raw_dataset <- %s", data_path(raw_files)),
          sprintf("georef_dataset <- %s(path_to_raw_dataset)", fun_name))
      } else {
        c(sprintf("path_to_raw_dataset%d <- %s", seq_along(raw_files), vapply(raw_files, data_path, "")),
          sprintf("georef_dataset <- %s(%s)", fun_name,
                  paste0("path_to_raw_dataset", seq_along(raw_files), collapse = ", ")))
      },
      sprintf("write.csv(georef_dataset, %s, row.names = FALSE)", output_path(paste0(base, "_harmonized.csv")))
    ),
    if (cwp) list(
    "# What the function changes",
    "",
    "Rows, columns and total of `measurement_value`, by unit, before and after the function:",
    "",
    chunk(
      "raw <- readr::read_csv(path_to_raw_dataset, guess_max = 0, show_col_types = FALSE)",
      "raw_value <- suppressWarnings(as.numeric(raw$measurement_value))",
      "data.frame(",
      "  ` ` = c(\"rows\", \"rows with a measurement_value of 0 (removed)\", \"columns\"),",
      "  raw = c(nrow(raw), sum(raw_value == 0, na.rm = TRUE), ncol(raw)),",
      "  harmonized = c(nrow(georef_dataset), sum(georef_dataset$measurement_value == 0, na.rm = TRUE), ncol(georef_dataset)),",
      "  check.names = FALSE)",
      "cat(\"Columns removed:\", paste(setdiff(colnames(raw), colnames(georef_dataset)), collapse = \", \"), \"\\n\")",
      "cat(\"Columns added:\", paste(setdiff(colnames(georef_dataset), colnames(raw)), collapse = \", \"), \"\\n\")",
      "merge(",
      "  stats::aggregate(list(raw = raw_value), list(measurement_unit = raw$measurement_unit), sum, na.rm = TRUE),",
      "  stats::aggregate(list(harmonized = georef_dataset$measurement_value), list(measurement_unit = georef_dataset$measurement_unit), sum, na.rm = TRUE),",
      "  all = TRUE)",
      "if (\"measurement_processing_level\" %in% colnames(georef_dataset)) table(measurement_processing_level = georef_dataset$measurement_processing_level, useNA = \"ifany\")"
    )
    ) else list(
    "# Mapping to the CWP code lists",
    "",
    chunk(
      sprintf("fact <- \"%s\"", fact),
      "mapping_codelist <- map_codelists_no_DB(fact, dataset_to_map = georef_dataset, mapping_keep_src_code = FALSE, summary_mapping = TRUE, source_authority_to_map = c(\"IATTC\", \"CCSBT\", \"WCPFC\"))"
    ),
    "Unmapped values, then the results:",
    "",
    chunk(
      "georef_dataset <- mapping_codelist$dataset_mapped %>% dplyr::mutate(fishing_fleet = ifelse(fishing_fleet == 'UNK', 'NEI', fishing_fleet), gear_type = ifelse(gear_type == 'UNK', '99.9', gear_type))",
      "# The summaries are NULL when nothing was mapped (e.g. tRFMOs not in source_authority_to_map)",
      sprintf("if (!is.null(mapping_codelist$recap_mapping)) data.table::fwrite(mapping_codelist$recap_mapping, %s)", output_path(paste0(base, "_recap_mapping.csv"))),
      sprintf("if (!is.null(mapping_codelist$not_mapped_total)) data.table::fwrite(mapping_codelist$not_mapped_total, %s)", output_path(paste0(base, "_not_mapped_total.csv"))),
      sprintf("data.table::fwrite(georef_dataset, %s)", output_path(paste0(base, "_CWP_dataset.csv"))),
      "head(mapping_codelist$recap_mapping)"
    )
    )
  )
  rmd <- unlist(rmd)
  while (length(rmd) > 0 && rmd[length(rmd)] == "") rmd <- rmd[-length(rmd)]
  writeLines(rmd, output_file, useBytes = TRUE)
  invisible(output_file)
}
