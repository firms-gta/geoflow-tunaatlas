#' Harmonise a raw dataset of a tRFMO (geoflow action)
#'
#' Single action of the raw dataset entities (config/entities/entities_raw_*.csv).
#' The entity names its dataset with the option `action_option_dataset`,
#' `<tRFMO>/<catch|effort|nominal>/<dataset>` (e.g. `iattc/catch/ll`, or
#' `iotc/nominal/cwp_format` for a dataset already in the CWP format). The
#' processing is the core function of the dataset, gta_rawdata_<tRFMO>_<type>_<dataset>()
#' or gta_rawdata_cwp_format() (R/rawdata_*.R, found by gta_rawdata_function()).
#'
#' Sources of the entity: the raw file(s), in the order of the arguments of the
#' core function, and the code lists (file name containing "code_lists").
#' Outputs, next to the first raw file in the job: `<raw file>_harmonized.csv`
#' (the harmonised dataset) and `<raw file>_codelists.csv` (the code lists,
#' moved). Resources of the entity: source (the raw files), harmonized,
#' codelists; temporal extent: the years of the dataset (its exact dates for a
#' dataset already in the CWP format).
#'
#' @param action The action context from geoflow (option `dataset`).
#' @param entity The entity context from geoflow.
#' @param config The configuration context from geoflow.
function(action, entity, config) {
  id <- entity$identifiers[["id"]]
  dataset <- action$options$dataset
  if (is.null(dataset) || !nzchar(dataset)) {
    stop("Entity ", id, ": no dataset for its action, add action_option_dataset:<tRFMO>/<type>/<dataset> (e.g. iattc/catch/ll) to its Data")
  }
  core <- gta_rawdata_function(dataset)

  sources <- unlist(entity$data$source)
  is_codelists <- grepl("code_lists", basename(sources))
  if (sum(is_codelists) != 1 || all(is_codelists)) {
    stop("Entity ", id, ": expected the raw file(s) and one code lists file (name containing 'code_lists') as sources")
  }
  raw_files <- vapply(sources[!is_codelists], function(x) entity$getJobDataResource(config, x), character(1),
                      USE.NAMES = FALSE)

  opts <- options(encoding = "UTF-8")
  on.exit(options(opts), add = TRUE)
  df <- do.call(core, as.list(raw_files))

  # Temporal extent: whole years, the exact dates for the datasets already in
  # the CWP format (as their former action)
  start <- min(df$time_start, na.rm = TRUE)
  end <- max(df$time_end, na.rm = TRUE)
  if (basename(dataset) == "cwp_format") {
    entity$setTemporalExtent(paste(start, end, sep = "/"))
  } else {
    entity$setTemporalExtent(paste(paste0(format(start, "%Y"), "-01-01"),
                                   paste0(format(end, "%Y"), "-12-31"), sep = "/"))
  }

  base <- tools::file_path_sans_ext(basename(sources[!is_codelists][1]))
  output_name_dataset <- file.path(dirname(raw_files[1]), paste0(base, "_harmonized.csv"))
  output_name_codelists <- file.path(dirname(raw_files[1]), paste0(base, "_codelists.csv"))
  write.csv(df, output_name_dataset, row.names = FALSE)
  file.rename(from = entity$getJobDataResource(config, sources[is_codelists]), to = output_name_codelists)

  entity$addResource("source", raw_files)
  entity$addResource("harmonized", output_name_dataset)
  entity$addResource("codelists", output_name_codelists)
}
