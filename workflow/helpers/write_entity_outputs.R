#' Write the outputs of a Global Tuna Atlas entity and declare its resources
#'
#' Last step of the actions that build a dataset (create_nominal_catch,
#' create_georef_dataset, create_level1_catch): writes the harmonised and
#' public versions of the dataset in the data/ folder of the job
#' (gta_write_dataset_outputs(), R/dataset_outputs.R), copies the code lists
#' of the entity when it has some, and declares on the geoflow entity its
#' temporal extent and its resources (harmonized, public, codelists, fact,
#' geom_table) and its features (the public version), read by the later
#' actions (load_dataset...). Only the geoflow side is here: the processing is
#' in the gta package.
#'
#' @param dataset The dataset (data frame).
#' @param entity The geoflow entity.
#' @param config The geoflow configuration.
#' @param opts Options of the action (`fact`, `geom_table`).
#' @return NULL.
write_entity_outputs <- function(dataset, entity, config, opts) {
  outputs <- gta_write_dataset_outputs(dataset, entity$identifiers[["id"]], "data")
  entity$setTemporalExtent(outputs$temporal_extent)

  # Code lists of the entity (source whose file name contains "codelist")
  dataset_files <- sapply(entity$data$source, function(x) entity$getJobDataResource(config, x))
  codelists_path <- dataset_files[grepl("codelist", basename(dataset_files), ignore.case = TRUE)][1]
  if (file.exists(codelists_path)) {
    log_info(paste0("Loading global codelists from: ", codelists_path))
    output_name_codelists <- file.path("data", paste0(entity$identifiers[["id"]], "_codelists.csv"))
    write.csv(read.csv(codelists_path), output_name_codelists, row.names = FALSE)
    entity$addResource("codelists", output_name_codelists)
  } else {
    config$logger.warn(paste0(
      "Global codelists file not found: ", codelists_path,
      ". The dataset will be generated without codelist metadata. ",
      "The codelists file is required by load_dataset() to associate ",
      "each dimension with its corresponding global codelist. ",
      "The workflow will therefore fail if this dataset is later loaded into the database."
    ))
  }

  entity$data$features <- outputs$public
  entity$addResource("fact", opts$fact)
  entity$addResource("geom_table", opts$geom_table)
  entity$addResource("harmonized", outputs$files[["harmonized"]])
  entity$addResource("public", outputs$files[["public"]])

  log_info("-----------------------------------------------------------------------------------------------------")
  log_info("End: Your tuna atlas dataset has been created!")
  log_info("-----------------------------------------------------------------------------------------------------")
  invisible(NULL)
}
