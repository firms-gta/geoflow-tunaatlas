#' Tidy and map a harmonised raw dataset (geoflow action Tidying_and_mapping_data)
#'
#' Action of the raw workflows (config/geoflow/raw_*.json), run on each raw
#' entity after its own action (harmonise_raw_dataset.R): runs the core
#' function gta_tidy_raw_dataset() (R/tidy_raw_dataset.R) on the resource
#' "harmonized" of the entity (negative or null values, units, irregular areas,
#' mapping to the CWP code lists), writes <raw file>_mapped.csv, declares it as
#' the resource "mapped" and sets the temporal extent (years of the dataset).
#'
#' @param action The geoflow action (its options).
#' @param entity The geoflow entity of the raw dataset.
#' @param config The geoflow configuration (logger, database connection).
#' @return Nothing; updates the entity.

Tidying_and_mapping_data = function(action, entity, config) {
  # Set options and configurations
  harmonized <- entity$resources$harmonized
  output_name_dataset_mapped <- gsub("harmonized", "mapped", harmonized)
  library(RPostgreSQL)
  opts <- action$options
  con <- config$software$output$dbi
  options(encoding = "UTF-8")
  recap_each_step <- TRUE
  
  # Define step logger function
  stepLogger <- function(level, step, msg) {
    log_info(sprintf("LEVEL %s => STEP %s: %s", level, step, msg))
  }
  
  # Source scripts from URLs
  CWP.dataset::write_options_to_csv(opts)
  # Processing: core function gta_tidy_raw_dataset() (R/tidy_raw_dataset.R)
  dataset <- gta_tidy_raw_dataset(harmonized, opts = opts, nominal = grepl("nominal", harmonized),
                                  recap_each_step = recap_each_step, data_dir = "data")
  #we enrich the entity with temporal coverage
  dataset_temporal_extent <- paste(
    paste0(format(min(dataset$time_start), "%Y"), "-01-01"),
    paste0(format(max(dataset$time_end), "%Y"), "-12-31"),
    sep = "/"
  )
  log_info("temporal extent")
  
  entity$setTemporalExtent(dataset_temporal_extent)
  
  log_info("seting temporal extend")
  
  #@geoflow -> export as csv
  
  
  log_info(output_name_dataset_mapped)
  
  write.csv(dataset, output_name_dataset_mapped, row.names = FALSE)
  
  log_info("writted")
  
  entity$addResource("mapped", output_name_dataset_mapped)
  
  log_info("addingressource")
  gc()
  
}
