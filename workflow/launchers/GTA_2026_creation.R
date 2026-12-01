# =============================================================================
# GTA 2026 WORKFLOW RUNNER
# =============================================================================
#
# Purpose
# -------
# This script runs the main Global Tuna Atlas 2026 processing chain.
#
# It can be used in two ways:
#   1. Interactively, by editing the default parameters below and sourcing this file.
#   2. Programmatically, by sourcing this file and calling run_gta_workflow().
#
# Docker examples
# ---------------
#
#   docker run \
#     -v /home/bastien/data/GTA_2026:/data/GTA_2026 \
#     -e GTA_STEPS=rawdata \
#     mon_image
#
#   docker run \
#     -v /home/bastien/GTA_2026.zip:/data/GTA_2026.zip \
#     -e GTA_STEPS=rawdata \
#     mon_image
#
# =============================================================================


# =============================================================================
# 0. ENVIRONMENT HELPERS
# =============================================================================

env_or_null <- function(x) {
  value <- Sys.getenv(x, unset = "")
  if (identical(value, "")) NULL else value
}

env_or_default <- function(x, default) {
  value <- Sys.getenv(x, unset = "")
  if (identical(value, "")) default else value
}

env_flag <- function(x, default = FALSE) {
  value <- tolower(Sys.getenv(x, unset = ""))
  
  if (identical(value, "")) {
    return(default)
  }
  
  value %in% c("true", "1", "yes", "y")
}

# =============================================================================
# 1. DEFAULT USER PARAMETERS
# =============================================================================

steps_to_run <- strsplit(
  env_or_default("GTA_STEPS", "rawdata"),
  ",",
  fixed = TRUE
)[[1]]

steps_to_run <- trimws(steps_to_run)

data_source <- env_or_default(
  "GTA_DATA_SOURCE",
  "auto"
)

data_path <- env_or_null("GTA_DATA_PATH")
doi <- env_or_null("GTA_DOI")
doi_file <- env_or_null("GTA_DOI_FILE")

summarise_invalid_raw <- env_flag(
  "GTA_SUMMARISE_INVALID_RAW",
  default = FALSE
)

stop_on_missing_inputs <- env_flag(
  "GTA_STOP_ON_MISSING_INPUTS",
  default = TRUE
)

bootstrap_restore_renv <- env_flag(
  "GTA_BOOTSTRAP_RESTORE_RENV",
  default = TRUE
)

env_or_null <- function(x) {
  value <- Sys.getenv(x, unset = "")
  if (identical(value, "")) NULL else value
}

env_or_default <- function(x, default) {
  value <- Sys.getenv(x, unset = "")
  if (identical(value, "")) default else value
}

env_flag <- function(x, default = FALSE) {
  value <- tolower(Sys.getenv(x, unset = ""))
  
  if (identical(value, "")) {
    return(default)
  }
  
  value %in% c("true", "1", "yes", "y")
}

existing_paths <- list(
  raw_nominal_catch = env_or_null("GTA_RAW_NOMINAL_CATCH"),
  raw_data_georef = env_or_null("GTA_RAW_DATA_GEOREF"),
  raw_data_georef_effort = env_or_null("GTA_RAW_DATA_GEOREF_EFFORT"),
  tunaatlas_effort = env_or_null("GTA_TUNAATLAS_EFFORT"),
  tunaatlas_nominal = env_or_null("GTA_TUNAATLAS_NOMINAL"),
  tunaatlas_level0_catch = env_or_null("GTA_TUNAATLAS_LEVEL0_CATCH"),
  tunaatlas_level1_catch = env_or_null("GTA_TUNAATLAS_LEVEL1_CATCH"),
  tunaatlas_level2_catch = env_or_null("GTA_TUNAATLAS_LEVEL2_CATCH"),
  tunaatlas_services = env_or_null("GTA_TUNAATLAS_SERVICES")
)


# =============================================================================
# 1. DATA SOURCE PREPARATION
# =============================================================================

download_gta_data_from_doi <- function(
    doi,
    dst_data_dir,
    doi_file = NULL,
    cache_dir = "/cache"
) {
  
  if (is.null(doi) || !nzchar(doi)) {
    stop("A DOI must be provided.", call. = FALSE)
  }
  
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop(
      "Package 'jsonlite' is required for Zenodo downloads.",
      call. = FALSE
    )
  }
  
  if (!requireNamespace("curl", quietly = TRUE)) {
    stop(
      "Package 'curl' is required for Zenodo downloads.",
      call. = FALSE
    )
  }
  
  dir.create(
    dst_data_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    cache_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # Accepts:
  # - 10.5281/zenodo.20834708
  # - https://doi.org/10.5281/zenodo.20834708
  # - 20834708
  record_id <- sub("^.*zenodo\\.", "", doi)
  record_id <- sub("[/?#].*$", "", record_id)
  
  if (!grepl("^[0-9]+$", record_id)) {
    stop(
      "Could not extract the Zenodo record ID from DOI: ",
      doi,
      call. = FALSE
    )
  }
  
  api_url <- paste0(
    "https://zenodo.org/api/records/",
    record_id
  )
  
  message("Reading Zenodo metadata for record: ", record_id)
  
  metadata_raw <- tryCatch(
    curl::curl_fetch_memory(api_url)$content,
    error = function(e) {
      stop(
        "Could not retrieve Zenodo metadata: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  
  metadata <- jsonlite::fromJSON(
    rawToChar(metadata_raw),
    simplifyVector = FALSE
  )
  
  files <- metadata$files
  
  if (is.null(files) || length(files) == 0L) {
    stop(
      "No files found in Zenodo record ",
      record_id,
      ".",
      call. = FALSE
    )
  }
  
  file_names <- vapply(
    files,
    function(file) {
      if (!is.null(file$key)) {
        file$key
      } else if (!is.null(file$filename)) {
        file$filename
      } else {
        NA_character_
      }
    },
    character(1)
  )
  
  if (is.null(doi_file) || !nzchar(doi_file)) {
    
    if (length(files) != 1L) {
      stop(
        "The Zenodo record contains multiple files.\n",
        "Set GTA_DOI_FILE to one of:\n  - ",
        paste(file_names, collapse = "\n  - "),
        call. = FALSE
      )
    }
    
    selected_index <- 1L
    
  } else {
    
    selected_index <- match(doi_file, file_names)
    
    if (is.na(selected_index)) {
      stop(
        "Requested DOI file not found: ",
        doi_file,
        "\nAvailable files:\n  - ",
        paste(file_names, collapse = "\n  - "),
        call. = FALSE
      )
    }
  }
  
  selected_file <- files[[selected_index]]
  selected_name <- file_names[[selected_index]]
  
  download_url <- selected_file$links$download
  
  if (is.null(download_url)) {
    download_url <- selected_file$links$self
  }
  
  if (is.null(download_url) || !nzchar(download_url)) {
    stop(
      "No download URL found for Zenodo file: ",
      selected_name,
      call. = FALSE
    )
  }
  
  cached_file <- file.path(
    cache_dir,
    selected_name
  )
  
  if (
    file.exists(cached_file) &&
    !is.na(file.info(cached_file)$size) &&
    file.info(cached_file)$size > 0
  ) {
    message("Using cached Zenodo file: ", cached_file)
    
  } else {
    
    message("Downloading Zenodo file: ", selected_name)
    message("Cache destination: ", cached_file)
    
    tryCatch(
      curl::curl_download(
        url = download_url,
        destfile = cached_file,
        quiet = FALSE,
        mode = "wb"
      ),
      error = function(e) {
        unlink(cached_file, force = TRUE)
        
        stop(
          "Zenodo download failed: ",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }
  
  if (
    !file.exists(cached_file) ||
    is.na(file.info(cached_file)$size) ||
    file.info(cached_file)$size == 0
  ) {
    stop(
      "Downloaded file is missing or empty: ",
      cached_file,
      call. = FALSE
    )
  }
  
  extension <- tolower(tools::file_ext(cached_file))
  
  if (identical(extension, "zip")) {
    
    extract_gta_archive(
      archive = cached_file,
      dst_data_dir = dst_data_dir
    )
    
  } else {
    
    destination_file <- file.path(
      dst_data_dir,
      basename(cached_file)
    )
    
    copied <- file.copy(
      from = cached_file,
      to = destination_file,
      overwrite = TRUE
    )
    
    if (!copied) {
      stop(
        "Could not copy the downloaded file to: ",
        destination_file,
        call. = FALSE
      )
    }
    
    message("Downloaded file ready: ", destination_file)
  }
  
  invisible(dst_data_dir)
}

flatten_single_root_dir <- function(path) {
  entries <- list.files(
    path,
    all.files = FALSE,
    no.. = TRUE,
    full.names = TRUE
  )
  
  if (length(entries) == 1 && dir.exists(entries[1])) {
    root_dir <- entries[1]
    
    message("Flattening archive root directory: ", basename(root_dir))
    
    inner_entries <- list.files(
      root_dir,
      all.files = TRUE,
      no.. = TRUE,
      full.names = TRUE
    )
    
    for (entry in inner_entries) {
      target <- file.path(path, basename(entry))
      
      if (!file.rename(entry, target)) {
        if (dir.exists(entry)) {
          dir.create(target, recursive = TRUE, showWarnings = FALSE)
          file.copy(
            from = list.files(entry, all.files = TRUE, no.. = TRUE, full.names = TRUE),
            to = target,
            recursive = TRUE,
            overwrite = TRUE
          )
          unlink(entry, recursive = TRUE, force = TRUE)
        } else {
          file.copy(entry, target, overwrite = TRUE)
          unlink(entry, force = TRUE)
        }
      }
    }
    
    unlink(root_dir, recursive = TRUE, force = TRUE)
  }
  
  invisible(path)
}

extract_gta_archive <- function(archive, dst_data_dir) {
  if (!file.exists(archive)) {
    stop("Archive not found: ", archive, call. = FALSE)
  }
  
  message("Cleaning data directory: ", dst_data_dir)
  unlink(dst_data_dir, recursive = TRUE, force = TRUE)
  dir.create(dst_data_dir, recursive = TRUE, showWarnings = FALSE)
  
  message("Extracting archive: ", archive)
  
  status <- system2(
    command = "unzip",
    args = c("-q", "-o", archive, "-d", dst_data_dir)
  )
  
  if (!identical(status, 0L)) {
    stop("Archive extraction failed: ", archive, call. = FALSE)
  }
  
  flatten_single_root_dir(dst_data_dir)
  
  top_files <- list.files(dst_data_dir, recursive = FALSE, all.files = FALSE)
  
  message("Top-level files/directories after extraction: ", length(top_files))
  message("Data directory ready: ", dst_data_dir)
  
  invisible(dst_data_dir)
}

prepare_gta_data_source <- function(data_source = "auto",
                                    data_path = NULL,
                                    doi = NULL,
                                    doi_file = NULL,
                                    dst_data_dir = NULL) {
  
  if (!requireNamespace("here", quietly = TRUE)) {
    stop("Package 'here' is required before preparing the data source.", call. = FALSE)
  }
  
  if (is.null(dst_data_dir)) {
    dst_data_dir <- here::here("data", "GTA_2026")
  }
  
  data_source <- match.arg(
    data_source,
    choices = c("auto", "volume_dir", "volume_zip", "doi")
  )
  
  if (identical(data_source, "auto")) {
    
    if (dir.exists("/data/GTA_2026")) {
      message("Using mounted GTA data directory: /data/GTA_2026")
      return(normalizePath("/data/GTA_2026", mustWork = TRUE))
    }
    
    if (file.exists("/data/GTA_2026.zip")) {
      message("Using mounted GTA zip file: /data/GTA_2026.zip")
      
      extract_gta_archive(
        archive = "/data/GTA_2026.zip",
        dst_data_dir = dst_data_dir
      )
      
      return(normalizePath(dst_data_dir, mustWork = TRUE))
    }
    
    if (!is.null(doi)) {
      message("No mounted GTA data found. Downloading data from DOI: ", doi)
      dir.create(dst_data_dir, recursive = TRUE, showWarnings = FALSE)
      download_gta_data_from_doi(
        doi = doi,
        doi_file = doi_file,
        dst_data_dir = dst_data_dir
      )
      return(normalizePath(dst_data_dir, mustWork = TRUE))
    }
    
    stop(
      "No GTA data source found.\n",
      "Expected one of:\n",
      "  - mounted directory: /data/GTA_2026\n",
      "  - mounted zip:       /data/GTA_2026.zip\n",
      "  - explicit DOI via doi = '...'\n",
      call. = FALSE
    )
  }
  
  if (identical(data_source, "volume_dir")) {
    
    if (is.null(data_path)) {
      stop("data_path is required when data_source = 'volume_dir'.", call. = FALSE)
    }
    
    if (!dir.exists(data_path)) {
      stop("Mounted GTA data directory not found: ", data_path, call. = FALSE)
    }
    
    message("Using explicit GTA data directory: ", data_path)
    
    required_test_file <- file.path(
      data_path,
      "iotc_nominal_catch_firms_level0_2026-04-13.csv"
    )
    
    if (!file.exists(required_test_file)) {
      stop(
        "The GTA data directory exists, but the expected files are not at the top level.\n",
        "Missing test file: ", required_test_file, "\n",
        "Check that data_path points directly to the folder containing the raw files.",
        call. = FALSE
      )
    }
    
    return(normalizePath(data_path, mustWork = TRUE))
  }
  
  if (identical(data_source, "volume_zip")) {
    
    if (is.null(data_path)) {
      stop("data_path is required when data_source = 'volume_zip'.", call. = FALSE)
    }
    
    extract_gta_archive(
      archive = data_path,
      dst_data_dir = dst_data_dir
    )
    
    return(normalizePath(dst_data_dir, mustWork = TRUE))
  }
  
  if (identical(data_source, "doi")) {
    
    if (is.null(doi)) {
      stop("doi is required when data_source = 'doi'.", call. = FALSE)
    }
    
    dir.create(
      dst_data_dir,
      recursive = TRUE,
      showWarnings = FALSE
    )
    
    download_gta_data_from_doi(
      doi = doi,
      doi_file = doi_file,
      dst_data_dir = dst_data_dir
    )
    
    return(normalizePath(dst_data_dir, mustWork = TRUE))
  }
}


# =============================================================================
# 2. MAIN FUNCTION
# =============================================================================

run_gta_workflow <- function(steps_to_run = c("rawdata"),
                             summarise_invalid_raw = FALSE,
                             stop_on_missing_inputs = TRUE,
                             data_source = "auto",
                             data_path = NULL,
                             doi_file = NULL,
                             doi = NULL,
                             bootstrap_restore_renv = TRUE,
                             existing_paths = list()) {
  
  run_step <- function(step) {
    "all" %in% steps_to_run || step %in% steps_to_run
  }
  
  run_any_step <- function(steps) {
    "all" %in% steps_to_run || any(steps %in% steps_to_run)
  }
  
  default_existing_paths <- list(
    tunaatlas_qa_dbmodel = NULL,
    tunaatlas_qa_mappings = NULL,
    raw_nominal_catch = NULL,
    raw_data_georef = NULL,
    raw_data_georef_effort = NULL,
    tunaatlas_effort = NULL,
    tunaatlas_nominal = NULL,
    tunaatlas_level0_catch = NULL,
    tunaatlas_level1_catch = NULL,
    tunaatlas_level2_catch = NULL,
    tunaatlas_services = NULL
  )
  
  existing_paths <- utils::modifyList(default_existing_paths, existing_paths)
  env_existing_paths <- list(
    tunaatlas_qa_dbmodel = env_or_null("GTA_TUNAATLAS_QA_DBMODEL"),
    tunaatlas_qa_mappings = env_or_null("GTA_TUNAATLAS_QA_MAPPINGS"),
    raw_nominal_catch = env_or_null("GTA_RAW_NOMINAL_CATCH"),
    raw_data_georef = env_or_null("GTA_RAW_DATA_GEOREF"),
    raw_data_georef_effort = env_or_null("GTA_RAW_DATA_GEOREF_EFFORT"),
    tunaatlas_effort = env_or_null("GTA_TUNAATLAS_EFFORT"),
    tunaatlas_nominal = env_or_null("GTA_TUNAATLAS_NOMINAL"),
    tunaatlas_level0_catch = env_or_null("GTA_TUNAATLAS_LEVEL0_CATCH"),
    tunaatlas_level1_catch = env_or_null("GTA_TUNAATLAS_LEVEL1_CATCH"),
    tunaatlas_level2_catch = env_or_null("GTA_TUNAATLAS_LEVEL2_CATCH"),
    tunaatlas_services = env_or_null("GTA_TUNAATLAS_SERVICES")
  )
  
  env_existing_paths <- env_existing_paths[!vapply(env_existing_paths, is.null, logical(1))]
  existing_paths <- utils::modifyList(existing_paths, env_existing_paths)
  
  get_existing_or_stop <- function(object_name, existing_path, step_name) {
    if (exists(object_name, inherits = FALSE)) {
      return(get(object_name, inherits = FALSE))
    }
    
    if (!is.null(existing_path)) {
      return(existing_path)
    }
    
    warning(
      "Missing path for step '", step_name, "'.\n",
      "Either run the upstream workflow in the same execution, or provide the ",
      "corresponding existing path in `existing_paths`.",
      call. = FALSE
    )
    
    return(NULL)
  }
  
  # ---------------------------------------------------------------------------
  # Minimal setup and data-source detection
  # ---------------------------------------------------------------------------
  
  require(here)
  setwd(here::here())
  
  gta_data_dir <- prepare_gta_data_source(
    data_source = data_source,
    data_path = data_path,
    doi = doi,
    doi_file = doi_file,
    dst_data_dir = here::here("data", "GTA_2026")
  )
  
  # This option is read by bootstrap_preharmo.R.
  # It ensures that Docker volumes or unzipped data are used instead of falling
  # back to the Blue-Cloud cache path.
  options(
    gta.src_data_dir = gta_data_dir,
    gta_data_dir = gta_data_dir,
    gta.bootstrap_restore_renv = bootstrap_restore_renv
  )
  
  source("R/tunaatlas_scripts/pre-harmonization/bootstrap_preharmo.R")
  
  library(renv)
  
  if (bootstrap_restore_renv) {
    renv::restore()
  }
  
  required_packages <- c(
    "tinytex", "googledrive", "gsheet", "readr", "plotrix", "janitor",
    "dotenv", "data.table", "here", "xfun", "RPostgreSQL", "RPostgres", "DBI",
    "terra", "sf", "RSQLite", "ows4R", "sp", "flextable", "dplyr", "stringr",
    "tibble", "bookdown", "knitr", "purrr", "readxl", "rlang", "kableExtra",
    "tidyr", "ggplot2", "fs", "stats", "RColorBrewer", "cowplot", "tmap",
    "curl", "officer", "reshape2", "tools", "plogr", "futile.logger",
    "lubridate", "geoflow"
  )
  
  load_required_package <- function(package) {
    if (!require(package, character.only = TRUE)) {
      stop("Package could not be loaded: ", package, call. = FALSE)
    }
  }
  
  invisible(lapply(unique(required_packages), load_required_package))
  
  # Settings: the single .env at the repository root (template: env.example).
  # The geoflow configurations load it too, so a run cannot go without it.
  env_file <- here::here(".env")
  if (!file.exists(env_file)) {
    stop(
      "No .env at the repository root: copy env.example to .env and fill it in ",
      "(docker/run_workflow.sh mounts it into the workflow container).",
      call. = FALSE
    )
  }
  dotenv::load_dot_env(file = env_file)
  old_env_files <- c("docker_local.env.compose", "zenodo_secrets.env")
  old_env_files <- old_env_files[file.exists(here::here(old_env_files))]
  if (length(old_env_files) > 0) {
    warning(
      paste(old_env_files, collapse = ", "),
      " is no longer read: its values belong in .env.",
      call. = FALSE, immediate. = TRUE
    )
  }
  
  source(here::here("workflow/launchers/running_time_of_workflow.R"))
  source(here::here("workflow/launchers/rename_job_folder.R"))
  source(here::here("workflow/launchers/workflow_helpers.R"))
  
  setwd(here::here())
  
  # ---------------------------------------------------------------------------
  # Mandatory JSON input checks
  # ---------------------------------------------------------------------------
  
  preharmo_json_files <- c(
    "config/geoflow/raw_nominal_catch.json",
    "config/geoflow/raw_catch.json",
    "config/geoflow/raw_effort.json"
  )
  
  message("Checking pre-harmonisation JSON input files before launching workflows...")
  
  preharmo_check <- check_files_from_json(
    json_files = preharmo_json_files,
    data_dir = "data"
  )
  
  if (length(preharmo_check$missing) > 0) {
    missing_message <- paste(
      "Missing required input files detected before workflow launch:",
      paste0("  - ", preharmo_check$missing, collapse = "\n"),
      sep = "\n"
    )
    
    if (stop_on_missing_inputs) {
      stop(missing_message, call. = FALSE)
    }
    
    warning(missing_message, call. = FALSE)
  }
  
  # ---------------------------------------------------------------------------
  # Pre-harmonisation workflows
  # ---------------------------------------------------------------------------
  if (run_any_step(c("DB"))) {
    
    tunaatlas_qa_dbmodel_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/db_model_codelists.json"),
      requires_db = TRUE,
      rename_suffix = "_qa_dbmodel_codelists_final"
    )
    
    running_time_of_workflow(tunaatlas_qa_dbmodel_path)
    
    tunaatlas_qa_mappings_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/db_mappings.json"),
      requires_db = TRUE,
      rename_suffix = "_qa_mappings_final"
    )
    
    running_time_of_workflow(tunaatlas_qa_mappings_path)
  }
  
  if (run_any_step(c("rawdata", "raw_nominal"))) {
    raw_nominal_catch <- run_geoflow_workflow(
      file = here::here("config/geoflow/raw_nominal_catch.json"),
      rename_suffix = "_raw_nominal_catch_2026_final"
    )
    
    running_time_of_workflow(raw_nominal_catch)
    
    if (summarise_invalid_raw) {
      summarise_invalid_raw_data(raw_nominal_catch)
    }
  }
  
  if (run_any_step(c("rawdata", "raw_effort"))) {
    raw_data_georef_effort <- run_geoflow_workflow(
      file = here::here("config/geoflow/raw_effort.json"),
      rename_suffix = "_raw_data_georef_effort_final"
    )
    
    running_time_of_workflow(raw_data_georef_effort)
    
    if (summarise_invalid_raw) {
      summarise_invalid_raw_data(raw_data_georef_effort)
    }
  }
  
  if (run_any_step(c("rawdata", "raw_georef"))) {
    raw_data_georef <- run_geoflow_workflow(
      file = here::here("config/geoflow/raw_catch.json"),
      rename_suffix = "_raw_data_georef_final"
    )
    
    running_time_of_workflow(raw_data_georef)
    
    if (summarise_invalid_raw) {
      summarise_invalid_raw_data(raw_data_georef)
    }
  }
  
  if (run_step("qa_rmd")) {
    raw_nominal_catch <- get_existing_or_stop(
      "raw_nominal_catch",
      existing_paths$raw_nominal_catch,
      "qa_rmd / raw nominal"
    )
    
    raw_data_georef <- get_existing_or_stop(
      "raw_data_georef",
      existing_paths$raw_data_georef,
      "qa_rmd / raw georef"
    )
    
    raw_data_georef_effort <- get_existing_or_stop(
      "raw_data_georef_effort",
      existing_paths$raw_data_georef_effort,
      "qa_rmd / raw effort"
    )
    
    # Reports of the raw datasets, from their core functions, with the sample
    # outputs of these jobs (workflow/launchers/rawdata_reports.R)
    source(here::here("workflow/launchers/rawdata_reports.R"))
    update_rawdata_reports(c(raw_nominal_catch, raw_data_georef, raw_data_georef_effort))
  }
  
  # ---------------------------------------------------------------------------
  # Harmonised dataset generation
  # ---------------------------------------------------------------------------
  
  if (run_step("effort")) {
    tunaatlas_effort_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/effort.json"),
      rename_suffix = "new_efforts_final"
    )
  }
  
  if (run_step("nominal")) {
    tunaatlas_nominal_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/nominal_catch.json"),
      rename_suffix = "nominal_final"
    )
  }
  
  if (run_step("level0")) {
    tunaatlas_level0_catch_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/catch_level0.json"),
      rename_suffix = "level_0_catch_2026"
    )
  }
  
  if (run_step("level1")) {
    tunaatlas_level1_catch_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/catch_level1.json"),
      rename_suffix = "level_1_catch_2026"
    )
  }
  
  if (run_step("level2")) {
      
    tunaatlas_level2_catch_path <- run_geoflow_workflow(
      file = here::here("config/geoflow/catch_level2.json"),
      rename_suffix = "level_2_catch_2026"
    )

  }
  
  # ---------------------------------------------------------------------------
  # Summaries: one global step, after all the levels
  # ---------------------------------------------------------------------------
  
  if (run_step("summaries")) {
    # One summary per catch level, each from the job of this run or, when the
    # level was not run here, from `existing_paths`. A failed summary does not
    # stop the others; they are listed at the end.
    summary_levels <- list(
      level0 = "config/geoflow/catch_level0.json",
      level1 = "config/geoflow/catch_level1.json",
      level2 = "config/geoflow/catch_level2.json"
    )
    summary_failures <- character(0)
    for (level in names(summary_levels)) {
      # The job of this run when the level ran here (checked in this frame:
      # get_existing_or_stop() cannot see the variables of this function)
      run_var <- sprintf("tunaatlas_%s_catch_path", level)
      job_path <- if (exists(run_var, inherits = FALSE)) {
        get(run_var, inherits = FALSE)
      } else {
        existing_paths[[sprintf("tunaatlas_%s_catch", level)]]
      }
      if (is.null(job_path)) {
        message("Summary of ", level, " skipped: not run here and no existing job given.")
        next
      }
      done <- tryCatch({
        run_step_summary(
          workflow_file = summary_levels[[level]],
          workflow_output = job_path,
          source_authority = "all"
        )
        TRUE
      }, error = function(e) {
        message("Summary of ", level, " failed: ", conditionMessage(e))
        FALSE
      })
      if (!done) summary_failures <- c(summary_failures, level)
    }
    if (length(summary_failures) > 0) {
      warning("Summaries failed for: ", paste(summary_failures, collapse = ", "),
              call. = FALSE, immediate. = TRUE)
    }
  }
  
  # ---------------------------------------------------------------------------
  # Quality control and comparison reports
  # ---------------------------------------------------------------------------
  
  if (run_step("reports")) {
    tunaatlas_nominal_path <- get_existing_or_stop(
      "tunaatlas_nominal_path",
      existing_paths$tunaatlas_nominal,
      "reports / nominal"
    )
    
    tunaatlas_level2_catch_path <- get_existing_or_stop(
      "tunaatlas_level2_catch_path",
      existing_paths$tunaatlas_level2_catch,
      "reports / level2"
    )
    
    # Outputs in GTA_REPORTS_DIR (default data/). GTA_REPORTS_USE_CACHE=false
    # writes no cache next to the step snapshots (CI: limited disk). Each
    # check runs on its own: one failing does not stop the other.
    reports_dir <- Sys.getenv("GTA_REPORTS_DIR", "data")
    reports_use_cache <- !identical(tolower(Sys.getenv("GTA_REPORTS_USE_CACHE", "true")), "false")
    dir.create(reports_dir, recursive = TRUE, showWarnings = FALSE)
    report_failures <- character(0)

    # Entity directories of a job (one per entity of its configuration)
    job_entities <- function(job_path) {
      if (!grepl("^(/|~)", job_path)) job_path <- here::here(job_path)
      list.dirs(file.path(job_path, "entities"), recursive = FALSE, full.names = TRUE)
    }

    # 1. Totals of the nominal catch (after its SBF filter) compared with the
    # totals of each level 2 processing step
    done <- tryCatch({
      source(here::here("R/tunaatlas_scripts/checks/plot_diffs_from_nominal_files.R"))
      nominal_sums <- file.path(job_entities(tunaatlas_nominal_path)[1],
                                "Markdown/Filtering_SBF_data")
      comparisons <- c(
        "sums_species.csv" = file.path(nominal_sums, "sums_species.csv"),
        "sums_source_auth.csv" = file.path(nominal_sums, "sums_source_auth.csv"),
        "sums.csv" = file.path(nominal_sums, "sums.csv")
      )
      res <- plot_diffs_from_nominal_files(
        main_dir = file.path(job_entities(tunaatlas_level2_catch_path)[1], "Markdown"),
        comparison_files = comparisons,
        value_col = "sum_t",
        filter_list = list(
          sums_species = c("YFT", "SKJ", "BET", "SWO", "ALB", "SBF"),
          sums_source_auth = NULL,
          sums = NULL
        )
      )
      ggplot2::ggsave(
        filename = file.path(reports_dir, "plot_diffs_from_nominal.png"),
        plot = res$diff_plots$sums,
        width = 16,
        height = 12,
        dpi = 150
      )
      TRUE
    }, error = function(e) {
      message("Report 'differences with the nominal totals' failed: ", conditionMessage(e))
      FALSE
    })
    if (!done) report_failures <- c(report_failures, "plot_diffs_from_nominal_files")

    # 2. Share of the strata where georeferenced catch > nominal catch, after
    # each level 2 processing step, for every level 2 entity
    done <- tryCatch({
      source(here::here("R/tunaatlas_scripts/checks/check_georef_vs_nominal_entity.R"))
      for (entity_dir in job_entities(tunaatlas_level2_catch_path)) {
        res <- run_analysis(entity_dir, use_cache = reports_use_cache)
        out <- file.path(reports_dir, paste0("check_georef_vs_nominal_", basename(entity_dir)))
        saveRDS(res, paste0(out, ".rds"))
        file.copy(file.path(entity_dir, "georef_sup_nom_analysis",
                            "plot_georef_vs_nominal_evolution.png"),
                  paste0(out, ".png"), overwrite = TRUE)
      }
      TRUE
    }, error = function(e) {
      message("Report 'georeferenced vs nominal catch' failed: ", conditionMessage(e))
      FALSE
    })
    if (!done) report_failures <- c(report_failures, "check_georef_vs_nominal_entity")

    if (length(report_failures) > 0) {
      stop("Reports failed: ", paste(report_failures, collapse = ", "), call. = FALSE)
    }
  }
  

  # OGC Services ------------------------------------------------------------

  if (run_any_step(c("services"))) {
    # geoflow unloads the variables of its env file at the end of each
    # workflow: reload .env for the GeoServer, database and Zenodo settings
    dotenv::load_dot_env(file = here::here(".env"))
    source(here::here("workflow/actions/ensure_geoserver_ready.R"))
    source(here::here("docker/patches/patch-zen4r-upload-error.R"))
    ensure_geoserver_ready()
    tunaatlas_services <- run_geoflow_workflow(
      file = here::here("config/geoflow/services.json"),
      requires_db = TRUE,
      rename_suffix = "_qa_services"
    )
    
    running_time_of_workflow(tunaatlas_services)
  }
  

  # Paths -------------------------------------------------------------------

  
  
  output_paths <- list(
    gta_data_dir = gta_data_dir,
    tunaatlas_qa_dbmodel = if (exists("tunaatlas_qa_dbmodel_path", inherits = FALSE)) tunaatlas_qa_dbmodel_path else NULL,
    tunaatlas_qa_mappings = if (exists("tunaatlas_qa_mappings_path", inherits = FALSE)) tunaatlas_qa_mappings_path else NULL,
    raw_nominal_catch = if (exists("raw_nominal_catch", inherits = FALSE)) raw_nominal_catch else NULL,
    raw_data_georef = if (exists("raw_data_georef", inherits = FALSE)) raw_data_georef else NULL,
    raw_data_georef_effort = if (exists("raw_data_georef_effort", inherits = FALSE)) raw_data_georef_effort else NULL,
    tunaatlas_effort = if (exists("tunaatlas_effort_path", inherits = FALSE)) tunaatlas_effort_path else NULL,
    tunaatlas_nominal = if (exists("tunaatlas_nominal_path", inherits = FALSE)) tunaatlas_nominal_path else NULL,
    tunaatlas_level0_catch = if (exists("tunaatlas_level0_catch_path", inherits = FALSE)) tunaatlas_level0_catch_path else NULL,
    tunaatlas_level1_catch = if (exists("tunaatlas_level1_catch_path", inherits = FALSE)) tunaatlas_level1_catch_path else NULL,
    tunaatlas_level2_catch = if (exists("tunaatlas_level2_catch_path", inherits = FALSE)) tunaatlas_level2_catch_path else NULL,
    tunaatlas_services = if (exists("tunaatlas_services", inherits = FALSE)) tunaatlas_services else NULL
  )
  
  message("Selected GTA workflow steps completed: ", paste(steps_to_run, collapse = ", "))
  
  invisible(output_paths)
}


# =============================================================================
# 3. INTERACTIVE EXECUTION
# =============================================================================

if (sys.nframe() == 0) {
  run_gta_workflow(
    steps_to_run = steps_to_run,
    summarise_invalid_raw = summarise_invalid_raw,
    stop_on_missing_inputs = stop_on_missing_inputs,
    data_source = data_source,
    data_path = data_path,
    doi = doi,
    doi_file = doi_file,
    bootstrap_restore_renv = bootstrap_restore_renv,
    existing_paths = existing_paths
  )
}

# =============================================================================
