#' Tidy and map a harmonised raw dataset to the CWP code lists
#'
#' Second step of the raw datasets, after their gta_rawdata_*() function:
#' removes the negative or null values and, for the georeferenced datasets,
#' the rows not on a monthly period, the implausible converted data and the
#' mislocated data (on land, or not on the CWP grid); standardises the units;
#' maps the codes of the tRFMOs to the CWP code lists (map_codelists_no_DB());
#' for catch, keeps the species under the mandate of the tRFMOs; aggregates.
#' This is the body of the geoflow action Tidying_and_mapping_data, moved as is.
#'
#' @param dataset The harmonised dataset: a data frame, or the path to the CSV.
#' @param opts List of options (fact is set from the columns).
#' @param nominal Whether the dataset is a nominal catch dataset (no spatial
#'   or monthly curation).
#' @param max_conversion_factor CSV of the maximal conversion factors, used to
#'   find implausible converted data (step skipped if the file is missing).
#' @param species_mapping_file CSV of the species under the mandate of each
#'   tRFMO (fdi-mappings cross-term/codelist_mapping_source_authority_species.csv),
#'   downloaded if missing.
#' @param recap_each_step Write the summary of each step.
#' @param data_dir Folder where the removed or unmapped data are written.
#' @return The tidied and mapped dataset (data frame, dates as Date).
#' @export
gta_tidy_raw_dataset <- function(dataset, opts = list(), nominal = FALSE,
                                 max_conversion_factor = here::here("data/max_conversion_factor.csv"),
                                 species_mapping_file = here::here("data", "fdi-mappings", "cross-term",
                                                                   "codelist_mapping_source_authority_species.csv"),
                                 recap_each_step = TRUE, data_dir = "data") {
  con <- NULL   # used only by the jurisdiction check, which is disabled
  stepLogger <- function(level, step, msg) {
    log_info(sprintf("LEVEL %s => STEP %s: %s", level, step, msg))
  }
  stepnumber <- 1
  df_to_load <- as.data.frame(gta_data(dataset, reader = function(path) readr::read_csv(path, guess_max = 0))) %>%
    mutate(measurement_value = as.numeric(measurement_value))
  
  `%notin%` <- Negate(`%in%`)
  
  if("species" %notin% colnames(df_to_load)){
    fact = "effort"
    opts$fact <- "effort"
  } else {
    fact = "catch"
    opts$fact <- "catch"
    
  }
  
  if(recap_each_step){
    CWP.dataset::function_recap_each_step(
      "rawdata",
      df_to_load)
  }
  
  georef_dataset <- df_to_load
  georef_dataset$measurement_unit <- as.character(georef_dataset$measurement_unit)
  if(!is.na(any(georef_dataset$measurement_unit) == "TRUE")) if(any(georef_dataset$measurement_unit) == "TRUE") georef_dataset[(georef_dataset$measurement_unit) == "TRUE",]$measurement_unit <- "t"
  
  #--------Negative or null values ------------------------------------------------------------------------------------------------------------------------------------
  # Negative or null values 
  #-----------------------------------------------------------------------------------------------------------------------------------------------------------
  
  negative_values <- georef_dataset %>% dplyr::filter(measurement_value <= 0)
  georef_dataset <- georef_dataset %>% dplyr::filter(measurement_value > 0)
  if(nrow(negative_values)!=0){
    if(recap_each_step){
      CWP.dataset::function_recap_each_step("negative_values",georef_dataset,paste0("In this step,handle negative values in the measurement_values of the data"))
      
      readr::write_csv(negative_values,file.path(data_dir, "negative_values.csv"))
      
    }
  }
  
  
  
  if (!isTRUE(nominal)){
    
    # ---------- Not displayed monthly (external CSV) ------------------------------
    is_monthly_period <- function(time_start, time_end) {
      # montly if :
      # - time_start = first day month
      # - time_end = dernier day same month mois
      # - and time_end >= time_start
      ts <- as.Date(time_start)
      te <- as.Date(time_end)
      
      last_day <- as.Date(format(ts, "%Y-%m-01"))
      last_day <- as.Date(format(last_day + 32, "%Y-%m-01")) - 1
      
      ok <- !is.na(ts) & !is.na(te) &
        te >= ts &
        format(ts, "%d") == "01" &
        te == last_day
      
      ok
    }
    
    stepLogger(level = 0, step = stepnumber, msg = "Check monthly periods and filter non-monthly rows")
    stepnumber <- stepnumber + 1
    
    monthly_ok <- is_monthly_period(georef_dataset$time_start, georef_dataset$time_end)
    
    not_displayed_monthly <- georef_dataset[!monthly_ok | is.na(monthly_ok), , drop = FALSE]
    
    # Save for report
    if (is.data.frame(not_displayed_monthly) && nrow(not_displayed_monthly) > 0) {
      readr::write_csv(not_displayed_monthly, file.path(data_dir, "not_displayed_monthly.csv"))
      
      if (recap_each_step) {
        CWP.dataset::function_recap_each_step(
          "not_displayed_monthly",
          georef_dataset[monthly_ok, , drop = FALSE],
          "In this step, we detect rows that are not reported on a monthly time period (time_start/time_end not matching a full calendar month). These rows are excluded from the mapped dataset and saved in data/not_displayed_monthly.csv.",
          "is_monthly_period"
        )
      }
    }
    
    # Keep only monthly rows
    georef_dataset <- georef_dataset[which(monthly_ok), , drop = FALSE]
    
    # Curation absurd converted data ------------------------------------------ not really usefull anymore
    stepLogger(level = 0, step = stepnumber, msg = "Curation absurd converted data")
    stepnumber = stepnumber+1
    if(file.exists(max_conversion_factor)){
    curation_absurd_converted_data_list <-
      curation_absurd_converted_data(georef_dataset = georef_dataset,
                                     max_conversion_factor = max_conversion_factor)
    
    georef_dataset <- curation_absurd_converted_data_list$georef_dataset
    
    if(exists("not_conform_conversion_factors")){
      rm(not_conform_conversion_factors)
    }
    
    not_conform_conversion_factors <- curation_absurd_converted_data_list$conversion_factor_not_to_keep
    
    if(nrow(not_conform_conversion_factors) != 0){
      
      CWP.dataset::function_recap_each_step(
        "Removing_absurd_nomt",
        georef_dataset,
        "In this step, we target implausible data. We check data having declaration both in NOMT and MTNO and if the conversion factor is implausible.
					   We either remove NOMT strata which corresponds to MTNO declaration implausible or me remove the corresponding MTNO data. More details are available in the pdf file attached.",
        "curation_absurd_converted_data"
      )
      readr::write_csv(not_conform_conversion_factors, file.path(data_dir, "not_conform_conversion_factors.csv"))
      
    }
    }
    
    #----------Standardizing unit of measures---------------------------------------------------------------------------------------------------------------------------
    stepLogger(level = 0, step = stepnumber, msg = "Standardizing unit of measures")
    stepnumber = stepnumber+1
    #-------------------------------------------------------------------------------------------------------------------------------------
    
    # georef_dataset$measurement_unit[which(georef_dataset$measurement_unit == "MTNO")]<-"t"
    # georef_dataset$measurement_unit[which(georef_dataset$measurement_unit == "NOMT")]<-"no"
    # georef_dataset<-georef_dataset[!(georef_dataset$measurement_unit=="NOMT"),]
    
    # 
    unit_weight_to_remap = c("MT", "MTNO")
    unit_number_to_remap = c("NO", "NOMT")
    georef_dataset <- georef_dataset %>%
      dplyr::mutate(
        measurement_unit = case_when(
          measurement_unit %in% unit_weight_to_remap ~ "t",
          measurement_unit %in% unit_number_to_remap ~ "no",
          TRUE ~ measurement_unit
        )
      )
    
    # -----------spatial_curation_data_mislocated------------------------------------------------------
    
    
    stepLogger(level = 0, step = stepnumber, msg = sprintf("Reallocation of mislocated data  (i.e. on land areas or without any spatial information) (data with no spatial information have the dimension 'geographic_identifier' set to 'UNK/IND' or 'NA'). Option is: [%s] ", opts$action_on_mislocated))
    stepnumber = stepnumber+1
    
    
    spatial_curation_data_mislocated_list <- spatial_curation_data_mislocated(config = NULL,df = georef_dataset,action_on_mislocated = "remove")
    
    if(exists("areas_in_land")){
      rm(areas_in_land)
    }
    
    georef_dataset <- spatial_curation_data_mislocated_list$dataset
    areas_in_land <- spatial_curation_data_mislocated_list$areas_in_land
    dataset_not_cwp_grid <- spatial_curation_data_mislocated_list$dataset_not_cwp_grid
    
    if (!is.null(areas_in_land) && is.data.frame(areas_in_land) && nrow(areas_in_land) != 0) {
      
      if(recap_each_step){
        CWP.dataset::function_recap_each_step(
          "Realocating_removing_mislocated_data",
          georef_dataset,
          "In this step, the mislocated data is hanlded. Either removed, reallocated or let alone, the data on continent and the data outside the competent rfmo area are targeted. ",
          "spatial_curation_data_mislocated"
        )
        readr::write_csv(areas_in_land,file.path(data_dir, "areas_in_land.csv"))
      }
      gc()
      
      
    }
    if (!is.null(dataset_not_cwp_grid) && is.data.frame(dataset_not_cwp_grid) && nrow(dataset_not_cwp_grid) != 0) {
      
      if(recap_each_step){
        CWP.dataset::function_recap_each_step(
          "Realocating_removing_mislocated_data",
          georef_dataset,
          "In this step, the mislocated data is hanlded. Either removed, reallocated or let alone, the data on continent and the data outside the competent rfmo area are targeted. ",
          "spatial_curation_data_mislocated"
        )
        readr::write_csv(dataset_not_cwp_grid,file.path(data_dir, "removed_irregular_areas.csv"))
        # names_list_irregular_areas <-
        #   c("dataset_not_cwp_grid") #file we want to save
        # 
        # try(lapply(names_list_irregular_areas, function_write_RDS))
        
      }
      gc()
      
      
    }
    
    
    if(!is.null(NULL)){
      
      # Outside juridiction -----------------------------------------------------
      
      function_outside_juridiction <- function_outside_juridiction(georef_dataset,con)
      if(exists("outside_juridiction")){
        rm(outside_juridiction)
      }
      
      georef_dataset <- function_outside_juridiction$georef_dataset
      outside_juridiction <- function_outside_juridiction$outside_juridiction
      
      if(!is.null(outside_juridiction) && is.data.frame(outside_juridiction) && nrow(outside_juridiction) != 0) {
        
        if(recap_each_step){
          CWP.dataset::function_recap_each_step(
            "outside_juridiction",
            georef_dataset,
            paste0(
              "In this step, we handle areas that does not match with the shape of the source_authority declaring"
            ) ,
            "function_outside_juridiction",
          )
          readr::write_csv(outside_juridiction,file.path(data_dir, "outside_juridiction.csv"))
          
        }
        
      }
      
    }
    
    files_to_check <- c(file.path(data_dir, "not_conform_conversion_factors.csv"),
                        file.path(data_dir, "removed_irregular_areas.csv"),
                        file.path(data_dir, "areas_in_land.csv"),
                        file.path(data_dir, "outside_juridiction.csv"),
                        file.path(data_dir, "not_mapped_total.csv"),
                        file.path(data_dir, "not_displayed_monthly.csv"))
    
    if(any(file.exists(files_to_check))) {
      parameter_directory <- getwd()
      base::options(knitr.duplicate.label = "allow")
    }
    
    
  }
  
  
  #----------Map code lists -------------------------------------------------------------------------------------------------------------------------------------------------
  #Map to CWP standard codelists (if not provided by tRFMO according to the CWP RH standard data exchange format)
  #--------------------------------------------------------------------------------------------------------------------------------------------------------------------------
  options("OutDec" = ".")
  if(opts$fact == "effort"){
    source_authority_to_map <- c("CCSBT", "IATTC", "WCPFC", "IOTC", "ICCAT")
  } else {
    source_authority_to_map <-  c("CCSBT", "IATTC", "WCPFC")
  }
  
  if(any(unique(georef_dataset$source_authority)%in%source_authority_to_map)){
    stepLogger(level = 0, step = stepnumber, msg = "Map to CWP standard codelists (if not provided by tRFMO according to the CWP RH standard data exchange format)")
    stepnumber = stepnumber+1
    log_info("Reading the CSV containing the dimensions to map + the names of the code list mapping datasets. Code list mapping datasets must be available in the database.")
    # mapping_csv_mapping_datasets_url <- "https://raw.githubusercontent.com/fdiwg/fdi-mappings/main/global/firms/gta/codelist_mapping_rfmos_to_global.csv"
    # mapping_dataset <-read.csv(mapping_csv_mapping_datasets_url,stringsAsFactors = F,colClasses = "character")
    log_info("Mapping code lists of georeferenced datasets...")
    # mapping_codelist <-map_codelists(con, opts$fact, mapping_dataset = mapping_dataset,dataset_to_map = georef_dataset, mapping_keep_src_code,summary_mapping = TRUE,source_authority_to_map = source_authority_to_map) #this map condelist function is to retrieve the mapping dataset used
    mapping_codelist <-map_codelists_no_DB(opts$fact, mapping_dataset = "https://raw.githubusercontent.com/fdiwg/fdi-mappings/main/global/firms/gta/codelist_mapping_rfmos_to_global.csv", 
                                           dataset_to_map = georef_dataset, 
                                           mapping_keep_src_code = FALSE, summary_mapping = TRUE, source_authority_to_map) 
    
    
    georef_dataset <- mapping_codelist$dataset_mapped
    
    
    if(fact == "catch"){
      georef_dataset <- georef_dataset %>% dplyr::mutate(fishing_fleet = ifelse(fishing_fleet == "UNK", "NEI", fishing_fleet),
                                                         species = ifelse(species == "UNK", "MZZ", species),
                                                         gear_type = ifelse(gear_type == "UNK", "99.9", gear_type))
    } else {
      georef_dataset <- georef_dataset %>% dplyr::mutate(fishing_fleet = ifelse(fishing_fleet == "UNK", "NEI", fishing_fleet),
                                                         gear_type = ifelse(gear_type == "UNK", "99.9", gear_type))
      
    }
    
    log_info("Mapping code lists of datasets OK")
    
    
    if(recap_each_step){
      
      recap_mapping <- mapping_codelist$recap_mapping
      stats_total <- mapping_codelist$stats_total
      not_mapped_total <- mapping_codelist$not_mapped_total
      
      readr::write_csv(not_mapped_total,file.path(data_dir, "not_mapped_total.csv"))
      readr::write_csv(recap_mapping,file.path(data_dir, "recap_mapping.csv"))
      
      log_info("Saving recap of mapping ok")
      
      CWP.dataset::function_recap_each_step(
        "mapping_codelist",
        georef_dataset,
        "This step is to map all the data with the same codes for gears, species, and fishingfleet,
	that is to say, to put all the data coming from different RFMOs in the same langage with the same
	codes. Coding systems and nomenclatures used to describe the data may differ according to tRFMOs.
	Codes used by the tuna RFMOs in their respective datasets were mapped with global code lists for
	gear (ISSCFG), flag (ISO3 countries codes), and species (ASFIS). Some codes could not be mapped
	to standard code lists, for some tRFMOs own-defined codes that usually are aggregation of existing
	codes (e.g. flag 'IDPH' standing for Indonesia and Philippines within WCPFC or the species 'Otun'
	standing for other tuna within for ICCAT). In those cases, the code was set to UNK (Unknown). For
	species and gears, these codes were mapped with more aggregated code lists, i.e. resp. group of species
	and groups of gears.",
        "map_codelists"
      )
      
      df_mapping_final_this_dimension <- recap_mapping %>%
        dplyr::filter(source_authority %in% unique(georef_dataset$source_authority))
      gc()
      
    }
    
  }
  
  
  # Temporary patch for ASFIS RMJ --> RMM
  if(fact == "catch"){
    georef_dataset <- georef_dataset %>% dplyr::mutate(species = case_when(species == "RMJ" ~ "RMM", TRUE ~ species))
    
    # Filtering on species under mandate --------------------------------------
    # done base on mapping between source_authority (tRFMO) and species
    stepLogger(level = 0, step = stepnumber, msg = "Filtering on species under mandate, targeted by GTA")
    stepnumber = stepnumber +1
    #url_asfis_list <- "https://raw.githubusercontent.com/fdiwg/fdi-codelists/main/global/firms/gta/cl_species_level0.csv"
    
    mapping_file <- species_mapping_file
    
    if (!file.exists(mapping_file)) {
      
      dir.create(
        dirname(mapping_file),
        recursive = TRUE,
        showWarnings = FALSE
      )
      
      utils::download.file(
        "https://raw.githubusercontent.com/fdiwg/fdi-mappings/main/cross-term/codelist_mapping_source_authority_species.csv",
        mapping_file,
        mode = "wb"
      )
    }
    
    species_to_be_kept_by_rfmo_in_level0 <-
      readr::read_csv(mapping_file) %>%
      dplyr::distinct()
    georef_dataset <- georef_dataset %>% dplyr::inner_join(species_to_be_kept_by_rfmo_in_level0, 
                                                           by = c("species" = "species", "source_authority" = "source_authority"))
    
    if(recap_each_step){
      CWP.dataset::function_recap_each_step(
        "Filtering species",
        georef_dataset,
        paste0(
          "Filtering species on the base of the file ",
          "https://raw.githubusercontent.com/fdiwg/fdi-mappings/main/cross-term/codelist_mapping_source_authority_species.csv",
          " to keep only the species under mandate of tRFMOs. This file contains " ,
          as.character(length(nrow(
            species_to_be_kept_by_rfmo_in_level0
          ))),
          " species."
        ),
        "inner_join"  ,
        NULL
      )
    }
  }
  
  
  # Adding measurement column for CWP standards ----------------------------
  
  georef_dataset$measurement <- rep(as.character(opts$fact), nrow(georef_dataset))
  
  # Final tidying -----------------------------------------------------------
  
  
  
  
  #we do an aggregation by dimensions
  dataset <-
    georef_dataset %>% group_by(.dots = setdiff(colnames(georef_dataset), "measurement_value")) %>% dplyr::summarise(measurement_value =
                                                                                                                       sum(measurement_value))
  
  log_info("LEVEL %s => STEP aggregated")
  
  dataset <- data.frame(dataset)
  
  #@eblondel additional formatting for next time support
  dataset$time_start <- as.Date(dataset$time_start)
  dataset$time_end <- as.Date(dataset$time_end)
  dataset
}
