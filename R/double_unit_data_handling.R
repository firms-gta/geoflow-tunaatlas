double_unit_data_handling = function(con, entity, config,fact,unit_conversion_csv_conversion_factor_url,unit_conversion_codelist_geoidentifiers_conversion_factors,mapping_map_code_lists = FALSE, georef_dataset){
  
  ## For catches: Convert MTNO to MT and remove NOMT (we do not keep the data that were expressed in number with corresponding value in weight)
  #@juldebar => see what to do with redundant action in Level 0 workflow
  #@eblondel => to refactor to align on standard units
  if (fact=="catch"){
    log_info("Dealing with cacth => Removing old NOMT / MTNO units if any")
    georef_dataset$measurement_unit[which(georef_dataset$measurement_unit == "MTNO")]<-"t"
    georef_dataset<-georef_dataset[!(georef_dataset$measurement_unit=="NOMT"),]
  } else if (fact=="effort"){
    log_info("Dealing with effort => harmonization of units")
    ## For efforts: 
    # A stratum may be expressed in several units.
    # If it is expressed in at least one of the standard units, the standard unit is kept and the other units are removed.
    # If it is expressed in none of the standard units:
    # - if a conversion factor exists for at least one of the units, that unit is kept and the others are removed;
    # - otherwise all the available units are kept.
    
    column_names_df_input<-colnames(georef_dataset)
    vector_standard_effortunits<-c("HOOKS","FDAYS")
    
    # get the units available in each stratum, separated by commas
    df_units_available_in_strata<-aggregate(measurement_unit ~., georef_dataset[,setdiff(colnames(georef_dataset),c("value","schooltype","unit_src_code","gear_src_code"))], toString)
    
    colnames(df_units_available_in_strata)[which(names(df_units_available_in_strata) == "measurement_unit")] <- "units_available"
    
    # Check for each strata if it is expressed in at least 1 of the standard unit
    df_units_available_in_strata$standard_unit_available_in_strata <- grepl(paste(vector_standard_effortunits,collapse="|"),df_units_available_in_strata$units_available)
    
    # Merge with dataset
    georef_dataset<-left_join(georef_dataset,df_units_available_in_strata)
    
    # Check if there is a conversion factor available for the strata
    df_conversion_factor$conversion_factor_available_in_line<-TRUE
    georef_dataset<-left_join(georef_dataset,df_conversion_factor)
    df_conversion_factor$conversion_factor_available_in_line<-NULL
    
    strata_with_conv_factor_available<-unique(georef_dataset[which(georef_dataset$conversion_factor_available_in_line==TRUE & georef_dataset$standard_unit_available_in_strata==FALSE),c("source_authority","fishingfleet","gear","schooltype","time_start","time_end","geographic_identifier","conversion_factor_available_in_line")])
    colnames(strata_with_conv_factor_available)[which(names(strata_with_conv_factor_available) == "conversion_factor_available_in_line")] <- "conversion_factor_available_in_strata"
    
    georef_dataset<-left_join(georef_dataset,strata_with_conv_factor_available)
    
    georef_dataset$conversion_factor_available_in_line[which(is.na(georef_dataset$conversion_factor_available_in_line))]=FALSE
    georef_dataset$conversion_factor_available_in_strata[which(is.na(georef_dataset$conversion_factor_available_in_strata))]=FALSE
    
    # Remove the unrelevant lines
    # 1) rows whose equivalent strata exist in one of the standard units, and which are not expressed in a standard unit
    index_to_remove_1<-which(!(georef_dataset$measurement_unit %in% vector_standard_effortunits) & georef_dataset$standard_unit_available_in_strata==TRUE)
    # 2) rows whose equivalent strata exist in none of the standard units but have a conversion factor, and which are not expressed in the unit of that conversion factor
    index_to_remove_2<-which(!(georef_dataset$measurement_unit %in% vector_standard_effortunits) & georef_dataset$standard_unit_available_in_strata==FALSE & georef_dataset$conversion_factor_available_in_strata==TRUE & georef_dataset$conversion_factor_available_in_line==FALSE)
    
    index_rows_to_remove<-c(index_to_remove_1,index_to_remove_2)
    
    if (length(index_rows_to_remove)>0){
      georef_dataset<-georef_dataset[-index_rows_to_remove,] 
    }
    
    # Remove the columns added during data processing
    georef_dataset <- georef_dataset[column_names_df_input]
    
  }
}
