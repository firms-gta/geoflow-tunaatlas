#' Identification of the data on land in a CWP dataset
#'
#' Identifies the data on land in a CWP dataset, with the CWP grid of the database, or of FAO when the database is not reachable.
#'
#' @param con A database connection.
#' @param df_input The dataset in which the data on land are identified.
#' @return A vector of the unique identifiers of the squares on land in the dataset.
#' @noRd

identification_data_on_land_cwp = function(con, df_input){
  
  # Try the database first
  tryCatch({
    # Query of the CWP grid
    cwp_grid <- DBI::dbGetQuery(con, "SELECT ON_LAND_P, cwp_code from area.cwp_grid") %>%
      dplyr::rename(geographic_identifier = cwp_code)
  }, error = function(e) {
    message("no connexion to DB trying to unzip file")
    csv_file <- here::here("data/cl_areal_grid.csv")
    if(!file.exists(csv_file)){
      message("no connexion to DB nor zip, downloading cwp_grid")
      
    # Download of the ZIP file
    zip_url <- "https://github.com/fdiwg/fdi-codelists/raw/main/global/cwp/cl_areal_grid.zip"
    local_file <- here::here("data", "cwp_grid.zip")
    download.file(zip_url, local_file, mode = "wb")
    
    # Extraction of the ZIP file
    unzip(local_file, exdir = here::here("data"))
    
    # Reading of the extracted CSV file
    
    } 
    cwp_grid <- read.csv(csv_file)
    
    # Column renaming
    cwp_grid <- cwp_grid %>% dplyr::select(ON_LAND_P, CWP_CODE) %>% 
      dplyr::rename(geographic_identifier = CWP_CODE, on_land_p = ON_LAND_P)
  })

  
  # Merge 5x5 catch data with grid
  CA_WITH_GRIDS = merge(df_input, cwp_grid, by = "geographic_identifier")
  CA_WITH_GRIDS$on_land_p <- as.numeric(CA_WITH_GRIDS$on_land_p)
  # Identify catch data in grids on land
  CA_ON_LAND = CA_WITH_GRIDS %>% dplyr::filter(on_land_p ==100)

  return(areas_in_land =unique(CA_ON_LAND$geographic_identifier))
}
