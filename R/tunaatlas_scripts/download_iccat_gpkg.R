library(sf)
library(readr)
library(dplyr)

url <- "https://www.iccat.int/Documents/Gis/ICCAT_gis.rar"
output_csv <- "data/GTA_2026/iccat_shapefile.csv"
layer_name <- "iccat_subareas"   # e.g. "ICCAT_areas"; NULL = first layer

# 1. Download the .rar
rar_file <- file.path(tempdir(), "ICCAT_gis.rar")
download.file(url, rar_file, mode = "wb")

# 2. Extract the .rar
extract_dir <- file.path(tempdir(), "ICCAT_gis_extract")
dir.create(extract_dir, recursive = TRUE, showWarnings = FALSE)

if (nzchar(Sys.which("unrar"))) {
  system2("unrar", c("x", "-o+", rar_file, extract_dir))
} else if (nzchar(Sys.which("7z"))) {
  system2("7z", c("x", rar_file, paste0("-o", extract_dir), "-y"))
} else {
  stop("'unrar' or '7z' is needed to extract the .rar file.")
}

# 3. Find the GeoPackage
gpkg_file <- list.files(
  extract_dir,
  pattern = "\\.gpkg$",
  recursive = TRUE,
  full.names = TRUE
)

if (length(gpkg_file) == 0) {
  stop("No .gpkg file found after extraction.")
}

gpkg_file <- gpkg_file[1]

# 4. Choose the layer
layers_info <- sf::st_layers(gpkg_file)

if (is.null(layer_name)) {
  layer_name <- layers_info$name[1]
  message("Layer used: ", layer_name)
  message("Couches disponibles : ", paste(layers_info$name, collapse = ", "))
} else if (!layer_name %in% layers_info$name) {
  stop(
    "The requested layer does not exist. Available layers: ",
    paste(layers_info$name, collapse = ", ")
  )
}

# 5. Read the layer
x <- sf::st_read(gpkg_file, layer = layer_name, quiet = TRUE)

# 6. Convert the geometry to WKT and write as CSV
x_csv <- x %>%
  dplyr::mutate(geometry = sf::st_as_text(sf::st_geometry(x))) %>%
  sf::st_drop_geometry()

readr::write_csv(x_csv, output_csv)

message("CSV written: ", output_csv)
