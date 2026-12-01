# ===============================
# 📦 System dependencies to install in the Dockerfile:
# RUN apt-get update && apt-get install -y \
#   p7zip-full \
#   mdbtools

# 📦 Minimal R dependency:
# install.packages("readr")
# ===============================
#install sudo apt install mdbtools
# 📥 Download the .7z archive holding the Access file
url <- "https://www.iccat.int/Data/t2ce_20250131.7z"
destfile <- "t2ce_20250131.7z"
download.file(url, destfile, mode = "wb")

# 📂 Extraction with 7z
dir_out <- "unzipped_data"
dir.create(dir_out, showWarnings = FALSE)
system(sprintf('7z x "%s" -o"%s"', destfile, dir_out))

# 📁 Path of the MDB file
mdb_file <- file.path(dir_out, "t2ce_20250131web.mdb")
mdb_file_2026 <- path.expand("~/Downloads/t2ce_20260130web.mdb")

tables <- system(sprintf("mdb-tables -1 '%s'", mdb_file), intern = TRUE)
dir.create("data2024", showWarnings = FALSE)
for (table in tables) {
  # Clean the file name (spaces or capitals)
  out_file <- paste0("data2024/", tolower(gsub(" ", "_", table)), ".csv")
  
  cmd <- sprintf('mdb-export "%s" "%s" > "%s"', mdb_file, table, out_file)
  message("Exporting: ", table)
  system(cmd)
}
flags <- read_csv("data2024/flags.csv")
catalogue <- read_csv("data2024/catalogue.csv")


t2ce_noSchool <- catalogue %>% dplyr::inner_join(flags)

# 📤 Table names with mdb-tables
tables <- system(sprintf("mdb-tables -1 '%s'", mdb_file_2026), intern = TRUE)

# 📂 Folder for the CSV files
dir.create("data", showWarnings = FALSE)

# 🔁 Export each table as CSV
for (table in tables) {
  # Clean the file name (spaces or capitals)
  out_file <- paste0("data/", tolower(gsub(" ", "_", table)), ".csv")
  
  cmd <- sprintf('mdb-export "%s" "%s" > "%s"', mdb_file_2026, table, out_file)
  message("Exporting: ", table)
  system(cmd)
}

# ✅ Read an example
library(readr)
flags <- read_csv("data/flags.csv")
catalogue <- read_csv("data/catalogue.csv")
t2ce <- read_csv("data/t2ce.csv")


t2ce_noSchool <- t2ce %>% dplyr::inner_join(flags )
View(head(t2ce_noSchool))
fwrite(t2ce_noSchool,"data/t2ce_noSchool.csv")


byschool <- readxl::read_excel(("~/Downloads/t2ce_ETRO-PS1991-2024_bySchool_v1.xlsx"),
                               sheet = "Data")

t2ce_bySchool <- byschool %>% dplyr::inner_join(flags )
fwrite(t2ce_noSchool,"data/t2ce_noSchool.csv")
