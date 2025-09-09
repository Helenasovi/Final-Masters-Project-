library(readODS)
library(dplyr)

file_path <- 
branch_on_land <- read_ods(file_path)

cat("Unique values in markercode column:\n")
print(unique(branch_on_land$markercode))

na_count <- sum(is.na(branch_on_land$markercode))
blank_count <- sum(branch_on_land$markercode == "", na.rm = TRUE)
cat("NA values:", na_count, "\n")
cat("Blank values:", blank_count, "\n")

coi_5p_branch <- branch_on_land %>% 
  filter(!is.na(markercode) & tolower(trimws(markercode)) == "coi-5p")

cat("Total records in original file:", nrow(branch_on_land), "\n")
cat("Records with markercode 'COI-5P':", nrow(coi_5p_branch), "\n")

output_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/branch/branch_coi_5p_only.ods"
write_ods(coi_5p_branch, output_path)
