library(readODS)   
library(dplyr)     

file_path <- 
data <- read_ods(file_path, sheet = 1)  

colnames(data) <- tolower(colnames(data))

if ("habitat" %in% colnames(data)) {
  # Print unique habitat values
  unique_habitats <- unique(data$habitat)
  print(unique_habitats)
  
  habitat_counts <- table(data$habitat)
  print(habitat_counts)
} else {
  cat("⚠️ 'habitat' column not found in the dataset!\n")
}



library(readODS)  
library(dplyr)    
library(writexl)  


data <- read_ods(file_path, sheet = 1)

colnames(data) <- tolower(colnames(data))

if ("habitat" %in% colnames(data)) {
  
  data <- data %>% filter(!is.na(habitat))
  
  freshwater_habitats <- c(
    "lake", "wetlands (inland)", "5. wetlands (inland)", "creek", "pond", "river", "freshwater", 
    "ditch", "swamp", "marsh", "river - nearshore", "freshwater stream", "freshwater lake", 
    "freshwater pond", "wetlands (inland) | 5.7. permanent freshwater", "wetlands (inland) | 5.8. seasonal/intermittent"
  )
  
  freshwater_data <- data %>%
    filter(grepl(paste(freshwater_habitats, collapse = "|"), habitat, ignore.case = TRUE))
  
  output_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/cope/cope_freshwater.xlsx"
  
  write_xlsx(freshwater_data, output_file)
  
  cat("✅ Freshwater dataset saved to:", output_file, "\n")
  
} else {
  cat("⚠️ 'habitat' column not found in the dataset!\n")
}
