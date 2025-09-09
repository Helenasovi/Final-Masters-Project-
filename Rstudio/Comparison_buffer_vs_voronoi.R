library(readr)
library(dplyr)
library(stringr)
library(tidyr)

buffer_df <- read_csv("species_station_buffer5km.csv", show_col_types = FALSE) %>%
  mutate(method = "buffer") %>%
  select(processid, species_name, lat, lon, n_stations, station_ids, sources, method) %>%
  distinct(processid, .keep_all = TRUE)

voronoi_df <- read_csv("voronoi_combined_species_waterbodies_500m.csv", show_col_types = FALSE) %>%
  mutate(method = "voronoi") %>%
  rename(processid = processid.y) %>%
  select(processid, creator_species, polygon_species_count, all_species, 
         n_total_samples, n_waterbodies, waterbody_names, method)

comparison_df <- full_join(buffer_df, voronoi_df, by = "processid", suffix = c("_buffer", "_voronoi"))

comparison_df <- comparison_df %>%
  mutate(
    in_buffer = !is.na(n_stations),
    in_voronoi = !is.na(n_waterbodies),
    both_methods = in_buffer & in_voronoi,
    only_buffer = in_buffer & !in_voronoi,
    only_voronoi = !in_buffer & in_voronoi
  )

write_csv(comparison_df, "comparison_buffer_vs_voronoi.csv")
cat("✅ Saved: comparison_buffer_vs_voronoi.csv\n")













library(readr)
library(dplyr)
library(ggplot2)
library(ggvenn)

buffer <- read_csv("species_station_buffer5km.csv", show_col_types = FALSE) %>%
  mutate(method = "buffer")

voronoi <- read_csv("voronoi_combined_species_waterbodies_500m.csv", show_col_types = FALSE) %>%
  mutate(method = "voronoi")

buffer_ids <- unique(buffer$processid)
voronoi_ids <- unique(voronoi$processid.y)

comparison_list <- list(
  Buffer = buffer_ids,
  Voronoi = voronoi_ids
)

ggvenn(comparison_list, 
       fill_color = c("skyblue", "orange"),
       stroke_size = 0.5,
       text_size = 4,
       set_name_size = 5) +
  ggtitle("Overlap of Species Matched by Buffer and Voronoi")

df_counts <- tibble(
  category = c("Only Buffer", "Only Voronoi", "Both"),
  count = c(
    sum(!(buffer_ids %in% voronoi_ids)),
    sum(!(voronoi_ids %in% buffer_ids)),
    sum(buffer_ids %in% voronoi_ids)
  )
)

ggplot(df_counts, aes(x = category, y = count, fill = category)) +
  geom_col() +
  theme_minimal() +
  labs(title = "Number of Species per Matching Method",
       x = NULL, y = "Number of Species") +
  scale_fill_manual(values = c("skyblue", "orange", "purple"))





##(check units)

library(readr)
library(readxl)
library(dplyr)
library(stringr)

doer_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_lakes_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
heavy_metals_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_challenges_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

doer_df <- read_csv(doer_path, show_col_types = FALSE)
plastic_lakes_df <- read_csv(plastic_lakes_path, show_col_types = FALSE)
heavy_metals_df <- read_excel(heavy_metals_path)
eng_challenges_df <- read_csv(eng_challenges_path, show_col_types = FALSE)
rid_df <- read_csv(rid_path, show_col_types = FALSE)

check_units <- function(df, name) {
  cat("\n============================================\n")
  cat(glue::glue("📂 {name} — Checking for units\n"))
  cat("============================================\n")
  
  cat("\n🔹 Column Names:\n")
  print(names(df))
  
  cat("\n🔹 First Rows:\n")
  print(head(df, 3))
  
  cat("\n🔍 Columns likely to contain units:\n")
  units_in_names <- grep("µg|ug|mg|ppm|%|particles|/L|per", names(df), value = TRUE, ignore.case = TRUE)
  print(units_in_names)
  
  cat("\n")
}

check_units(doer_df, "DOER Microplastics Database")
check_units(plastic_lakes_df, "GIS Ready Plastic Lakes")
check_units(heavy_metals_df, "Heavy Metal Concentrations")
check_units(eng_challenges_df, "England Challenges")
check_units(rid_df, "RID Hg/Cd/Pb Data")






