
packages <- c("readr","dplyr","geosphere","tidyr","readxl","rstatix","vegan","ggplot2","glue","purrr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed], dependencies = TRUE)
lapply(packages, library, character.only = TRUE)

path_species      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
path_gemstat_meta <- "C:/Users/lenas/Downloads/GFQA_v2off/GEMStat_station_metadata.csv"
gemstat_folder    <- "C:/Users/lenas/Downloads/GFQA_v2off"
path_polluted     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
path_today        <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv"
path_fallback     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"
output_folder     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/waterbodies with species"

species_clean <- read_csv(path_species, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  select(species_name, lat, lon, processid, sampleid, recordID)

gemstat_meta <- read_csv2(path_gemstat_meta, show_col_types = FALSE) %>%
  rename(station_id = `GEMS Station Number`, station_name = `Station Identifier`,
         lat = Latitude, lon = Longitude) %>%
  filter(!is.na(station_id), !is.na(lat), !is.na(lon)) %>%
  select(station_id, station_name, lon, lat)

polluted_wb <- read_csv(path_polluted, show_col_types = FALSE) %>%
  rename(lon = lon, lat = lat, Waterbody_name = Waterbody)

today_wb <- read_csv(path_today, show_col_types = FALSE) %>%
  rename(lon = Longitude, lat = Latitude, Waterbody_name = Waterbody)

fallback_wb <- read_csv(path_fallback, show_col_types = FALSE) %>%
  rename(lon = Longitude, lat = Latitude, Waterbody_name = Waterbody)

datasets <- list(
  gemstat  = gemstat_meta,
  polluted = polluted_wb,
  today    = today_wb,
  fallback = fallback_wb
)

valid_files <- list.files(gemstat_folder, pattern = "\\.csv$", full.names = TRUE) %>%
  keep(~ grepl("Cadmium|Lead|Zinc|Mercury|Arsenic|Chromium|Copper|Manganese", .x))

load_pollutant <- function(file) {
  read_delim(file, delim=";", show_col_types = FALSE) %>%
    transmute(station_id = as.character(`GEMS.Station.Number`),
              Pollutant = tools::file_path_sans_ext(basename(file)))
}

gemstat_poll <- map_dfr(valid_files, load_pollutant) %>%
  distinct() %>%
  group_by(station_id) %>%
  summarise(Pollutants = paste(unique(Pollutant), collapse = ","), .groups = "drop")

count_species <- function(wb, species_df, radius) {
  dists <- distHaversine(c(wb$lon, wb$lat), species_df %>% select(lon, lat)) / 1000
  df_near <- species_df[dists <= radius,]
  if (nrow(df_near) == 0) return(NULL)
  tibble(
    wb_id = if ("station_id" %in% names(wb)) wb$station_id else NA_character_,
    wb_name = if ("station_name" %in% names(wb)) wb$station_name else wb$Waterbody_name,
    lat = wb$lat, lon = wb$lon, radius_km = radius,
    n_species = n_distinct(df_near$species_name),
    species_list = paste(sort(unique(df_near$species_name)), collapse="; ")
  )
}

for (r in 3:15) {
  message("\n🔄 Radius: ", r, " km")
  
  rows_out <- map_dfr(datasets, ~pmap_df(.x, count_species, species_df = species_clean, radius = r))
  if (nrow(rows_out) == 0) {
    message("⚠️ No species detected at ", r, " km")
    next
  }
  
  results <- rows_out %>%
    left_join(gemstat_poll, by = c("wb_id" = "station_id")) %>%
    mutate(
      n_pollutants = ifelse(is.na(Pollutants), 0L, str_count(Pollutants, ",") + 1L),
      pollution_group = case_when(
        n_pollutants <= 2 ~ "Low",
        n_pollutants <= 6 ~ "Medium",
        TRUE ~ "High"
      )
    )
  
  write_csv(results, file.path(output_folder, sprintf("species_pollutants_%02dkm_grouped.csv", r)))
  message("✅ Saved species_pollutants_", r, "km_grouped.csv")
  
  cm <- results %>%
    separate_rows(species_list, sep = "; ") %>%
    distinct(wb_id, species_list) %>%
    mutate(pres = 1) %>%
    pivot_wider(names_from = species_list, values_from = pres, values_fill = 0)
  mat <- as.matrix(cm %>% select(-wb_id))
  div <- tibble(
    wb_id = cm$wb_id,
    pollution_group = results$pollution_group[match(cm$wb_id, results$wb_id)],
    richness = rowSums(mat),
    shannon = diversity(mat)
  )
  
  kr_r <- kruskal_test(div, richness ~ pollution_group)
  kr_s <- kruskal_test(div, shannon ~ pollution_group)
  d_r <- if (kr_r$p < .05) dunn_test(div, richness ~ pollution_group, p.adjust.method = "BH") else NULL
  d_s <- if (kr_s$p < .05) dunn_test(div, shannon ~ pollution_group, p.adjust.method = "BH") else NULL
  
  message("\n📊 Stats for ", r, " km")
  print(kr_r); if (!is.null(d_r)) print(d_r)
  print(kr_s); if (!is.null(d_s)) print(d_s)
  
  for (metric in c("richness", "shannon")) {
    p <- ggplot(div, aes(pollution_group, .data[[metric]], fill = pollution_group)) +
      geom_boxplot() +
      theme_minimal() +
      labs(
        title = paste0(r, " km • ", str_to_title(metric)),
        x = NULL,
        y = metric
      )
    ggsave(file.path(output_folder, sprintf("%s_%02dkm.png", metric, r)), p, width = 7, height = 5)
    message("✅ Saved plot: ", metric, "_", r, "km.png")
  }
}





















library(tidyverse)
library(readxl)

input_folder    <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents"
gemstat_folder  <- "C:/Users/lenas/Downloads/GFQA_v2off"
output_folder   <- file.path(input_folder, "enriched_pollutants")
dir.create(output_folder, showWarnings = FALSE)

# 🔧 Clean function
clean_wb <- function(x) {
  x %>%
    str_trim() %>%
    str_replace_all("\\s+", " ") %>%
    str_to_lower()
}

doer <- read_csv(file.path(input_folder, "Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"), show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(Waterbody_clean = clean_wb(Waterbody), Pollutant = Polymers)

plastic_lakes <- read_csv(file.path(input_folder, "Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"), show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(Waterbody_clean = clean_wb(lake), Pollutant = "Microplastics")

metals <- read_excel(file.path(input_folder, "Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"), skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr), names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(Waterbody_clean = clean_wb(Site), Pollutant)

eng <- read_csv(file.path(input_folder, "Desktop/TFM/Pollutants/England_challenges.csv"), show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(Waterbody_clean = clean_wb(`Water Body`), Pollutant = `Pressure Tier 3`)

rid <- read_csv(file.path(input_folder, "Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"), show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(Waterbody_clean = clean_wb(Estuary), Pollutant = Determinand_Code)

all_pollutants <- bind_rows(doer, plastic_lakes, metals, eng, rid) %>%
  distinct() %>%
  group_by(Waterbody_clean) %>%
  summarise(Name_Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

valid_files <- list.files("C:/Users/lenas/Downloads/GFQA_v2off", pattern = "\\.csv$")


load_pollutant <- function(file) {
  read_delim(file.path(gemstat_folder, file), delim = ";", show_col_types = FALSE) %>%
    transmute(
      station_id = as.character(`GEMS.Station.Number`),
      Pollutant  = tools::file_path_sans_ext(file)
    )
}

gemstat_poll <- map_dfr(valid_files, load_pollutant) %>%
  distinct() %>%
  group_by(station_id) %>%
  summarise(GEMStat_Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

enrich_file <- function(file_path, radius) {
  message("🔁 Processing: ", basename(file_path))
  df <- read_csv(file_path, show_col_types = FALSE)
  
  name_recovered <- df$waterbodies %>%
    replace_na("") %>%
    str_split(";") %>%
    map(~ {
      cleaned <- clean_wb(.x)
      matches <- all_pollutants %>%
        filter(Waterbody_clean %in% cleaned) %>%
        pull(Name_Pollutants)
      if (length(matches) == 0) NA_character_ else paste(unique(matches), collapse = "; ")
    }) %>%
    unlist()
  
  if ("wb_id" %in% names(df)) {
    df <- df %>% left_join(gemstat_poll, by = c("wb_id" = "station_id"))
  } else {
    df$GEMStat_Pollutants <- NA_character_
  }
  
  df$Recovered_Pollutants <- map2_chr(name_recovered, df$GEMStat_Pollutants, ~ {
    both <- na.omit(c(.x, .y))
    if (length(both) == 0) NA_character_ else paste(unique(unlist(str_split(both, ";|,"))), collapse = ", ")
  })
  
  outfile <- file.path(output_folder, sprintf("species_with_pollutants_%02dkm_final_enriched.csv", radius))
  write_csv(df, outfile)
  message("✅ Saved enriched file: ", outfile)
}

for (r in 3:15) {
  file_path <- file.path(input_folder, sprintf("species_with_pollutants_%02dkm_final.csv", r))
  if (file.exists(file_path)) {
    enrich_file(file_path, r)
  } else {
    message("⚠️ File not found: ", file_path)
  }
}




library(readr)
library(readxl)
library(dplyr)
library(tidyr)    

doer_path    <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
metals_path  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_path     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

# === 2. Load and extract pollutants ===

doer_polymers <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Polymers)) %>%
  pull(Polymers) %>%
  unique() %>%
  sort()

plastic_pollutant <- "Microplastics"

metal_list <- read_excel(metals_path, skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr),
               names_to = "Metal", values_to = "value") %>%
  filter(!is.na(value)) %>%
  pull(Metal) %>%
  unique() %>%
  sort()

eng_pressures <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Pressure Tier 3`)) %>%
  pull(`Pressure Tier 3`) %>%
  unique() %>%
  sort()

rid_determinands <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Determinand_Code)) %>%
  pull(Determinand_Code) %>%
  unique() %>%
  sort()

pollutant_summary <- list(
  DOER_Polymers            = doer_polymers,
  Plastic_Lake_Indicator   = plastic_pollutant,
  Heavy_Metals             = metal_list,
  England_Tier3_Pressures  = eng_pressures,
  RID_Determinand_Codes    = rid_determinands
)

for (group in names(pollutant_summary)) {
  cat("\n=== ", group, " ===\n")
  print(pollutant_summary[[group]])
}
