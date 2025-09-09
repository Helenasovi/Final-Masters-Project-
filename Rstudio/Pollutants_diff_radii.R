library(readr)
library(dplyr)
library(geosphere)
library(tidyr)

path_species      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
path_gemstat      <- "C:/Users/lenas/Downloads/GFQA_v2/GEMStat_station_metadata.csv"
path_polluted101  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
path_today        <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv"
path_fallback     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"

output_folder     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/waterbodies with species"

species_clean <- read_csv(path_species, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  select(species_name, lat, lon, processid, sampleid, recordID)

gemstat_clean <- read_csv2(path_gemstat, show_col_types = FALSE) %>%
  rename(
    station_id   = `GEMS Station Number`,
    station_name = `Station Identifier`,
    lat          = Latitude,
    lon          = Longitude
  ) %>%
  filter(!is.na(station_id), !is.na(lat), !is.na(lon)) %>%
  select(station_id, station_name, lat, lon)

load_waterbodies <- function(path, lat_col, lon_col, name_col = "Waterbody", use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    mutate(Waterbody = as.character(.data[[name_col]])) %>%
    filter(!is.na(lat), !is.na(lon)) %>%
    select(Waterbody, lat, lon)
}

polluted_clean <- load_waterbodies(path_polluted101, "lat", "lon", "Waterbody")
today_clean     <- load_waterbodies(path_today,    "Latitude", "Longitude", "Waterbody")
fallback_clean  <- load_waterbodies(path_fallback, "Latitude", "Longitude", "Waterbody")

datasets <- list(
  gemstat  = gemstat_clean,
  polluted = polluted_clean,
  today    = today_clean,
  fallback = fallback_clean
)

count_species_per_waterbody <- function(wb_row, species_df, radius_km) {
  dists <- distHaversine(
    matrix(c(wb_row$lon, wb_row$lat), ncol = 2),
    matrix(c(species_df$lon, species_df$lat), ncol = 2)
  ) / 1000
  nearby <- species_df[dists <= radius_km, ]
  
  if (nrow(nearby) == 0) return(NULL)
  
  tibble(
    Waterbody         = if ("station_id" %in% names(wb_row)) wb_row$station_id else wb_row$Waterbody,
    Waterbody_name    = if ("station_name" %in% names(wb_row)) wb_row$station_name else wb_row$Waterbody,
    lat               = wb_row$lat,
    lon               = wb_row$lon,
    radius_km         = radius_km,
    n_specie_name     = n_distinct(nearby$species_name),
    species_list      = paste(sort(unique(nearby$species_name)), collapse = "; "),
    n_species_samples = nrow(nearby),
    processids        = paste(unique(nearby$processid), collapse = "; "),
    sampleids         = paste(unique(nearby$sampleid), collapse = "; "),
    recordIDs         = paste(unique(nearby$recordID), collapse = "; ")
  )
}

for (radius in 3:20) {
  message("🚀 Processing radius: ", radius, " km")
  
  results <- list()
  for (ds in names(datasets)) {
    df      <- datasets[[ds]]
    for (i in seq_len(nrow(df))) {
      out <- count_species_per_waterbody(df[i, ], species_clean, radius)
      if (!is.null(out)) results[[length(results) + 1]] <- out
    }
  }
  
  if (length(results) == 0) {
    message("⚠️ No waterbodies with species at ", radius, " km – skipping")
    next
  }
  
  result_df <- bind_rows(results)
  outfile   <- file.path(output_folder, sprintf("species_summary_%02dkm.csv", radius))
  write_csv(result_df, outfile)
  message("✅ Saved: ", outfile)
}










library(tidyverse)
library(readxl)

input_folder      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/waterbodies with species"
doer_path         <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_lakes_path<- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
heavy_metals_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_challenges_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path          <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

clean_wb <- function(x) {
  x %>%
    str_trim() %>%
    str_replace_all("\\s+", " ") %>%
    str_to_lower()
}

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(Waterbody_clean = clean_wb(Waterbody), Pollutant = Polymers)

plastic_lakes <- read_csv(plastic_lakes_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(Waterbody_clean = clean_wb(lake), Pollutant = "Microplastics")

metals <- read_excel(heavy_metals_path, skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr),
               names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(Waterbody_clean = clean_wb(Site), Pollutant)

eng <- read_csv(eng_challenges_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(Waterbody_clean = clean_wb(`Water Body`), Pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(Waterbody_clean = clean_wb(Estuary), Pollutant = Determinand_Code)

all_pollutants <- bind_rows(doer, plastic_lakes, metals, eng, rid) %>%
  distinct() %>%
  group_by(Waterbody_clean) %>%
  summarise(Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

for (radius in 3:20) {
  infile  <- file.path(input_folder, sprintf("species_summary_%02dkm.csv", radius))
  outfile <- infile  # overwrite same file
  
  if (!file.exists(infile)) {
    message("⚠️ File not found: ", infile, " — skipping.")
    next
  }
  
  df <- read_csv(infile, show_col_types = FALSE) %>%
    mutate(Waterbody_clean = clean_wb(Waterbody_name))
  
  df_out <- df %>%
    left_join(all_pollutants, by = "Waterbody_clean")
  
  write_csv(df_out, outfile)
  message("✅ Saved enriched file: ", outfile)
}






library(readr)
library(dplyr)
library(geosphere)
library(tidyr)
library(readxl)

path_species      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
path_gemstat_meta <- "C:/Users/lenas/Downloads/GFQA_v2off/GEMStat_station_metadata.csv"
gemstat_folder    <- "C:/Users/lenas/Downloads/GFQA_v2off"
path_polluted101  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
path_today        <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv"
path_fallback     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"
output_folder     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/waterbodies with species"

species_clean <- read_csv(path_species, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  select(species_name, lat, lon, processid, sampleid, recordID)

gemstat_meta <- read_csv2(path_gemstat_meta, show_col_types = FALSE) %>%
  rename(
    station_id   = `GEMS Station Number`,
    station_name = `Station Identifier`,
    lat          = Latitude,
    lon          = Longitude
  ) %>%
  filter(!is.na(station_id), !is.na(lat), !is.na(lon))

load_wb <- function(path, lat_col, lon_col, name_col = "Waterbody", use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    filter(!is.na(lat), !is.na(lon)) %>%
    mutate(Waterbody_name = as.character(.data[[name_col]]))
}

polluted_wb <- load_wb(path_polluted101, "lat", "lon")
today_wb     <- load_wb(path_today, "Latitude", "Longitude")
fallback_wb  <- load_wb(path_fallback, "Latitude", "Longitude")

datasets <- list(
  gemstat  = gemstat_meta,
  polluted = polluted_wb,
  today    = today_wb,
  fallback = fallback_wb
)

valid_files <- c(
  "Persistent_Organic_Pesticides.csv", "Pesticide_A_B.csv", "Pesticides_C_D.csv",
  "Pesticides_E_to_L.csv", "Pesticides_M_to_R.csv", "Pesticides_S_to_Z.csv",
  "PAH.csv", "Pharmaceuticals.csv", "PFAS.csv", "Surfactant.csv", "Phenyl.csv",
  "Cyanide.csv", "Halocarbon.csv", "Aluminium.csv", "Antimony.csv", "Arsenic.csv",
  "Barium.csv", "Berillium.csv", "Bismuth.csv", "Cadmium.csv", "Caesium.csv",
  "Cerium.csv", "Chromium.csv", "Cobalt.csv", "Copper.csv", "Gallium.csv",
  "Iron.csv", "Lanthanum.csv", "Lead.csv", "Lithium.csv", "Manganese.csv",
  "Mercury.csv", "Molybdenum.csv", "Nickel.csv", "Niobium.csv", "Platinum.csv",
  "Rubidium.csv", "Selenium.csv", "Silicon.csv", "Silver.csv", "Strontium.csv",
  "Thallium.csv", "Tin.csv", "Titanium.csv", "Tungsten.csv", "Uranium.csv",
  "Vanadium.csv", "Yttrium.csv", "Zinc.csv"
)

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
  summarize(Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

count_species <- function(wb_row, species_df, radius) {
  dists  <- distHaversine(matrix(c(wb_row$lon, wb_row$lat), ncol = 2),
                          matrix(c(species_df$lon, species_df$lat), ncol = 2)) / 1000
  nearby <- species_df[dists <= radius, ]
  
  if (nrow(nearby) == 0) return(NULL)
  
  tibble(
    wb_id            = if ("station_id" %in% names(wb_row)) wb_row$station_id else NA,
    wb_name          = if ("station_name" %in% names(wb_row)) wb_row$station_name else wb_row$Waterbody_name,
    lat              = wb_row$lat,
    lon              = wb_row$lon,
    radius_km        = radius,
    n_species        = n_distinct(nearby$species_name),
    species_list     = paste(sort(unique(nearby$species_name)), collapse = "; "),
    n_samples        = nrow(nearby),
    processids       = paste(unique(nearby$processid), collapse = "; "),
    sampleids        = paste(unique(nearby$sampleid), collapse = "; "),
    recordIDs        = paste(unique(nearby$recordID), collapse = "; ")
  )
}

for (radius in 11:15) {
  message("🔄 Radius:", radius, "km")
  results <- list()
  
  for (ds in names(datasets)) {
    df_wb <- datasets[[ds]]
    for (i in seq_len(nrow(df_wb))) {
      out <- count_species(df_wb[i, ], species_clean, radius)
      if (!is.null(out)) results[[length(results)+1]] <- out
    }
  }
  
  if (length(results) == 0) {
    message("⚠️ No waterbodies with species within ", radius, " km")
    next
  }
  
  res_df <- bind_rows(results) %>%
    # enrich GEMStat waterbodies with pollutants
    left_join(gemstat_poll, by = c("wb_id" = "station_id"))
  
  write_csv(res_df, file.path(output_folder, sprintf("species_pollutants_%02dkm.csv", radius)))
  message("✅ Saved: species_pollutants_", radius, "km.csv")
}


library(tidyverse)

# Define file paths
radii <- c("11km", "12km", "13km", "14km", "15km")
input_folder  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/waterbodies with species"
output_folder <- input_folder

# Loop through each file
for (r in radii) {
  infile  <- file.path(input_folder, sprintf("species_pollutants_%s.csv", r))
  outfile <- file.path(output_folder, sprintf("species_pollutants_%s_grouped.csv", r))
  
  df <- read_csv(infile, show_col_types = FALSE)
  
  df2 <- df %>%
    # count pollutants: NA → 0 ; else split on comma and count
    mutate(
      n_pollutants = if_else(
        is.na(Pollutants) | Pollutants == "",
        0L,
        str_count(Pollutants, ",") + 1L
      ),
      pollution_group = case_when(
        n_pollutants <= 2                ~ "Low",
        n_pollutants >= 3 & n_pollutants <= 6 ~ "Medium",
        n_pollutants >= 7                ~ "High"
      )
    )
  
  # Save updated CSV
  write_csv(df2, outfile)
  message("✅ Processed and saved: ", outfile)
}

























packages <- c("tidyverse", "rstatix", "vegan", "glue", "readr")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed], dependencies = TRUE)

library(tidyverse)  # loads ggplot2, dplyr, etc.
library(rstatix)
library(vegan)
library(glue)
library(readr)

calc_div <- function(df) {
  cm <- df %>%
    select(wb_id, pollution_group, species_list) %>%
    separate_rows(species_list, sep = "; ") %>%
    mutate(pres = 1) %>%
    distinct(wb_id, species_list, .keep_all = TRUE) %>%
    pivot_wider(
      names_from = species_list,
      values_from = pres,
      values_fill = 0
    )
  
  mat <- cm %>% select(-wb_id, -pollution_group) %>% as.matrix()
  tibble(
    wb_id           = cm$wb_id,
    pollution_group = cm$pollution_group,
    richness        = rowSums(mat),
    shannon         = diversity(mat, index = "shannon")
  )
}

radii <- 11:15
output_dir <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/waterbodies with species"

for (r in radii) {
  
  infile <- file.path(output_dir, sprintf("species_pollutants_%02dkm_grouped.csv", r))
  if (!file.exists(infile)) {
    message(glue("File not found for radius {r} km, skipping."))
    next
  }
  
  df <- read_csv(infile, show_col_types = FALSE)
  
  div <- calc_div(df)
  if (nrow(div) == 0) {
    message(glue("Radius {r} km: no data, skipping."))
    next
  }
  
  kw_rich <- kruskal_test(div, richness ~ pollution_group)
  kw_shan <- kruskal_test(div, shannon ~ pollution_group)
  
  dunn_rich <- if (kw_rich$p < 0.05) dunn_test(div, richness ~ pollution_group, p.adjust.method = "BH") else NULL
  dunn_shan <- if (kw_shan$p < 0.05) dunn_test(div, shannon ~ pollution_group, p.adjust.method = "BH") else NULL
  
  cat("\n=== Radius", r, "km ===\n")
  print(kw_rich); if (!is.null(dunn_rich)) print(dunn_rich)
  print(kw_shan); if (!is.null(dunn_shan)) print(dunn_shan)
  
  p1 <- ggplot(div, aes(pollution_group, richness, fill = pollution_group)) +
    geom_boxplot() +
    theme_minimal() +
    labs(title = glue("Radius {r} km · Species Richness"), x = NULL, y = "Richness")
  
  p2 <- ggplot(div, aes(pollution_group, shannon, fill = pollution_group)) +
    geom_boxplot() +
    theme_minimal() +
    labs(title = glue("Radius {r} km · Shannon Diversity"), x = NULL, y = "Shannon H'")
  
  ggsave(file.path(output_dir, sprintf("richness_%02dkm.png", r)), p1, width = 7, height = 7)
  ggsave(file.path(output_dir, sprintf("shannon_%02dkm.png", r)), p2, width = 7, height = 7)
}








library(tidyverse)
library(geosphere)
library(readxl)

species_path         <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
waterbody_path       <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
doer_path            <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_lakes_path   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
heavy_metals_path    <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_challenges_path  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path             <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

clean_waterbody <- function(x) {
  x %>%
    str_trim() %>%
    str_replace_all("\\s+", " ") %>%
    str_to_lower()
}

species_df <- read_csv(species_path, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  select(species_name, lat, lon, processid)

waterbodies <- read_csv(waterbody_path, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(Waterbody)) %>%
  select(Waterbody, lat, lon) %>%
  mutate(Waterbody_clean = clean_waterbody(Waterbody))

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(Waterbody),
    Pollutant = Polymers,
    Source = "DOER"
  )

plastic_lakes <- read_csv(plastic_lakes_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(lake),
    Pollutant = "Microplastics",
    Source = "Plastic Lakes"
  )

metals_long <- read_excel(heavy_metals_path, skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr),
               names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(Site),
    Pollutant,
    Source = "Heavy Metals"
  )

eng <- read_csv(eng_challenges_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(`Water Body`),
    Pollutant = `Pressure Tier 3`,
    Source = "England Challenges"
  )

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(Estuary),
    Pollutant = Determinand_Code,
    Source = "RID"
  )

all_pollutants <- bind_rows(doer, plastic_lakes, metals_long, eng, rid) %>%
  distinct() %>%
  group_by(Waterbody_clean) %>%
  summarise(
    Pollutants = paste(unique(Pollutant), collapse = ", "),
    .groups = "drop"
  )

match_species_waterbodies <- function(radius_km) {
  result <- vector("list", nrow(species_df))
  
  for (i in seq_len(nrow(species_df))) {
    sp <- species_df[i, ]
    
    dists <- distHaversine(
      matrix(c(sp$lon, sp$lat), ncol = 2),
      matrix(c(waterbodies$lon, waterbodies$lat), ncol = 2)
    ) / 1000  # meters to km
    
    nearby <- waterbodies[dists <= radius_km, ]
    
    result[[i]] <- tibble(
      species_name = sp$species_name,
      lat = sp$lat,
      lon = sp$lon,
      processid = sp$processid,
      waterbodies = if (nrow(nearby) > 0) paste(unique(nearby$Waterbody), collapse = "; ") else NA,
      Waterbody_clean = if (nrow(nearby) > 0) paste(unique(nearby$Waterbody_clean), collapse = "; ") else NA
    )
  }
  
  bind_rows(result)
}

enrich_with_pollutants <- function(df) {
  df %>%
    separate_rows(Waterbody_clean, sep = "; ") %>%
    left_join(all_pollutants, by = "Waterbody_clean") %>%
    group_by(species_name, lat, lon, processid, waterbodies) %>%
    summarise(
      nearby_pollutants = paste(unique(na.omit(Pollutants)), collapse = ", "),
      .groups = "drop"
    )
}

for (radius in c(3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19)) {
  cat("🔄 Processing radius:", radius, "km...\n")
  
  matched <- match_species_waterbodies(radius)
  enriched <- enrich_with_pollutants(matched)
  
  out_path <- paste0("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants_", sprintf("%02d", radius), "km.csv")
  write_csv(enriched, out_path)
  
  cat("✅ Saved:", out_path, "\n")
}






library(tidyverse)

raw_lines <- readLines("C:/Users/lenas/Downloads/GFQA_v2off/GEMStat_station_metadata.csv", encoding = "ISO-8859-1")

raw_lines <- iconv(raw_lines, from = "ISO-8859-1", to = "UTF-8")

split_lines <- str_split(raw_lines, ";", simplify = TRUE)

station_df <- as.data.frame(split_lines, stringsAsFactors = FALSE)
names(station_df) <- station_df[1, ]
station_df <- station_df[-1, ]

station_clean <- station_df %>%
  select(`GEMS Station Number`, Coord = 5) %>%
  mutate(
    Coord = str_replace_all(Coord, "[^0-9,.-]", ""),  # keep only digits, dot, minus, and comma
    Coord = str_squish(Coord)
  ) %>%
  separate(Coord, into = c("Latitude", "Longitude"), sep = ",", extra = "merge", fill = "right") %>%
  mutate(
    Latitude = as.numeric(str_trim(Latitude)),
    Longitude = as.numeric(str_trim(Longitude))
  ) %>%
  filter(!is.na(Latitude) & !is.na(Longitude))

glimpse(station_clean)








library(tidyverse)
library(readr)

folder_path <- "C:/Users/lenas/Downloads/GFQA_v2off"

pollutant_files <- c(
  "Persistent_Organic_Pesticides.csv", "Pesticide_A_B.csv", "Pesticides_C_D.csv", "Pesticides_E_to_L.csv",
  "Pesticides_M_to_R.csv", "Pesticides_S_to_Z.csv", "PAH.csv", "Pharmaceuticals.csv", "PFAS.csv", "Surfactant.csv",
  "Phenyl.csv", "Cyanide.csv", "Halocarbon.csv", "Aluminium.csv", "Antimony.csv", "Arsenic.csv", "Barium.csv",
  "Berillium.csv", "Bismuth.csv", "Cadmium.csv", "Caesium.csv", "Cerium.csv", "Chromium.csv", "Cobalt.csv",
  "Copper.csv", "Gallium.csv", "Iron.csv", "Lanthanum.csv", "Lead.csv", "Lithium.csv", "Manganese.csv",
  "Mercury.csv", "Molybdenum.csv", "Nickel.csv", "Niobium.csv", "Platinum.csv", "Rubidium.csv", "Selenium.csv",
  "Silicon.csv", "Silver.csv", "Strontium.csv", "Thallium.csv", "Tin.csv", "Titanium.csv", "Tungsten.csv",
  "Uranium.csv", "Vanadium.csv", "Yttrium.csv", "Zinc.csv"
)




sample_file <- file.path(folder_path, "Arsenic.csv")
arsenic_df <- read_delim(sample_file, delim = ";", locale = locale(encoding = "ISO-8859-1"), show_col_types = FALSE)

glimpse(arsenic_df)



station_path <- file.path(folder_path, "GEMStat_station_metadata.csv")
station_meta <- read_delim(station_path, delim = ";", locale = locale(encoding = "ISO-8859-1"), show_col_types = FALSE)

station_meta <- station_meta %>%
  select(`Station Identifier`, Latitude, Longitude)

glimpse(station_meta)




library(tidyverse)
library(readxl)

doer_path           <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_lakes_path  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
heavy_metals_path   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_challenges_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path            <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

path_polluted101    <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
path_today          <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv"
path_fallback       <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"

clean_waterbody <- function(x) {
  x %>%
    str_trim() %>%
    str_replace_all("\\s+", " ") %>%
    str_to_lower()
}

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(Waterbody),
    Pollutant = Polymers,
    Value = NA_real_,
    Unit = "n/a",
    Source = "DOER"
  )

plastic_lakes <- read_csv(plastic_lakes_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(lake),
    Pollutant = "Microplastics",
    Value = as.numeric(MPs_m3),
    Unit = "MPs/m3",
    Source = "Plastic Lakes"
  )

metals_long <- read_excel(heavy_metals_path, skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr),
               names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(Site),
    Pollutant,
    Value = as.numeric(Value),
    Unit = "mg/kg",
    Source = "Heavy Metals"
  )

eng <- read_csv(eng_challenges_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(`Water Body`),
    Pollutant = `Pressure Tier 3`,
    Value = NA_real_,
    Unit = "n/a",
    Source = "England Challenges"
  )

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(
    Waterbody_clean = clean_waterbody(Estuary),
    Pollutant = Determinand_Code,
    Value = NA_real_,
    Unit = "n/a",
    Source = "RID"
  )

all_pollutants_long <- bind_rows(doer, plastic_lakes, metals_long, eng, rid) %>%
  distinct()

load_coords <- function(path, lat_col, lon_col, name_col = "Waterbody", use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    mutate(Waterbody_clean = clean_waterbody(.data[[name_col]])) %>%
    filter(!is.na(lat), !is.na(lon), between(lat, -90, 90), between(lon, -180, 180)) %>%
    select(Waterbody_clean, lat, lon)
}

coords_all <- bind_rows(
  load_coords(path_polluted101, "lat", "lon", "Waterbody"),
  load_coords(path_today, "Latitude", "Longitude", "Waterbody"),
  load_coords(path_fallback, "Latitude", "Longitude", "Waterbody")
) %>%
  distinct(Waterbody_clean, .keep_all = TRUE)

pollutants_with_coords <- all_pollutants_long %>%
  left_join(coords_all, by = "Waterbody_clean") %>%
  select(Waterbody_clean, lat, lon, Pollutant, Value, Unit, Source)

write_csv(pollutants_with_coords, "waterbodies_pollutants_coords_units.csv")
cat("✅ Saved: waterbodies_pollutants_coords_units.csv\n")









library(tidyverse)

gemstat_folder <- "C:/Users/lenas/Downloads/GFQA_v2off"

station_meta <- read_delim(file.path(gemstat_folder, "GEMStat_station_metadata.csv"),
                           delim = ";", locale = locale(encoding = "ISO-8859-1"),
                           show_col_types = FALSE) %>%
  rename(
    Station_ID = `GEMS Station Number`,
    Latitude = Latitude,
    Longitude = Longitude
  ) %>%
  mutate(Waterbody_clean = clean_waterbody(`Station Identifier`)) %>%
  select(Station_ID, Waterbody_clean, lat = Latitude, lon = Longitude)

valid_files <- c(
  "Persistent_Organic_Pesticides.csv", "Pesticide_A_B.csv", "Pesticides_C_D.csv", "Pesticides_E_to_L.csv",
  "Pesticides_M_to_R.csv", "Pesticides_S_to_Z.csv", "PAH.csv", "Pharmaceuticals.csv", "PFAS.csv", "Surfactant.csv",
  "Phenyl.csv", "Cyanide.csv", "Halocarbon.csv", "Aluminium.csv", "Antimony.csv", "Arsenic.csv", "Barium.csv",
  "Berillium.csv", "Bismuth.csv", "Cadmium.csv", "Caesium.csv", "Cerium.csv", "Chromium.csv", "Cobalt.csv",
  "Copper.csv", "Gallium.csv", "Iron.csv", "Lanthanum.csv", "Lead.csv", "Lithium.csv", "Manganese.csv",
  "Mercury.csv", "Molybdenum.csv", "Nickel.csv", "Niobium.csv", "Platinum.csv", "Rubidium.csv", "Selenium.csv",
  "Silicon.csv", "Silver.csv", "Strontium.csv", "Thallium.csv", "Tin.csv", "Titanium.csv", "Tungsten.csv",
  "Uranium.csv", "Vanadium.csv", "Yttrium.csv", "Zinc.csv"
)

load_gemstat_pollutant <- function(filename) {
  path <- file.path(gemstat_folder, filename)
  df <- read_delim(path, delim = ";", locale = locale(encoding = "ISO-8859-1"), show_col_types = FALSE)
  
  df %>%
    transmute(
      Station_ID = as.character(`GEMS.Station.Number`),
      Pollutant = tools::file_path_sans_ext(filename),
      Value = as.numeric(Value),
      Unit = Unit,
      Source = "GEMStat"
    )
}

gemstat_all <- map_dfr(valid_files, load_gemstat_pollutant)

gemstat_with_coords <- gemstat_all %>%
  left_join(station_meta, by = "Station_ID") %>%
  select(Waterbody_clean, lat, lon, Pollutant, Value, Unit, Source)



pollutants_with_coords <- pollutants_with_coords %>%
  mutate(
    lat = as.numeric(lat),
    lon = as.numeric(lon)
  )

gemstat_with_coords <- gemstat_with_coords %>%
  mutate(
    lat = as.numeric(lat),
    lon = as.numeric(lon)
  )

final_combined_pollution <- bind_rows(
  pollutants_with_coords,
  gemstat_with_coords
)

write_csv(final_combined_pollution, "all_waterbodies_pollutants_coords.csv")
cat("✅ Saved: all_waterbodies_pollutants_coords.csv\n")













library(tidyverse)
library(geosphere)

species_clean <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv", show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  select(species_name, lat, lon, processid) %>%
  mutate(across(c(lat, lon), as.numeric))  # important!

load_waterbodies <- function(path, lat_col, lon_col, name_col = "Waterbody", use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    mutate(Waterbody = as.character(.data[[name_col]])) %>%
    filter(!is.na(lat), !is.na(lon), between(lat, -90, 90), between(lon, -180, 180)) %>%
    select(Waterbody, lat, lon) %>%
    mutate(across(c(lat, lon), as.numeric))  # important!
}

pollution_points <- bind_rows(
  load_waterbodies("C:/Users/lenas/Downloads/GFQA_v2/GEMStat_station_metadata.csv", "Latitude", "Longitude", "Station Identifier", use_csv2 = TRUE),
  load_waterbodies("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv", "lat", "lon", "Waterbody"),
  load_waterbodies("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv", "Latitude", "Longitude", "Waterbody"),
  load_waterbodies("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv", "Latitude", "Longitude", "Waterbody")
) %>%
  distinct()

for (radius_km in 3:19) {
  message("▶️ Processing buffer: ", radius_km, " km")
  
  results <- species_clean %>%
    rowwise() %>%
    mutate(
      nearby_pollutants = {
        # calculate distance from this species point to all pollution points
        dists <- distHaversine(c(lon, lat), pollution_points[, c("lon", "lat")]) / 1000  # to km
        nearby <- pollution_points$Waterbody[dists <= radius_km]
        if (length(nearby) == 0) NA_character_ else paste(sort(unique(nearby)), collapse = "; ")
      }
    ) %>%
    ungroup()
  
  output_path <- sprintf("species_with_pollutants_%02dkm.csv", radius_km)
  write_csv(results, output_path)
  cat("✅ Saved:", output_path, "\n")
}



required <- c("tidyverse", "geosphere", "readxl")
for (pkg in required) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

species_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
waterbody_paths <- list(
  "C:/Users/lenas/Downloads/GFQA_v2/GEMStat_station_metadata.csv",
  "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv",
  "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv",
  "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"
)

doer_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_lakes_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
heavy_metals_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

species_df <- read_csv(species_path, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  select(species_name, lat, lon, processid) %>%
  mutate(across(c(lat, lon), as.numeric))

load_waterbodies <- function(path, lat_col, lon_col, name_col = "Waterbody", use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    filter(!is.na(lat), !is.na(lon), !is.na(.data[[name_col]]),
           between(lat, -90, 90), between(lon, -180, 180)) %>%
    mutate(Waterbody = as.character(.data[[name_col]])) %>%
    select(Waterbody, lat, lon)
}

pollution_points <- bind_rows(
  load_waterbodies(waterbody_paths[[1]], "Latitude", "Longitude", "Station Identifier", use_csv2 = TRUE),
  load_waterbodies(waterbody_paths[[2]], "lat", "lon", "Waterbody"),
  load_waterbodies(waterbody_paths[[3]], "Latitude", "Longitude", "Waterbody"),
  load_waterbodies(waterbody_paths[[4]], "Latitude", "Longitude", "Waterbody")
) %>%
  distinct()

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(Waterbody = as.character(Waterbody), Pollutant = Polymers)

plastic_lakes <- read_csv(plastic_lakes_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(Waterbody = as.character(lake), Pollutant = "Microplastics")

metals <- read_excel(heavy_metals_path, skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr),
               names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(Waterbody = as.character(Site), Pollutant)

eng <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(Waterbody = as.character(`Water Body`), Pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(Waterbody = as.character(Estuary), Pollutant = Determinand_Code)

all_pollutants <- bind_rows(doer, plastic_lakes, metals, eng, rid) %>%
  distinct() %>%
  group_by(Waterbody) %>%
  summarise(Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

for (radius_km in 3:19) {
  cat("🔄 Radius:", radius_km, "km...\n")
  
  results <- species_df %>%
    rowwise() %>%
    mutate(
      nearby_waterbodies = {
        dists <- distHaversine(c(lon, lat), pollution_points[, c("lon", "lat")]) / 1000
        nearby <- pollution_points$Waterbody[dists <= radius_km]
        if (length(nearby) == 0) NA_character_ else paste(sort(unique(nearby)), collapse = "; ")
      }
    ) %>%
    ungroup() %>%
    filter(!is.na(nearby_waterbodies)) %>%
    separate_rows(nearby_waterbodies, sep = "; ") %>%
    left_join(all_pollutants, by = c("nearby_waterbodies" = "Waterbody")) %>%
    group_by(species_name, lat, lon, processid) %>%
    summarise(
      waterbodies = paste(unique(nearby_waterbodies), collapse = "; "),
      nearby_pollutants = paste(unique(na.omit(Pollutants)), collapse = ", "),
      .groups = "drop"
    )
  
  output_path <- sprintf("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants_%02dkm_final.csv", radius_km)
  write_csv(results, output_path)
  cat("✅ Saved:", output_path, "\n")
}


library(tidyverse)
library(readxl)

doer_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_lakes_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
heavy_metals_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"


pollutant_types <- list()

pollutant_types$DOER <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Polymers)) %>%
  distinct(Pollutant = Polymers) %>%
  pull(Pollutant)

pollutant_types$PlasticLakes <- "Microplastics"

pollutant_types$HeavyMetals <- read_excel(heavy_metals_path, skip = 1) %>%
  select(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr) %>%
  names()

pollutant_types$England <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Pressure Tier 3`)) %>%
  distinct(Pollutant = `Pressure Tier 3`) %>%
  pull(Pollutant)

pollutant_types$RID <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Determinand_Code)) %>%
  distinct(Pollutant = Determinand_Code) %>%
  pull(Pollutant)

pollutants_df <- bind_rows(
  lapply(names(pollutant_types), function(source) {
    tibble(Source = source, Pollutant = pollutant_types[[source]])
  })
)

print(pollutants_df)




write_csv(pollutants_df, "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/pollutant_types_summary.csv")
cat("✅ Saved summary to: pollutant_types_summary.csv\n")




library(tidyverse)

results <- tibble(buffer_km = integer(), n_non_na = integer())

for (km in 3:19) {
  path <- paste0("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants_", km, "km.csv")
  
  if (file.exists(path)) {
    df <- read_csv(path, show_col_types = FALSE)
    
    count_non_na <- sum(!is.na(df$nearby_pollutants))
    
    results <- add_row(results, buffer_km = km, n_non_na = count_non_na)
  } else {
    warning(paste("File not found:", path))
  }
}

ggplot(results, aes(x = buffer_km, y = n_non_na)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(size = 3, color = "black") +
  labs(
    title = "Species Observations with ≥1 Nearby Pollutant",
    subtitle = "Counts by Buffer Radius (3–19 km)",
    x = "Buffer Radius (km)",
    y = "Observations with Pollutant"
  ) +
  theme_minimal()



















read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants_14km.csv", n_max = 1) |> colnames()























library(tidyverse)
library(readxl)
library(stringr)

km_base_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents"

doer_path          <- file.path(km_base_path, "Desktop/TFM/Pollutants/DOER  Microplastics Database.csv")
plastic_lakes_path <- file.path(km_base_path, "Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv")
heavy_metals_path  <- file.path(km_base_path, "Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx")
eng_challenges_path<- file.path(km_base_path, "Desktop/TFM/Pollutants/England_challenges.csv")
rid_path           <- file.path(km_base_path, "Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv")
gem_folder         <- "C:/Users/lenas/Downloads/GFQA_v2"

selected_gem_pollutants <- c(
  "Persistent_Organic_Pesticides", "Pesticide_A_B", "Pesticides_C_D",
  "Pesticides_E_to_L", "Pesticides_M_to_R", "Pesticides_S_to_Z",
  "PAH", "Pharmaceuticals", "PFAS", "Surfactant",
  "Phenyl", "Cyanide", "Halocarbon"
)

selected_heavy_metals <- c("Zn", "Cd", "Pb", "Cu", "Ni", "Mn", "As", "Cr")

clean_name <- function(x) {
  x %>% str_trim() %>% str_replace_all("\\s+", " ") %>% str_to_lower()
}

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(Waterbody_clean = clean_name(Waterbody), Pollutant = Polymers)

plastic_lakes <- read_csv(plastic_lakes_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(Waterbody_clean = clean_name(lake), Pollutant = "Microplastics")

metals_raw <- read_excel(heavy_metals_path, skip = 1)
metals_long <- metals_raw %>%
  pivot_longer(cols = any_of(selected_heavy_metals), names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(Waterbody_clean = clean_name(Site), Pollutant)

eng <- read_csv(eng_challenges_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(Waterbody_clean = clean_name(`Water Body`), Pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(Waterbody_clean = clean_name(Estuary), Pollutant = Determinand_Code)

gem_files <- list.files(gem_folder, pattern = "\\.csv$", full.names = TRUE)

read_gem <- function(path) {
  pol_name <- tools::file_path_sans_ext(basename(path))
  if (pol_name %in% selected_gem_pollutants) {
    df <- read_delim(path, delim = ";", show_col_types = FALSE, progress = FALSE)
    names(df)[1] <- "Station_ID"
    df %>%
      filter(!is.na(Station_ID)) %>%
      transmute(Waterbody_clean = clean_name(Station_ID), Pollutant = pol_name)
  } else {
    NULL
  }
}

gem_pollutants <- map_dfr(gem_files, read_gem)

all_pollutants <- bind_rows(doer, plastic_lakes, metals_long, eng, rid, gem_pollutants) %>%
  filter(!is.na(Waterbody_clean), !is.na(Pollutant)) %>%
  distinct()

for (km in 3:19) {
  padded_km <- str_pad(km, width = 2, pad = "0")
  file_path <- file.path(km_base_path, paste0("species_with_pollutants_", padded_km, "km.csv"))
  
  if (file.exists(file_path)) {
    df <- read_csv(file_path, show_col_types = FALSE)
    
    df_updated <- df %>%
      mutate(waterbodies_split = str_split(nearby_pollutants, ";")) %>%
      rowwise() %>%
      mutate(
        waterbodies_clean = list(clean_name(unlist(waterbodies_split))),
        matched_pollutants = list(
          all_pollutants %>%
            filter(Waterbody_clean %in% waterbodies_clean) %>%
            pull(Pollutant) %>%
            unique() %>%
            sort()
        ),
        matched_pollutants = paste(matched_pollutants, collapse = ", ")
      ) %>%
      ungroup() %>%
      select(-waterbodies_split, -waterbodies_clean)
    
    write_csv(df_updated, file_path)
    cat("✅ Annotated:", file_path, "\n")
  } else {
    cat("⚠️ File not found:", file_path, "\n")
  }
}


library(tidyverse)
library(geosphere)
library(readxl)

species_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/branch/Cleanbranchcsv.csv"
wb_paths <- list(
  polluted = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv",
  today    = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv",
  fallback = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv",
  gemstat  = "C:/Users/lenas/Downloads/GFQA_v2off/GEMStat_station_metadata.csv"
)

doer_path      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_path   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
metals_path    <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_path       <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path       <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"

species_df <- read_csv(species_path, show_col_types = FALSE) %>%
  filter(!is.na(species_name), !is.na(processid), !is.na(lat), !is.na(lon)) %>%
  distinct(species_name, processid, lat, lon)

load_wb <- function(path, latcol, loncol, namecol, is_csv2 = FALSE) {
  (if (is_csv2) read_csv2(path) else read_csv(path)) %>%
    rename(lat = !!sym(latcol), lon = !!sym(loncol), waterbody = !!sym(namecol)) %>%
    filter(!is.na(lat), !is.na(lon), !is.na(waterbody)) %>%
    select(waterbody, lon = as.numeric(lon), lat = as.numeric(lat))
}

wb_list <- list(
  polluted = load_wb(wb_paths$polluted, "lat", "lon", "Waterbody"),
  today    = load_wb(wb_paths$today,    "Latitude", "Longitude", "Waterbody"),
  fallback = load_wb(wb_paths$fallback, "Latitude", "Longitude", "Waterbody"),
  gemstat  = load_wb(wb_paths$gemstat,  "Latitude", "Longitude", "Station Identifier", is_csv2 = TRUE)
)

waterbodies_df <- bind_rows(wb_list) %>% distinct()

clean_name <- function(x) str_to_lower(str_trim(x))

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(waterbody = clean_name(Waterbody), pollutant = Polymers)

plastic <- read_csv(plastic_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(waterbody = clean_name(lake), pollutant = "Microplastics")

metals <- read_excel(metals_path, skip = 1) %>%
  pivot_longer(cols = c(Zn, Cd, Pb, Cu, Ni, Mn, As, Cr),
               names_to = "pollutant", values_to = "value") %>%
  filter(!is.na(value)) %>%
  transmute(waterbody = clean_name(Site), pollutant)

eng <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(waterbody = clean_name(`Water Body`), pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(waterbody = clean_name(Estuary), pollutant = Determinand_Code)

pollutants_df <- bind_rows(doer, plastic, metals, eng, rid) %>% distinct()

match_species_waterbodies <- function(radius) {
  species_df %>%
    rowwise() %>%
    mutate(wb_found = {
      d <- distHaversine(c(lon, lat), waterbodies_df[, c("lon","lat")]) / 1000
      wbs <- waterbodies_df$waterbody[d <= radius]
      if (length(wbs)) paste(sort(unique(wbs)), collapse = ";") else NA_character_
    }) %>%
    ungroup() %>%
    filter(!is.na(wb_found)) %>%
    separate_rows(wb_found, sep = ";") %>%
    transmute(species_name, processid, lat, lon, waterbody = wb_found)
}

enrich_with_pollutants <- function(df) {
  df %>%
    mutate(waterbody_clean = clean_name(waterbody)) %>%
    left_join(pollutants_df, by = c("waterbody_clean" = "waterbody")) %>%
    group_by(species_name, processid, lat, lon, waterbody) %>%
    summarise(pollutants = paste(unique(na.omit(pollutant)), collapse = ";"), .groups = "drop")
}

radii <- 3:19
for (radius in radii) {
  cat("🔄 Radius:", radius, "km\n")
  
  matched   <- match_species_waterbodies(radius)
  enriched  <- enrich_with_pollutants(matched)
  enriched  <- enriched %>% mutate(radius_km = radius)
  
  out_file <- sprintf("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants_%02dkm.csv", radius)
  write_csv(enriched, out_file)
  
  cat("✅ Saved:", out_file, "\n")
}





library(tidyverse)
library(geosphere)
library(readxl)
library(stringr)

base_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents"
gem_path  <- file.path(base_path, "Downloads/GFQA_v2off")

species_file     <- file.path(base_path, "Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv")
gemstat_points   <- "C:/Users/lenas/Downloads/GFQA_v2off/GEMStat_station_metadata.csv"
wb_polluted      <- file.path(base_path, "Waterbodies_with_Pollutants_and_Coords.csv")
wb_today         <- file.path(base_path, "geocoded_today.csv")
wb_fallback      <- file.path(base_path, "waterbodies_with_coords_fallback.csv")

doer_path        <- file.path(base_path, "Desktop/TFM/Pollutants/DOER  Microplastics Database.csv")
plastic_path     <- file.path(base_path, "Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv")
metals_path      <- file.path(base_path, "Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx")
eng_path         <- file.path(base_path, "Desktop/TFM/Pollutants/England_challenges.csv")
rid_path         <- file.path(base_path, "Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv")

output_file      <- file.path(base_path, "species_with_pollutants_15km_final.csv")

selected_gem <- c("Persistent_Organic_Pesticides", "Pesticide_A_B", "Pesticides_C_D",
                  "Pesticides_E_to_L", "Pesticides_M_to_R", "Pesticides_S_to_Z",
                  "PAH", "Pharmaceuticals", "PFAS", "Surfactant",
                  "Phenyl", "Cyanide", "Halocarbon")
selected_metals <- c("Zn", "Cd", "Pb", "Cu", "Ni", "Mn", "As", "Cr")

clean_name <- function(x) {
  x %>% str_to_lower() %>% str_trim() %>% str_replace_all("\\s+", " ")
}

species_df <- read_csv(species_file, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  transmute(species_name, lat = as.numeric(lat), lon = as.numeric(lon), processid)

load_wb <- function(path, lat_col, lon_col, name_col, use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    filter(!is.na(lat), !is.na(lon), !is.na(.data[[name_col]]),
           between(lat, -90, 90), between(lon, -180, 180)) %>%
    mutate(Waterbody = as.character(.data[[name_col]])) %>%
    select(Waterbody, lat, lon)
}

waterbodies <- bind_rows(
  load_wb(gemstat_points, "Latitude", "Longitude", "GEMS Station Number", use_csv2 = TRUE),
  load_wb(wb_polluted, "lat", "lon", "Waterbody"),
  load_wb(wb_today, "Latitude", "Longitude", "Waterbody"),
  load_wb(wb_fallback, "Latitude", "Longitude", "Waterbody")
) %>%
  distinct()

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(Waterbody_clean = clean_name(Waterbody), Pollutant = Polymers)

plastic <- read_csv(plastic_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(Waterbody_clean = clean_name(lake), Pollutant = "Microplastics")

metals <- read_excel(metals_path, skip = 1) %>%
  pivot_longer(cols = all_of(selected_metals), names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(Waterbody_clean = clean_name(Site), Pollutant)

eng <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(Waterbody_clean = clean_name(`Water Body`), Pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(Waterbody_clean = clean_name(Estuary), Pollutant = Determinand_Code)

gem_files <- list.files(gem_path, pattern = "\\.csv$", full.names = TRUE)

gem <- map_dfr(gem_files, function(path) {
  pol <- tools::file_path_sans_ext(basename(path))
  if (pol %in% selected_gem) {
    read_delim(path, delim = ";", show_col_types = FALSE) %>%
      filter(!is.na(`GEMS.Station.Number`)) %>%
      transmute(Waterbody_clean = clean_name(as.character(`GEMS.Station.Number`)), Pollutant = pol)
  } else NULL
})

all_pollutants <- bind_rows(doer, plastic, metals, eng, rid, gem) %>%
  distinct() %>%
  group_by(Waterbody_clean) %>%
  summarise(Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

results <- species_df %>%
  rowwise() %>%
  mutate(
    waterbodies = {
      d <- distHaversine(c(lon, lat), waterbodies[, c("lon", "lat")]) / 1000
      wb <- waterbodies$Waterbody[d <= 15]
      if (length(wb) == 0) NA_character_ else paste(sort(unique(wb)), collapse = "; ")
    }
  ) %>%
  ungroup() %>%
  filter(!is.na(waterbodies)) %>%
  mutate(wb_clean = clean_name(waterbodies)) %>%
  rowwise() %>%
  mutate(
    matched_pollutants = {
      wbs <- str_split(wb_clean, ";\\s*")[[1]]
      pols <- all_pollutants %>% filter(Waterbody_clean %in% wbs) %>% pull(Pollutants)
      if (length(pols) == 0) NA_character_ else paste(unique(unlist(str_split(pols, ",\\s*"))), collapse = ", ")
    }
  ) %>%
  ungroup() %>%
  select(species_name, lat, lon, processid, waterbodies, matched_pollutants)

write_csv(results, output_file)
cat("✅ Saved:", output_file, "\n")




library(tidyverse)
library(geosphere)
library(readxl)
library(stringr)

base_path     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents"
gem_path      <- file.path(base_path, "Downloads/GFQA_v2off")
species_file  <- file.path(base_path, "Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv")
gemstat_meta  <- file.path(gem_path, "GEMStat_station_metadata.csv")

doer_path     <- file.path(base_path, "Desktop/TFM/Pollutants/DOER  Microplastics Database.csv")
plastic_path  <- file.path(base_path, "Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv")
metals_path   <- file.path(base_path, "Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx")
eng_path      <- file.path(base_path, "Desktop/TFM/Pollutants/England_challenges.csv")
rid_path      <- file.path(base_path, "Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv")

output_file   <- file.path(base_path, "species_with_pollutants_15km_final.csv")

selected_gem <- c("Persistent_Organic_Pesticides", "Pesticide_A_B", "Pesticides_C_D",
                  "Pesticides_E_to_L", "Pesticides_M_to_R", "Pesticides_S_to_Z",
                  "PAH", "Pharmaceuticals", "PFAS", "Surfactant",
                  "Phenyl", "Cyanide", "Halocarbon")
selected_metals <- c("Zn", "Cd", "Pb", "Cu", "Ni", "Mn", "As", "Cr")

clean_name <- function(x) {
  x %>% str_to_lower() %>% str_trim() %>% str_replace_all("\\s+", " ")
}

species_df <- read_csv(species_file, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  transmute(species_name, lat = as.numeric(lat), lon = as.numeric(lon), processid)

doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(Waterbody_clean = clean_name(Waterbody), Pollutant = Polymers)

plastic <- read_csv(plastic_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(Waterbody_clean = clean_name(lake), Pollutant = "Microplastics")

metals <- read_excel(metals_path, skip = 1) %>%
  pivot_longer(cols = all_of(selected_metals), names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(Waterbody_clean = clean_name(Site), Pollutant)

eng <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(Waterbody_clean = clean_name(`Water Body`), Pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(Waterbody_clean = clean_name(Estuary), Pollutant = Determinand_Code)

gem_files <- list.files(gem_path, pattern = "\\.csv$", full.names = TRUE)

gem_pollutants <- map_dfr(gem_files, function(path) {
  pol <- tools::file_path_sans_ext(basename(path))
  if (pol %in% selected_gem) {
    read_delim(path, delim = ";", show_col_types = FALSE) %>%
      filter(!is.na(`GEMS.Station.Number`)) %>%
      transmute(Station_ID = as.character(`GEMS.Station.Number`), Pollutant = pol)
  } else NULL
})

gem_coords <- read_csv2(gemstat_meta, show_col_types = FALSE) %>%
  filter(!is.na(`Latitude`), !is.na(`Longitude`), !is.na(`GEMS Station Number`)) %>%
  transmute(
    Station_ID = as.character(`GEMS Station Number`),
    lat = as.numeric(Latitude),
    lon = as.numeric(Longitude)
  )

gem_full <- gem_pollutants %>%
  left_join(gem_coords, by = "Station_ID") %>%
  filter(!is.na(lat), !is.na(lon))

gem_per_species <- species_df %>%
  rowwise() %>%
  mutate(
    gem_pollutants = {
      dists <- distHaversine(c(lon, lat), gem_full[, c("lon", "lat")]) / 1000
      matched <- gem_full[dists <= 15, ]
      if (nrow(matched) == 0) NA_character_
      else paste(sort(unique(matched$Pollutant)), collapse = ", ")
    }
  ) %>%
  ungroup()

all_pollutants <- bind_rows(doer, plastic, metals, eng, rid) %>%
  distinct() %>%
  group_by(Waterbody_clean) %>%
  summarise(Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

# Load GEMStat waterbodies for name-based matching
waterbody_coords <- gem_coords %>%
  transmute(Waterbody = Station_ID, lat, lon) %>%
  filter(!is.na(lat), !is.na(lon))

species_named <- species_df %>%
  rowwise() %>%
  mutate(
    waterbodies = {
      d <- distHaversine(c(lon, lat), waterbody_coords[, c("lon", "lat")]) / 1000
      wb <- waterbody_coords$Waterbody[d <= 15]
      if (length(wb) == 0) NA_character_ else paste(sort(unique(wb)), collapse = "; ")
    }
  ) %>%
  ungroup() %>%
  filter(!is.na(waterbodies)) %>%
  mutate(wb_clean = clean_name(waterbodies)) %>%
  rowwise() %>%
  mutate(
    name_pollutants = {
      wbs <- str_split(wb_clean, ";\\s*")[[1]]
      pols <- all_pollutants %>% filter(Waterbody_clean %in% wbs) %>% pull(Pollutants)
      if (length(pols) == 0) NA_character_ else paste(unique(unlist(str_split(pols, ",\\s*"))), collapse = ", ")
    }
  ) %>%
  ungroup()

final <- species_named %>%
  left_join(gem_per_species %>% select(processid, gem_pollutants), by = "processid") %>%
  mutate(
    matched_pollutants = case_when(
      is.na(name_pollutants) & is.na(gem_pollutants) ~ NA_character_,
      is.na(name_pollutants) ~ gem_pollutants,
      is.na(gem_pollutants) ~ name_pollutants,
      TRUE ~ paste(name_pollutants, gem_pollutants, sep = ", ")
    )
  ) %>%
  select(species_name, lat, lon, processid, waterbodies, matched_pollutants)

write_csv(final, output_file)
cat("✅ Saved:", output_file, "\n")
