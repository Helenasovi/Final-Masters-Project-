##############################km 


library(tidyverse)
library(sf)
library(ggplot2)

path_species      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
path_gemstat      <- "C:/Users/lenas/Downloads/GFQA_v2/GEMStat_station_metadata.csv"
path_polluted101  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
path_today        <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv"
path_fallback     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"

species_all <- read_csv(path_species, show_col_types = FALSE) %>%
  filter(!is.na(species_name), !is.na(lat), !is.na(lon))

species_sf <- species_all %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(3857)

load_waterbodies <- function(path, lat_col, lon_col, name_col = "Waterbody", use_csv2 = FALSE) {
  df <- if (use_csv2) read_csv2(path, show_col_types = FALSE) else read_csv(path, show_col_types = FALSE)
  
  df %>%
    rename(lat = !!sym(lat_col), lon = !!sym(lon_col)) %>%
    mutate(Waterbody = as.character(.data[[name_col]])) %>%
    filter(!is.na(lat), !is.na(lon), between(lat, -90, 90), between(lon, -180, 180)) %>%
    select(Waterbody, lat, lon)
}

gemstat_clean   <- load_waterbodies(path_gemstat, "Latitude", "Longitude", "GEMS Station Number", use_csv2 = TRUE)
polluted_clean  <- load_waterbodies(path_polluted101, "lat", "lon", "Waterbody")
today_clean     <- load_waterbodies(path_today, "Latitude", "Longitude", "Waterbody")
fallback_clean  <- load_waterbodies(path_fallback, "Latitude", "Longitude", "Waterbody")

waterbodies_all <- bind_rows(gemstat_clean, polluted_clean, today_clean, fallback_clean) %>%
  distinct(Waterbody, lat, lon)

waterbodies_sf <- waterbodies_all %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(3857)

###############################################################
# Buffer each species point by  km
###############################################################
species_buffers <- st_buffer(species_sf, dist = 10000)

species_near_water <- st_join(species_buffers, waterbodies_sf, join = st_intersects, left = FALSE)

species_summary <- species_near_water %>%
  st_drop_geometry() %>%
  group_by(sampleid, species_name, processid) %>%
  summarise(
    n_waterbodies = n(),
    waterbody_names = paste(unique(Waterbody), collapse = "; "),
    .groups = "drop"
  )

write_csv(species_summary, "species_with_nearby_waterbodies.csv")
cat("✅ Saved: species_with_nearby_waterbodies.csv\n")














library(tidyverse)
library(readxl)

species_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_nearby_waterbodies.csv"
output_path  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv"

doer_path     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/DOER  Microplastics Database.csv"
plastic_path  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/!!Microplasic/GIS_ready_plastic_lakes.csv"
metals_path   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/Heavy_Metal_Concentrations.xlsx"
eng_path      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/England_challenges.csv"
rid_path      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Pollutants/download_12860_'RID_Data_Input_of_Hg_Cd_Pb_Indicator_Assessment'.csv"
gemstat_folder <- "C:/Users/lenas/Downloads/GFQA_v2off"

clean_wb <- function(x) {
  x %>% str_trim() %>% str_replace_all("\\s+", " ") %>% str_to_lower()
}

species_df <- read_csv(species_path, show_col_types = FALSE) %>%
  mutate(waterbody_names = as.character(waterbody_names)) %>%
  separate_rows(waterbody_names, sep = ";") %>%                           # split multiple waterbodies
  mutate(
    wb_clean = clean_wb(waterbody_names),
    wb_upper = toupper(wb_clean)
  )

gem_files <- list.files(gemstat_folder, pattern = "\\.csv$", full.names = TRUE)

load_gem_pollutants <- function(file_path) {
  pollutant <- tools::file_path_sans_ext(basename(file_path))
  df <- tryCatch(read_delim(file_path, delim = ";", show_col_types = FALSE), error = function(e) NULL)
  if (!is.null(df) && "GEMS.Station.Number" %in% names(df)) {
    df %>%
      filter(!is.na(`GEMS.Station.Number`)) %>%
      transmute(
        wb_upper = toupper(as.character(`GEMS.Station.Number`)),
        Pollutant = pollutant
      )
  } else {
    tibble(wb_upper = character(0), Pollutant = character(0))
  }
}

gem_data <- map_dfr(gem_files, load_gem_pollutants)


doer <- read_csv(doer_path, show_col_types = FALSE) %>%
  filter(!is.na(Waterbody), !is.na(Polymers)) %>%
  transmute(wb_upper = toupper(clean_wb(Waterbody)), Pollutant = Polymers)

plastic <- read_csv(plastic_path, show_col_types = FALSE) %>%
  filter(!is.na(lake), !is.na(MPs_m3)) %>%
  transmute(wb_upper = toupper(clean_wb(lake)), Pollutant = "Microplastics")

metals_raw <- read_excel(metals_path, skip = 1)
metal_cols <- metals_raw %>% select(where(is.numeric)) %>% colnames()

metals <- metals_raw %>%
  pivot_longer(cols = all_of(metal_cols), names_to = "Pollutant", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  transmute(wb_upper = toupper(clean_wb(Site)), Pollutant)

eng <- read_csv(eng_path, show_col_types = FALSE) %>%
  filter(!is.na(`Water Body`), !is.na(`Pressure Tier 3`)) %>%
  transmute(wb_upper = toupper(clean_wb(`Water Body`)), Pollutant = `Pressure Tier 3`)

rid <- read_csv(rid_path, show_col_types = FALSE) %>%
  filter(!is.na(Estuary), !is.na(Determinand_Code)) %>%
  transmute(wb_upper = toupper(clean_wb(Estuary)), Pollutant = Determinand_Code)

# === 🔗 Combine all pollutant records
all_pollutants <- bind_rows(doer, plastic, metals, eng, rid, gem_data) %>%
  distinct(wb_upper, Pollutant) %>%
  group_by(wb_upper) %>%
  summarise(Pollutants = paste(unique(Pollutant), collapse = ", "), .groups = "drop")

# === 🔁 Join into species dataframe
final_df <- species_df %>%
  left_join(all_pollutants, by = "wb_upper")

# === ✅ FILTER ONLY rows WITH pollution match
with_pollution_df <- final_df %>%
  filter(!is.na(Pollutants))

# === 💾 Save output
write_csv(with_pollution_df, output_path)
cat("✅ Saved only matched samples with pollutants to:\n", output_path, "\n")









library(tidyverse)

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
               show_col_types = FALSE)

pollutants <- df %>%
  filter(!is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*") %>%
  distinct(Pollutants) %>%
  rename(Pollutant = Pollutants) %>%
  arrange(Pollutant)

pollutants <- pollutants %>%
  mutate(Group = "")

write_csv(pollutants, "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/pollutant_classification_template.csv")
cat("✅ File saved: pollutant_classification_template.csv\n")

































library(tidyverse)

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
               show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*")  # handles comma and optional space

species_pollutant_matrix <- df_long %>%
  select(species_name, Pollutants) %>%
  mutate(value = 1) %>%
  distinct() %>%
  pivot_wider(names_from = Pollutants, values_from = value, values_fill = 0)

if ("Penilia avirostris" %in% species_pollutant_matrix$species_name) {
  species_pollutant_matrix <- species_pollutant_matrix %>%
    filter(species_name != "Penilia avirostris")
  message("Removed marine species: Penilia avirostris")
}



write_csv(species_pollutant_matrix,
          "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_pollutant_matrix_clean.csv")

cat("✅ Matrix saved: species_pollutant_matrix_clean.csv\n")




















library(tidyverse)

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
               show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*")  # handles comma and optional space

pollutant_species_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0)

write_csv(pollutant_species_matrix,
          "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/pollutant_species_matrix_clean.csv")

cat("✅ Matrix saved: pollutant_species_matrix_clean.csv\n")










######q1Does species richness vary across pollutant types?
#Test: Kruskal–Wallis and Dunn post-hoc test
#Explanation: Compare the number of species found per pollutant across categories (Metals, Pesticides, Plastics, etc.)


library(tidyverse)

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
               show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*")  # handles comma + space

pollutant_species_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0)

richness_df <- pollutant_species_matrix %>%
  column_to_rownames("Pollutants") %>%
  mutate(n_species = rowSums(. > 0)) %>%
  rownames_to_column("Pollutant")






richness_df <- richness_df %>%
  mutate(group = case_when(
    # Metals
    Pollutant %in% c("Aluminium", "Antimony", "Arsenic", "Barium", "Berillium", "Bismuth", "Boron", "Cadmium",
                     "Caesium", "Calcium", "Cerium", "Chromium", "Cobalt", "Copper", "Fluoride", "Gallium", "Iron",
                     "Lanthanum", "Lead", "Lithium", "Magnesium", "Manganese", "Mercury", "Molybdenum", "Nickel",
                     "Niobium", "Platinum", "Potassium", "Rubidium", "Selenium", "Silicon", "Silver", "Sodium",
                     "Strontium", "Thallium", "Tin", "Titanium", "Tungsten", "Uranium", "Vanadium",
                     "Yttrium", "Zinc") ~ "Metals",
    
    # Pesticides
    Pollutant %in% c("Pesticide_A_B", "Pesticides_C_D", "Pesticides_E_to_L", 
                     "Pesticides_M_to_R", "Pesticides_S_to_Z", "Persistent_Organic_Pesticides") ~ "Pesticides",
    
    # Plastics
    Pollutant %in% c("polypropylene", "polyethylene", "poly(hexadecyl) methacrylate",
                     "low-density polyethylene", "high-density polyethylene",
                     "ethylene/ethyl acrylate copolymer", "Micropastics") ~ "Plastics",
    
   
    # Toxic Organics
    Pollutant %in% c("Halocarbon", "Cyanide", "Surfactant", "Flux", "PAH", "Phenyl",
                     "Volatile_Organic_Compounds") ~ "Toxic Organics",
   
   
    # Unclassified
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(group))

write_csv(richness_df,
          "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_richness_selected_groups.csv")

cat("✅ Done: species richness per pollutant for selected groups.\n")


library(rstatix)
library(ggplot2)

kw_result <- kruskal_test(richness_df, n_species ~ group)
print(kw_result)

if (kw_result$p < 0.05) {
  dunn_result <- richness_df %>%
    dunn_test(n_species ~ group, p.adjust.method = "BH")
  print(dunn_result)
}

ggplot(richness_df, aes(x = group, y = n_species, fill = group)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.8) +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(title = "Species Richness by Pollutant Group",
       x = "Pollutant Group", y = "Number of Species") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")







library(dplyr)

richness_df %>%
  summarise(
    min_richness = min(n_species),
    max_richness = max(n_species)
  )

richness_df %>%
  group_by(group) %>%
  summarise(median_richness = median(n_species))





















#Q2: Does Shannon diversity vary across pollutant types?
#Test: Kruskal–Wallis and Dunn post-hoc test
#Explanation: Use Shannon index to compare taxonomic diversity across different pollutant types.

library(tidyverse)
library(vegan)     
library(rstatix)   

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
               show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*")

pollutant_species_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0)

shannon_df <- pollutant_species_matrix %>%
  column_to_rownames("Pollutants") %>%
  mutate(shannon = diversity(., index = "shannon")) %>%
  rownames_to_column("Pollutant")

shannon_df <- shannon_df %>%
  mutate(group = case_when(
    # Metals
    Pollutant %in% c("Aluminium", "Antimony", "Arsenic", "Barium", "Berillium", "Bismuth", "Boron", "Cadmium",
                     "Caesium", "Calcium", "Cerium", "Chromium", "Cobalt", "Copper", "Fluoride", "Gallium", "Iron",
                     "Lanthanum", "Lead", "Lithium", "Magnesium", "Manganese", "Mercury", "Molybdenum", "Nickel",
                     "Niobium", "Platinum", "Potassium", "Rubidium", "Selenium", "Silicon", "Silver", "Sodium",
                     "Strontium", "Thallium", "Tin", "Titanium", "Tungsten", "Uranium", "Vanadium",
                     "Yttrium", "Zinc") ~ "Metals",
    
    # Pesticides
    Pollutant %in% c("Pesticide_A_B", "Pesticides_C_D", "Pesticides_E_to_L", 
                     "Pesticides_M_to_R", "Pesticides_S_to_Z", "Persistent_Organic_Pesticides") ~ "Pesticides",
    
    # Plastics
    Pollutant %in% c("polypropylene", "polyethylene", "poly(hexadecyl) methacrylate",
                     "low-density polyethylene", "high-density polyethylene",
                     "ethylene/ethyl acrylate copolymer", "Micropastics") ~ "Plastics",
    
    
    # Toxic Organics
    Pollutant %in% c("Halocarbon", "Cyanide", "Surfactant", "Flux", "PAH", "Phenyl",
                     "Volatile_Organic_Compounds") ~ "Toxic Organics",
    
    
    # Unclassified
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(group))
kw_result <- kruskal_test(shannon_df, shannon ~ group)
print(kw_result)

if (kw_result$p < 0.05) {
  dunn_result <- shannon_df %>%
    dunn_test(shannon ~ group, p.adjust.method = "BH")
  print(dunn_result)
}

ggplot(shannon_df, aes(x = group, y = shannon, fill = group)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.8) +
  geom_jitter(width = 0.15, alpha = 0.6) +
  labs(title = "Shannon Diversity by Pollutant Group",
       x = "Pollutant Group", y = "Shannon Index (H')") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")












#####Q3: Do species communities differ between pollutant types?
#Test: PERMANOVA with Jaccard distance
#Explanation: Compare presence/absence-based community composition by pollutant group.

library(tidyverse)
library(vegan)

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv",
               show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*")

comm_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0) %>%
  column_to_rownames("Pollutants")

meta_df <- rownames_to_column(comm_matrix, "Pollutant") %>%
  mutate(group = case_when(
    # Metals
    Pollutant %in% c("Aluminium", "Antimony", "Arsenic", "Barium", "Berillium", "Bismuth", "Boron", "Cadmium",
                     "Caesium", "Calcium", "Cerium", "Chromium", "Cobalt", "Copper", "Fluoride", "Gallium", "Iron",
                     "Lanthanum", "Lead", "Lithium", "Magnesium", "Manganese", "Mercury", "Molybdenum", "Nickel",
                     "Niobium", "Platinum", "Potassium", "Rubidium", "Selenium", "Silicon", "Silver", "Sodium",
                     "Strontium", "Thallium", "Tin", "Titanium", "Tungsten", "Uranium", "Vanadium",
                     "Yttrium", "Zinc") ~ "Metals",
    
    # Pesticides
    Pollutant %in% c("Pesticide_A_B", "Pesticides_C_D", "Pesticides_E_to_L", 
                     "Pesticides_M_to_R", "Pesticides_S_to_Z", "Persistent_Organic_Pesticides") ~ "Pesticides",
    
    # Plastics
    Pollutant %in% c("polypropylene", "polyethylene", "poly(hexadecyl) methacrylate",
                     "low-density polyethylene", "high-density polyethylene",
                     "ethylene/ethyl acrylate copolymer", "Micropastics") ~ "Plastics",
    
    
    # Toxic Organics
    Pollutant %in% c("Halocarbon", "Cyanide", "Surfactant", "Flux", "PAH", "Phenyl",
                     "Volatile_Organic_Compounds") ~ "Toxic Organics",
    
    
    # Unclassified
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(group)) %>%
  column_to_rownames("Pollutant")

comm_filtered <- comm_matrix[rownames(meta_df), ]

jaccard_dist <- vegdist(comm_filtered, method = "jaccard", binary = TRUE)
permanova_q3 <- adonis2(jaccard_dist ~ group, data = meta_df, permutations = 9999)
print(permanova_q3)





library(tidyverse)
library(vegan)



pcoa_res <- cmdscale(jaccard_dist, eig = TRUE, k = 2)  # 2D

pcoa_df <- as.data.frame(pcoa_res$points)
colnames(pcoa_df) <- c("PCoA1", "PCoA2")
pcoa_df$Pollutant <- rownames(pcoa_df)

pcoa_df <- left_join(pcoa_df,
                     meta_df %>% rownames_to_column("Pollutant") %>% select(Pollutant, group),
                     by = "Pollutant")

var_expl <- round(100 * pcoa_res$eig[1:2] / sum(pcoa_res$eig), 1)

ggplot(pcoa_df, aes(x = PCoA1, y = PCoA2, color = group)) +
  geom_point(size = 3, alpha = 0.8) +
  stat_ellipse(type = "norm", linetype = 2, alpha = 0.5) +
  labs(title = "PCoA of Species Composition by Pollutant Group",
       x = paste0("PCoA1 (", var_expl[1], "%)"),
       y = paste0("PCoA2 (", var_expl[2], "%)"),
       color = "Pollutant Group") +
  theme_minimal(base_size = 14)




###Q4: How much variation in species composition is explained by pollutant type?
#Test: PERMANOVA R²
#Explanation: Report % of β-diversity explained by pollutant type (effect size).


library(tidyverse)
library(vegan)

# (Assume you've already run PERMANOVA in Q3:)
# permanova_q3 <- adonis2(jaccard_dist ~ group, data = meta_df, permutations = 9999)

r_squared_q4 <- permanova_q3$R2[1]  # R² from the model (group)
residual_q4  <- permanova_q3$R2[2]  # R² for residuals

cat("✅ Q4 – Proportion of β-diversity explained by pollutant group:", 
    round(r_squared_q4 * 100, 1), "%\n")



variance_df <- tibble(
  Component = c("Pollutant Group", "Residual"),
  R2 = c(r_squared_q4, residual_q4)
)

ggplot(variance_df, aes(x = Component, y = R2, fill = Component)) +
  geom_col(width = 0.6, alpha = 0.8) +
  geom_text(aes(label = paste0(round(R2 * 100, 1), "%")), 
            vjust = -0.5, size = 5) +
  labs(title = "Q4 · Variance in Species Composition Explained",
       y = "Proportion of β-Diversity (Jaccard R²)",
       x = "") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")





# Q5 · Mantel Test

suppressPackageStartupMessages({
  library(tidyverse)
  library(vegan)
})

path_species_pollutants <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv"

df_long <- read_csv(path_species_pollutants, show_col_types = FALSE) %>%
  filter(!is.na(Pollutants), !is.na(species_name)) %>%
  separate_rows(Pollutants, sep = ",\\s*")

comm_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1L) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0) %>%
  column_to_rownames("Pollutants")

group_df <- tibble(Pollutant = rownames(comm_matrix)) %>%
  mutate(group = case_when(
    Pollutant %in% c("Aluminium","Antimony","Arsenic","Barium","Berillium","Bismuth","Boron","Cadmium",
                     "Caesium","Calcium","Cerium","Chromium","Cobalt","Copper","Fluoride","Gallium","Iron",
                     "Lanthanum","Lead","Lithium","Magnesium","Manganese","Mercury","Molybdenum","Nickel",
                     "Niobium","Platinum","Potassium","Rubidium","Selenium","Silicon","Silver","Sodium",
                     "Strontium","Thallium","Tin","Titanium","Tungsten","Uranium","Vanadium","Yttrium","Zinc") ~ "Metals",
    Pollutant %in% c("polypropylene","polyethylene","poly(hexadecyl) methacrylate",
                     "low-density polyethylene","high-density polyethylene",
                     "ethylene/ethyl acrylate copolymer","Microplastics") ~ "Plastics",
    Pollutant %in% c("Pesticide_A_B","Pesticides_C_D","Pesticides_E_to_L",
                     "Pesticides_M_to_R","Pesticides_S_to_Z","Persistent_Organic_Pesticides") ~ "Pesticides",
    Pollutant %in% c("Halocarbon","Cyanide","Surfactant","Flux","PAH","Phenyl",
                     "Volatile_Organic_Compounds") ~ "Toxic Organics",
    TRUE ~ NA_character_
  )) %>%
  drop_na()

comm_filtered <- comm_matrix[match(group_df$Pollutant, rownames(comm_matrix)), , drop = FALSE]
stopifnot(nrow(comm_filtered) == nrow(group_df))

# Response: species composition dissimilarity among pollutants
sp_dist <- vegdist(comm_filtered, method = "jaccard", binary = TRUE)

env_model <- model.matrix(~ group - 1, data = group_df)
env_dist  <- dist(scale(env_model))   

set.seed(123)
mantel_q5 <- mantel(sp_dist, env_dist, method = "spearman", permutations = 9999)
print(mantel_q5)

out_txt <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Q5_mantel_summary.txt"
capture.output(mantel_q5, file = out_txt)
cat("✅ Q5 saved:", out_txt, "\n")








# Q6 · db-RDA (distance-based RDA)

suppressPackageStartupMessages({
  library(tidyverse)
  library(vegan)
})

path_species_pollutants <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv"

df_long <- read_csv(path_species_pollutants, show_col_types = FALSE) %>%
  filter(!is.na(Pollutants), !is.na(species_name)) %>%
  separate_rows(Pollutants, sep = ",\\s*")

comm_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1L) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0) %>%
  column_to_rownames("Pollutants")

meta_df <- tibble(Pollutant = rownames(comm_matrix)) %>%
  mutate(group = case_when(
    Pollutant %in% c("Aluminium","Antimony","Arsenic","Barium","Berillium","Bismuth","Boron","Cadmium",
                     "Caesium","Calcium","Cerium","Chromium","Cobalt","Copper","Fluoride","Gallium","Iron",
                     "Lanthanum","Lead","Lithium","Magnesium","Manganese","Mercury","Molybdenum","Nickel",
                     "Niobium","Platinum","Potassium","Rubidium","Selenium","Silicon","Silver","Sodium",
                     "Strontium","Thallium","Tin","Titanium","Tungsten","Uranium","Vanadium","Yttrium","Zinc") ~ "Metals",
    Pollutant %in% c("polypropylene","polyethylene","poly(hexadecyl) methacrylate",
                     "low-density polyethylene","high-density polyethylene",
                     "ethylene/ethyl acrylate copolymer","Microplastics") ~ "Plastics",
    Pollutant %in% c("Pesticide_A_B","Pesticides_C_D","Pesticides_E_to_L",
                     "Pesticides_M_to_R","Pesticides_S_to_Z","Persistent_Organic_Pesticides") ~ "Pesticides",
    Pollutant %in% c("Halocarbon","Cyanide","Surfactant","Flux","PAH","Phenyl",
                     "Volatile_Organic_Compounds") ~ "Toxic Organics",
    TRUE ~ NA_character_
  )) %>%
  drop_na()

comm_filtered <- comm_matrix[meta_df$Pollutant[!is.na(meta_df$group)], , drop = FALSE]
meta_df <- meta_df %>% filter(!is.na(group))
stopifnot(nrow(comm_filtered) == nrow(meta_df))

d <- vegdist(comm_filtered, method = "jaccard", binary = TRUE)  # response distances

X <- as.data.frame(model.matrix(~ group - 1, data = meta_df))
rownames(X) <- meta_df$Pollutant

dbrda_res <- dbrda(d ~ ., data = X)

set.seed(123)
anova_model <- anova(dbrda_res, permutations = 9999)
anova_axes  <- anova(dbrda_res, by = "axis", permutations = 9999)
adj_r2      <- RsquareAdj(dbrda_res)$adj.r.squared

print(anova_model)
print(anova_axes)
cat("Adjusted R²:", round(adj_r2, 3), "\n")

plot(dbrda_res, main = "Q6 · db-RDA: species composition ~ pollutant predictors")

out_txt <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Q6_dbrda_summary.txt"
capture.output({
  print(anova_model)
  print(anova_axes)
  cat("Adjusted R²:", round(adj_r2, 3), "\n")
}, file = out_txt)
cat("✅ Q6 saved:", out_txt, "\n")



















#######

library(tidyverse)
library(randomForest)
library(ggplot2)

df <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/pollutant_species_matrix_clean.csv",
               show_col_types = FALSE)

df <- df %>% column_to_rownames("Pollutants")  # Set rownames
richness <- rowSums(df > 0)                    # Compute species richness per pollutant

rf_model <- randomForest(x = df,
                         y = richness,
                         importance = TRUE,
                         ntree = 500)

print(rf_model)

importance_mat <- importance(rf_model)

importance_df <- importance_mat %>%
  as.data.frame() %>%
  rownames_to_column("Species") %>%
  rename(IncMSE = `%IncMSE`) %>%
  arrange(desc(IncMSE))

top_imp <- importance_df %>% slice_max(IncMSE, n = 15)

ggplot(top_imp, aes(x = reorder(Species, IncMSE), y = IncMSE)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 15 Species for Predicting Richness",
       x = "Species", y = "Increase in MSE if Removed") +
  theme_minimal(base_size = 13)


#######













# Q7 — Indicator species (simple, robust, BH-adjusted)

suppressPackageStartupMessages({
  library(tidyverse)
  library(indicspecies)
  library(writexl)   # install.packages("writexl")  # run once if needed
})

pollutant_to_group <- function(p) {
  case_when(
    p %in% c("Aluminium","Antimony","Arsenic","Barium","Beryllium","Bismuth","Boron","Cadmium",
             "Caesium","Calcium","Cerium","Chromium","Cobalt","Copper","Fluoride","Gallium","Iron",
             "Lanthanum","Lead","Lithium","Magnesium","Manganese","Mercury","Molybdenum","Nickel",
             "Niobium","Platinum","Potassium","Rubidium","Selenium","Silicon","Silver","Sodium",
             "Strontium","Thallium","Tin","Titanium","Tungsten","Uranium","Vanadium","Yttrium","Zinc") ~ "Metals",
    p %in% c("polypropylene","polyethylene","poly(hexadecyl) methacrylate",
             "low-density polyethylene","high-density polyethylene",
             "ethylene/ethyl acrylate copolymer","Microplastics") ~ "Plastics",
    p %in% c("Pesticide_A_B","Pesticides_C_D","Pesticides_E_to_L",
             "Pesticides_M_to_R","Pesticides_S_to_Z","Persistent_Organic_Pesticides") ~ "Pesticides",
    p %in% c("Halocarbon","Cyanide","Surfactant","Flux","PAH","Phenyl",
             "Volatile_Organic_Compounds") ~ "Toxic Organics",
    TRUE ~ NA_character_
  )
}

swp_path   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv"
matrix_out <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/pollutant_species_matrix_clean.csv"
txt_out    <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7.txt"
bh_all_csv <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_BH_all.csv"
bh_sig_csv <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_BH_sig.csv"
t1_all_csv <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_TABLE1_all_BH.csv"
t1_sig_csv <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_TABLE1_sig_BH.csv"
t1_all_xlsx<- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_TABLE1_all_BH.xlsx"
t1_sig_xlsx<- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_TABLE1_sig_BH.xlsx"


df <- readr::read_csv(swp_path, show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants), !is.na(species_name)) %>%
  separate_rows(Pollutants, sep = ",\\s*") %>%
  filter(species_name != "Penilia avirostris")

pollutant_species_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1L) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0)

readr::write_csv(pollutant_species_matrix, matrix_out)
cat("✅ Saved clean matrix:", matrix_out, "\n")


poll_matrix <- readr::read_csv(matrix_out, show_col_types = FALSE) %>%
  column_to_rownames("Pollutants") %>%
  as.data.frame()

group_df <- tibble(Pollutant = rownames(poll_matrix)) %>%
  mutate(group = pollutant_to_group(Pollutant)) %>%
  filter(!is.na(group))
poll_matrix_filt <- poll_matrix[match(group_df$Pollutant, rownames(poll_matrix)), , drop = FALSE]
group_vector     <- factor(group_df$group)
stopifnot(nrow(poll_matrix_filt) == length(group_vector))

set.seed(123)
res_q7 <- multipatt(
  poll_matrix_filt,
  cluster = group_vector,
  func    = "IndVal.g",
  control = how(nperm = 9999)
)

summary_q7 <- summary(res_q7, indvalcomp = TRUE, alpha = 0.05)
sink(txt_out); print(summary_q7); sink()
cat("📝 Saved summary (raw p display):", txt_out, "\n")

sign_df <- as.data.frame(res_q7$sign) %>% tibble::rownames_to_column("Species")

bh_all <- sign_df %>%
  mutate(p.adj = p.adjust(p.value, method = "BH")) %>%
  arrange(p.adj)

bh_sig <- bh_all %>% filter(!is.na(p.adj), p.adj <= 0.05)

readr::write_csv(bh_all, bh_all_csv)
readr::write_csv(bh_sig, bh_sig_csv)
cat("💾 Saved BH CSVs:\n •", bh_all_csv, "\n •", bh_sig_csv, "\n")
cat("BH-significant n =", nrow(bh_sig), "\n")

grp_levels <- levels(group_vector)
comb_mat   <- res_q7$comb
comb_names <- apply(comb_mat, 2, function(col) paste(grp_levels[col == 1], collapse = " + "))

if (!is.null(res_q7$maxcls) && length(res_q7$maxcls) == nrow(sign_df)) {
  best_idx <- as.integer(res_q7$maxcls)
} else if (!is.null(res_q7$p.value)) {
  pmat <- res_q7$p.value
  best_idx <- apply(pmat, 1, function(x) { x[is.na(x)] <- Inf; which.min(x) })
} else {
  best_idx <- rep(NA_integer_, nrow(sign_df))
}
group_labels <- ifelse(is.na(best_idx), NA_character_, comb_names[best_idx])

table1 <- bh_all %>%
  mutate(Group = group_labels) %>%
  relocate(Species, Group, stat, p.value, p.adj)

readr::write_csv(table1, t1_all_csv)
readr::write_csv(filter(table1, !is.na(p.adj), p.adj <= 0.05), t1_sig_csv)
cat("💾 Saved Table 1 CSVs:\n •", t1_all_csv, "\n •", t1_sig_csv, "\n")

write_xlsx(list(
  Table1_ALL_BH = table1,
  Table1_SIG_BH = filter(table1, !is.na(p.adj), p.adj <= 0.05)
), path = t1_all_xlsx)
write_xlsx(filter(table1, !is.na(p.adj), p.adj <= 0.05), path = t1_sig_xlsx)
cat("📊 Saved Excel:\n •", t1_all_xlsx, "\n •", t1_sig_xlsx, "\n")













































# Q7 pipeline (rebuild matrix -> drop Penilia -> multipatt)  #

suppressPackageStartupMessages({
  library(tidyverse)
  library(indicspecies)
})


swp_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv"

df <- read_csv(swp_path, show_col_types = FALSE)

df_long <- df %>%
  filter(!is.na(Pollutants), !is.na(species_name)) %>%
  separate_rows(Pollutants, sep = ",\\s*")

pollutant_species_matrix <- df_long %>%
  select(Pollutants, species_name) %>%
  mutate(value = 1L) %>%
  distinct() %>%
  pivot_wider(names_from = species_name, values_from = value, values_fill = 0)

drop_name <- "Penilia avirostris"
if (drop_name %in% colnames(pollutant_species_matrix)) {
  pollutant_species_matrix <- pollutant_species_matrix %>% select(-all_of(drop_name))
  message("Removed species column: ", drop_name)
} else {
  message("No column named '", drop_name, "' found in pollutant_species_matrix.")
}

matrix_out <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/pollutant_species_matrix_clean.csv"
write_csv(pollutant_species_matrix, matrix_out)
cat("✅ Saved clean matrix (no Penilia):\n", matrix_out, "\n")

poll_matrix <- read_csv(matrix_out, show_col_types = FALSE) %>%
  column_to_rownames("Pollutants") %>%
  as.data.frame()

group_df <- tibble(Pollutant = rownames(poll_matrix)) %>%
  mutate(group = case_when(
    # Metals
    Pollutant %in% c("Aluminium","Antimony","Arsenic","Barium","Berillium","Bismuth","Boron","Cadmium",
                     "Caesium","Calcium","Cerium","Chromium","Cobalt","Copper","Fluoride","Gallium","Iron",
                     "Lanthanum","Lead","Lithium","Magnesium","Manganese","Mercury","Molybdenum","Nickel",
                     "Niobium","Platinum","Potassium","Rubidium","Selenium","Silicon","Silver","Sodium",
                     "Strontium","Thallium","Tin","Titanium","Tungsten","Uranium","Vanadium","Yttrium","Zinc") ~ "Metals",
    # Pesticides
    Pollutant %in% c("Pesticide_A_B","Pesticides_C_D","Pesticides_E_to_L",
                     "Pesticides_M_to_R","Pesticides_S_to_Z","Persistent_Organic_Pesticides") ~ "Pesticides",
    # Plastics 
    Pollutant %in% c("polypropylene","polyethylene","poly(hexadecyl) methacrylate",
                     "low-density polyethylene","high-density polyethylene",
                     "ethylene/ethyl acrylate copolymer","Microplastics") ~ "Plastics",
    # Toxic Organics
    Pollutant %in% c("Halocarbon","Cyanide","Surfactant","Flux","PAH","Phenyl",
                     "Volatile_Organic_Compounds") ~ "Toxic Organics",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(group)) %>%
  drop_na()

print(table(group_df$group))

poll_matrix_filt <- poll_matrix[match(group_df$Pollutant, rownames(poll_matrix)), , drop = FALSE]
group_vector     <- group_df$group

set.seed(123)
res_q7 <- multipatt(
  poll_matrix_filt,
  cluster = group_vector,
  func    = "IndVal.g",
  control = how(nperm = 9999)
)

summary_q7 <- summary(res_q7, indvalcomp = TRUE, alpha = 0.05)

txt_out <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7.txt"
sink(txt_out); print(summary_q7); sink()
cat("📝 Saved text summary ->", txt_out, "\n")

sig_tbl <- tibble::as_tibble(res_q7$sign, rownames = "Species") %>%
  dplyr::mutate(p.adj = p.adjust(p.value, method = "BH")) %>%
  dplyr::arrange(p.adj)

sig_tbl_sig <- sig_tbl %>% dplyr::filter(!is.na(p.adj), p.adj <= 0.05)

readr::write_csv(sig_tbl,     "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_BH_all.csv")
readr::write_csv(sig_tbl_sig, "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7_BH_sig.csv")


nrow(sig_tbl_sig)

all(sig_tbl_sig$p.value <= 0.05)












install.packages("writexl")  # run once
library(writexl)

q7 <- readr::read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7.csv",
                      show_col_types = FALSE)

write_xlsx(q7, "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7.xlsx")



















suppressPackageStartupMessages({
  library(tidyverse)
  library(stringr)
  library(ape)       # read.FASTA
  library(pegas)     # haplotype(), hap.div(), nuc.div()
  library(vegan)     # vegdist, adonis2, betadisper
  library(rstatix)   # kruskal_test, dunn_test
})

path_fasta <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Fasta aligned/aligned_branch.fas"
path_swpol <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/species_with_pollutants.csv"

# Outputs
out_hap_by_pollutant   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/haplotype_by_pollutant_matrix.csv"
out_hap_by_group       <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/haplotype_by_pollutantGroup_matrix.csv"
out_metrics_by_group   <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/genetic_metrics_by_pollutantGroup.csv"
out_metrics_by_pollut  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/genetic_metrics_by_pollutant.csv"
out_kw_txt             <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/GQ1_GQ2_KW_genetic_metrics.txt"
out_perma_txt          <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/GQ3_PERMANOVA_haplotypes_FIXED.txt"

cat("Reading FASTA…\n")
dna <- read.FASTA(path_fasta, type = "DNA")  # DNAbin list
stopifnot(length(dna) > 0)
cat("  Sequences:", length(dna), "\n")

cat("Reading species_with_pollutants.csv…\n")
meta <- read_csv(path_swpol, show_col_types = FALSE) %>%
  mutate(across(c(processid, sampleid, Pollutants), as.character))

fasta_df <- tibble(
  fasta_name = names(dna),
  processid  = str_extract(fasta_name, "^[^|]+")
)

seq_meta <- fasta_df %>%
  left_join(meta %>% select(processid, sampleid, species_name, Pollutants),
            by = "processid")

cat("Matched sequences to metadata:", sum(!is.na(seq_meta$species_name)), "of", nrow(seq_meta), "\n")

haps <- haplotype(dna)                 # unique hap sequences
idx  <- attr(haps, "index")            # list of seq indices per hap

hap_map <- purrr::imap_dfr(idx, ~ tibble(
  seq_index = .x,
  haplo_id  = paste0("H", .y)
)) %>%
  mutate(fasta_name = names(dna)[seq_index]) %>%
  select(fasta_name, haplo_id)

seq_meta <- seq_meta %>% left_join(hap_map, by = "fasta_name")

cat("Total haplotypes detected:", n_distinct(seq_meta$haplo_id), "\n")

seq_long_poll <- seq_meta %>%
  filter(!is.na(haplo_id), !is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*") %>%
  filter(Pollutants != "") %>%
  distinct(Pollutants, haplo_id)

hap_by_pollutant <- seq_long_poll %>%
  mutate(val = 1L) %>%
  pivot_wider(names_from = haplo_id, values_from = val, values_fill = 0) %>%
  arrange(Pollutants)

write_csv(hap_by_pollutant, out_hap_by_pollutant)
cat("✅ Saved haplotype × pollutant matrix ->", out_hap_by_pollutant, "\n")

pollutant_to_group <- function(p) {
  case_when(
    p %in% c("Aluminium","Antimony","Arsenic","Barium","Berillium","Bismuth","Boron","Cadmium",
             "Caesium","Calcium","Cerium","Chromium","Cobalt","Copper","Fluoride","Gallium","Iron",
             "Lanthanum","Lead","Lithium","Magnesium","Manganese","Mercury","Molybdenum","Nickel",
             "Niobium","Platinum","Potassium","Rubidium","Selenium","Silicon","Silver","Sodium",
             "Strontium","Thallium","Tin","Titanium","Tungsten","Uranium","Vanadium","Yttrium","Zinc") ~ "Metals",
    p %in% c("polypropylene","polyethylene","poly(hexadecyl) methacrylate",
             "low-density polyethylene","high-density polyethylene",
             "ethylene/ethyl acrylate copolymer","Microplastics") ~ "Plastics",
    p %in% c("Pesticide_A_B","Pesticides_C_D","Pesticides_E_to_L",
             "Pesticides_M_to_R","Pesticides_S_to_Z","Persistent_Organic_Pesticides") ~ "Pesticides",
    p %in% c("Halocarbon","Cyanide","Surfactant","Flux","PAH","Phenyl",
             "Volatile_Organic_Compounds") ~ "Toxic Organics",
    TRUE ~ NA_character_
  )
}

hap_by_group <- seq_long_poll %>%
  mutate(group = pollutant_to_group(Pollutants)) %>%
  filter(!is.na(group)) %>%
  distinct(group, haplo_id) %>%
  mutate(val = 1L) %>%
  pivot_wider(names_from = haplo_id, values_from = val, values_fill = 0) %>%
  arrange(group)

write_csv(hap_by_group, out_hap_by_group)
cat("✅ Saved haplotype × group matrix ->", out_hap_by_group, "\n")

# 5) Genetic metrics (h, Hd, π) per POLLUTANT and per GROUP
compute_metrics <- function(row_ids, dna) {
  row_ids <- unique(na.omit(row_ids))
  if (length(row_ids) == 0) return(tibble(h = 0L, Hd = NA_real_, pi = NA_real_))
  if (length(row_ids) == 1) return(tibble(h = 1L, Hd = NA_real_, pi = NA_real_))
  sub <- dna[row_ids]
  h_sub <- haplotype(sub)
  tibble(
    h  = nrow(h_sub),
    Hd = suppressWarnings(tryCatch(hap.div(h_sub), error = function(e) NA_real_)),
    pi = suppressWarnings(tryCatch(nuc.div(sub),   error = function(e) NA_real_))
  )
}

seq_to_poll <- seq_meta %>%
  filter(!is.na(haplo_id), !is.na(Pollutants)) %>%
  separate_rows(Pollutants, sep = ",\\s*") %>%
  filter(Pollutants != "") %>%
  mutate(row_id = match(fasta_name, names(dna))) %>%
  filter(!is.na(row_id)) %>%
  select(Pollutants, row_id)

seq_to_group <- seq_to_poll %>%
  mutate(group = pollutant_to_group(Pollutants)) %>%
  filter(!is.na(group)) %>%
  select(group, row_id)

gen_metrics_by_pollut <- seq_to_poll %>%
  group_by(Pollutants) %>%
  summarise(rows = list(row_id), .groups = "drop") %>%
  mutate(stats = purrr::map(rows, compute_metrics, dna = dna)) %>%
  unnest(stats)

write_csv(gen_metrics_by_pollut, out_metrics_by_pollut)
cat("✅ Saved genetic metrics by pollutant ->", out_metrics_by_pollut, "\n")

gen_metrics_by_group <- seq_to_group %>%
  group_by(group) %>%
  summarise(rows = list(row_id), .groups = "drop") %>%
  mutate(stats = purrr::map(rows, compute_metrics, dna = dna)) %>%
  unnest(stats)

write_csv(gen_metrics_by_group, out_metrics_by_group)
cat("✅ Saved genetic metrics by group ->", out_metrics_by_group, "\n")

# 6) GQ1–GQ2: Do h, Hd, π differ among groups? (KW + Dunn)
sink(out_kw_txt)
cat("=== Genetic KW tests (GQ1–GQ2) ===\n")

kw_h  <- kruskal_test(gen_metrics_by_group, h  ~ group); print(kw_h)
if (!is.na(kw_h$p) && kw_h$p < 0.05) {
  cat("\n-- Dunn post-hoc for h --\n")
  print(gen_metrics_by_group %>% dunn_test(h ~ group, p.adjust.method = "BH"))
}

gm_Hd <- gen_metrics_by_group %>% filter(!is.na(Hd))
if (nrow(gm_Hd) > 0) {
  kw_Hd <- kruskal_test(gm_Hd, Hd ~ group); print(kw_Hd)
  if (!is.na(kw_Hd$p) && kw_Hd$p < 0.05) {
    cat("\n-- Dunn post-hoc for Hd --\n")
    print(gm_Hd %>% dunn_test(Hd ~ group, p.adjust.method = "BH"))
  }
}

gm_pi <- gen_metrics_by_group %>% filter(!is.na(pi))
if (nrow(gm_pi) > 0) {
  kw_pi <- kruskal_test(gm_pi, pi ~ group); print(kw_pi)
  if (!is.na(kw_pi$p) && kw_pi$p < 0.05) {
    cat("\n-- Dunn post-hoc for pi --\n")
    print(gm_pi %>% dunn_test(pi ~ group, p.adjust.method = "BH"))
  }
}
sink(NULL)
cat("✅ Saved KW/Dunn outputs ->", out_kw_txt, "\n")

# 7) GQ3–GQ4: PERMANOVA on haplotype composition
comm <- hap_by_pollutant %>%
  column_to_rownames("Pollutants") %>%
  as.data.frame()

comm <- comm[, colSums(comm) > 0, drop = FALSE]
comm <- comm[rowSums(comm) > 0, , drop = FALSE]

meta_df <- tibble(Pollutant = rownames(comm)) %>%
  mutate(group = pollutant_to_group(Pollutant)) %>%
  filter(!is.na(group)) %>%
  group_by(group) %>%
  mutate(n_in_group = n()) %>%
  ungroup() %>%
  filter(n_in_group >= 2)                       # ensure replication

comm <- comm[meta_df$Pollutant, , drop = FALSE]
stopifnot(identical(rownames(comm), meta_df$Pollutant))

if (nrow(comm) >= 4 && n_distinct(meta_df$group) >= 2) {
  jacc <- vegdist(comm, method = "jaccard", binary = TRUE)
  set.seed(1)
  perma <- adonis2(jacc ~ group, data = meta_df, permutations = 9999)
  print(perma)
  capture.output(perma, file = out_perma_txt)
  cat("✅ Saved PERMANOVA ->", out_perma_txt, "\n")
  
  bd <- betadisper(jacc, meta_df$group)
  bd_perm <- permutest(bd, permutations = 9999)
  print(bd_perm)
} else {
  cat("⚠️ Not enough replicated groups for PERMANOVA (need ≥2 groups with ≥2 pollutants each).\n")
}



grp <- meta_df$group
pairs <- combn(unique(grp), 2, simplify = FALSE)

pw <- purrr::map_dfr(pairs, function(pp) {
  keep <- grp %in% pp
  j <- vegdist(comm[keep, , drop = FALSE], method = "jaccard", binary = TRUE)
  md <- tibble(group = grp[keep])
  set.seed(1)
  res <- adonis2(j ~ group, data = md, permutations = 9999)
  tibble(
    g1 = pp[1], g2 = pp[2],
    R2 = res$R2[1], F = res$F[1], p = res$`Pr(>F)`[1]
  )
})

pw <- pw %>% mutate(p_adj = p.adjust(p, method = "BH"))
print(pw)
write_csv(pw, "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/GQ3_pairwise_PERMANOVA.csv")






















#q1


richness_df %>%
  group_by(group) %>%
  summarise(median_richness = median(n_species))


#q2

shannon_df %>%
  group_by(group) %>%
  summarise(median_shannon = median(shannon))




var_expl <- round(100 * pcoa_res$eig[1:2] / sum(pcoa_res$eig), 1)
var_expl














#Table

install.packages(c("readxl","dplyr","tidyr","stringr","flextable","webshot2"))

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(flextable)
library(webshot2)

dat <- read_excel("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_q7.xlsx")

grp <- dat %>%
  select(Species, starts_with("s.")) %>%
  pivot_longer(-Species, names_to = "grp", values_to = "flag") %>%
  filter(flag == 1) %>%
  mutate(grp = str_remove(grp, "^s\\.")) %>%
  group_by(Species) %>%
  summarise(Group = paste(grp, collapse = " + "), .groups = "drop")

tbl <- dat %>%
  select(Species, stat, `p.value`) %>%
  rename(IndVal = stat, p_value = `p.value`) %>%
  left_join(grp, by = "Species") %>%
  select(Species, Group, IndVal, p_value) %>%
  arrange(desc(IndVal)) %>%
  mutate(
    IndVal  = sprintf("%.3f", IndVal),
    p_value = sprintf("%.4f", p_value)
  )

ft <- flextable(tbl)
ft <- align(ft, j = c("IndVal","p_value"), align = "right", part = "all")
ft <- autofit(ft)

save_as_image(ft,
              path = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/indicator_species_table.png")





df_long %>%
  count(Pollutants) %>%
  write_csv("sequence_counts_per_pollutant.csv")



df_long %>%
  mutate(group = pollutant_to_group(Pollutants)) %>%
  filter(!is.na(group)) %>%
  count(group, name = "n_sequences") %>%
  write_csv("sequence_counts_per_group.csv")







# --- α-diversity summary table (richness + Shannon) ---

library(dplyr)
library(flextable)
library(webshot2)

alpha_tbl <- richness_df %>%
  group_by(group) %>%
  summarise(
    n_pollutants   = n(),
    richness_min   = min(n_species, na.rm = TRUE),
    richness_med   = median(n_species, na.rm = TRUE),
    richness_max   = max(n_species, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    shannon_df %>%
      group_by(group) %>%
      summarise(
        shannon_min = min(shannon, na.rm = TRUE),
        shannon_med = median(shannon, na.rm = TRUE),
        shannon_max = max(shannon, na.rm = TRUE),
        .groups = "drop"
      ),
    by = "group"
  ) %>%
  arrange(group)

# save as CSV (good for Supplementary Table)
readr::write_csv(alpha_tbl,
                 "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/alpha_diversity_summary.csv")

# save a nice image for the main text
ft <- flextable(alpha_tbl)
ft <- autofit(ft)
save_as_image(ft,
              path = "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/alpha_diversity_summary.png")

cat("✅ Saved:",
    "\n • alpha_diversity_summary.csv",
    "\n • alpha_diversity_summary.png\n")


