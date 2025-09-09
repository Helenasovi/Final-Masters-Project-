library(tidyverse)
library(sf)

path_species      <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv"
path_gemstat      <- "C:/Users/lenas/Downloads/GFQA_v2/GEMStat_station_metadata.csv"
path_polluted101  <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv"
path_today        <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv"
path_fallback     <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv"

species_clean <- read_csv(path_species, show_col_types = FALSE) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(species_name)) %>%
  distinct(lat, lon, .keep_all = TRUE) %>%  # avoid duplicates
  select(species_name, lat, lon, processid, sampleid, recordID)

species_sf <- species_clean %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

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
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

species_proj <- st_transform(species_sf, 3857)
waterbodies_proj <- st_transform(waterbodies_sf, 3857)

voronoi_geom <- st_union(species_proj) %>%
  st_voronoi(envelope = st_as_sfc(st_bbox(species_proj))) %>%
  st_collection_extract("POLYGON")

vor_polygons <- st_sf(
  geometry = voronoi_geom,
  species_name = species_proj$species_name,
  processid = species_proj$processid,
  sampleid = species_proj$sampleid,
  recordID = species_proj$recordID
)

assigned <- st_join(waterbodies_proj, vor_polygons, join = st_within)

assigned_final <- assigned %>%
  filter(!is.na(species_name)) %>%
  mutate(
    lon = st_coordinates(.)[, 1],
    lat = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry() %>%
  select(species_name, processid, sampleid, recordID, Waterbody, lat, lon)

write_csv(assigned_final, "species_to_waterbodies_by_voronoi_global.csv")
cat("✅ Saved: species_to_waterbodies_by_voronoi_global.csv\n")

ggplot() +
  geom_sf(data = vor_polygons, fill = NA, color = "gray50") +
  geom_sf(data = species_proj, color = "red", size = 1) +
  geom_sf(data = waterbodies_proj, color = "blue", size = 0.7) +
  labs(
    title = "🌍 Global Voronoi Diagram of Species Points",
    subtitle = "Red = species points | Blue = waterbodies | Gray = Voronoi polygons"
  ) +
  theme_minimal()
















world_bbox <- st_as_sfc(st_bbox(st_buffer(species_proj, 1e6)))  # Slight buffer

vor_polygons_clipped <- st_intersection(vor_polygons, world_bbox)





species_plot     <- st_transform(species_proj, crs = 4326)
waterbodies_plot <- st_transform(waterbodies_proj, crs = 4326)
voronoi_plot     <- st_transform(vor_polygons_clipped, crs = 4326)

ggplot() +
  geom_sf(data = voronoi_plot, fill = NA, color = "gray60") +
  geom_sf(data = species_plot, color = "red", size = 1) +
  geom_sf(data = waterbodies_plot, color = "blue", size = 0.7) +
  labs(
    title = "🌍 Clean Global Voronoi Diagram (Clipped)",
    subtitle = "Red = species | Blue = waterbodies | Gray = Voronoi cells (clipped to world)"
  ) +
  theme_minimal()







species_mol <- st_transform(species_sf, crs = "ESRI:54009")
waterbodies_mol <- st_transform(waterbodies_sf, crs = "ESRI:54009")
vor_polygons_mol <- st_transform(vor_polygons_clipped, crs = "ESRI:54009")

library(ggplot2)

ggplot() +
  geom_sf(data = vor_polygons_mol, fill = NA, color = "gray50", size = 0.3) +
  geom_sf(data = waterbodies_mol, shape = 21, color = "blue", fill = "lightblue", size = 2) +
  geom_sf(data = species_mol, color = "red", size = 2) +
  labs(
    title = "Global Voronoi Diagram of Species",
    subtitle = "Using Mollweide Projection for Better Visualization",
    caption = "Red = Species Points; Blue = Waterbodies; Gray = Voronoi Polygons"
  ) +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "aliceblue"),
    panel.grid.major = element_line(color = "white")
  )


species_proj <- st_transform(species_sf, st_crs(vor_polygons_clipped))

species_in_polygons <- st_join(species_proj, vor_polygons_clipped, join = st_within, left = FALSE)




species_counts_per_polygon <- species_in_polygons %>%
  st_drop_geometry() %>%
  group_by(processid.y) %>%  # or use recordID.y to uniquely ID the polygon
  summarise(
    polygon_species_count = n_distinct(species_name.x),
    creator_species = first(species_name.y),
    all_species = paste(sort(unique(species_name.x)), collapse = "; ")
  )



species_counts_per_polygon <- species_counts_per_polygon %>%
  mutate(
    classification = if_else(polygon_species_count == 1, "Single species", "Multiple species")
  )




write_csv(species_counts_per_polygon, "voronoi_species_overlap_summary.csv")






species_check <- st_transform(species_sf, st_crs(vor_polygons_clipped))

species_with_voronoi <- st_join(species_check, vor_polygons_clipped, join = st_within, left = TRUE)

missing_species <- species_with_voronoi %>%
  filter(is.na(species_name.y)) %>%
  transmute(
    species_name = species_name.x,
    processid    = processid.x,
    sampleid     = sampleid.x,
    recordID     = recordID.x
  ) %>%
  st_drop_geometry()

cat("🔎 Missing species points (not in any Voronoi polygon):", nrow(missing_species), "\n")




library(readr)

species_df <- read_csv(
  "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv",
  show_col_types = FALSE
)

total_species_samples <- species_df %>%
  filter(!is.na(species_name)) %>%
  nrow()

cat("🔢 Total number of species samples:", total_species_samples, "\n")











species_all <- read_csv(path_species, show_col_types = FALSE) %>%
  filter(!is.na(species_name), !is.na(lat), !is.na(lon))

unique_locations <- species_all %>%
  distinct(lat, lon, .keep_all = TRUE)

species_unique_sf <- unique_locations %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(3857)



voronoi_geom <- st_union(species_unique_sf) %>%
  st_voronoi(envelope = st_as_sfc(st_bbox(species_unique_sf))) %>%
  st_collection_extract("POLYGON")

vor_polygons <- st_sf(
  geometry = voronoi_geom,
  species_name = species_unique_sf$species_name,
  processid = species_unique_sf$processid,
  sampleid = species_unique_sf$sampleid,
  recordID = species_unique_sf$recordID
)










species_all_sf <- species_all %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(3857)

species_with_polygons <- st_join(species_all_sf, vor_polygons, join = st_within, left = TRUE)

cat("✅ Species samples assigned to polygons:", nrow(species_with_polygons %>% filter(!is.na(species_name.y))), "of", nrow(species_all_sf), "\n")





species_assigned_final <- species_with_polygons %>%
  transmute(
    species_name = species_name.x,
    processid    = processid.x,
    sampleid     = sampleid.x,
    recordID     = recordID.x,
    voronoi_species = species_name.y
  ) %>%
  st_drop_geometry()

write_csv(species_assigned_final, "all_species_assigned_to_voronoi.csv")
cat("✅ Saved: all_species_assigned_to_voronoi.csv\n")

cat("📦 Total Voronoi polygons:", nrow(vor_polygons_clipped), "\n")

creator_species_table <- vor_polygons_clipped %>%
  st_drop_geometry() %>%
  count(species_name, name = "n_polygons")

print(creator_species_table)


species_counts_per_polygon <- species_with_polygons %>%
  filter(!is.na(species_name.y)) %>%
  st_drop_geometry() %>%
  group_by(processid.y) %>%
  summarise(
    creator_species        = first(species_name.y),
    polygon_species_count  = n_distinct(species_name.x),
    all_species            = paste(sort(unique(species_name.x)), collapse = "; "),
    n_total_samples        = n(),
    .groups = "drop"
  )
waterbodies_proj <- st_transform(waterbodies_sf, 3857)
waterbodies_with_voronoi <- st_join(waterbodies_proj, vor_polygons_clipped, join = st_within)


waterbodies_per_polygon <- waterbodies_with_voronoi %>%
  st_drop_geometry() %>%
  group_by(processid) %>%
  summarise(
    n_waterbodies = n(),
    waterbody_names = paste(unique(Waterbody), collapse = "; ")
  )
combined_summary <- species_counts_per_polygon %>%
  left_join(waterbodies_per_polygon, by = c("processid.y" = "processid")) %>%
  arrange(desc(polygon_species_count))

write_csv(combined_summary, "voronoi_combined_species_waterbodies.csv")
cat("✅ Saved: voronoi_combined_species_waterbodies.csv\n")












library(tidyverse)
library(sf)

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

group_list <- st_is_within_distance(species_sf, species_sf, dist = 500)

group_id <- rep(NA_integer_, length(group_list))
current_group <- 1

for (i in seq_along(group_list)) {
  if (is.na(group_id[i])) {
    group_id[group_list[[i]]] <- current_group
    current_group <- current_group + 1
  }
}

species_sf$group_id <- group_id

grouped_points <- species_sf %>%
  group_by(group_id) %>%
  summarise(
    species_name = first(species_name),
    processid = first(processid),
    sampleid = first(sampleid),
    recordID = first(recordID),
    geometry = st_centroid(st_union(geometry)),
    .groups = "drop"
  )

voronoi_geom <- st_union(grouped_points) %>%
  st_voronoi(envelope = st_as_sfc(st_bbox(grouped_points))) %>%
  st_collection_extract("POLYGON")

vor_polygons <- st_sf(
  geometry = voronoi_geom,
  species_name = grouped_points$species_name,
  processid = grouped_points$processid,
  sampleid = grouped_points$sampleid,
  recordID = grouped_points$recordID,
  group_id = grouped_points$group_id
)

world_bbox <- st_as_sfc(st_bbox(st_buffer(grouped_points, 1e6)))
vor_polygons_clipped <- st_intersection(vor_polygons, world_bbox)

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

species_with_polygons <- st_join(species_sf, vor_polygons_clipped, join = st_within, left = TRUE)

waterbodies_with_voronoi <- st_join(waterbodies_sf, vor_polygons_clipped, join = st_within, left = TRUE)

species_counts_per_polygon <- species_with_polygons %>%
  filter(!is.na(species_name.y)) %>%
  st_drop_geometry() %>%
  group_by(processid.y) %>%
  summarise(
    creator_species        = first(species_name.y),
    polygon_species_count  = n_distinct(species_name.x),
    all_species            = paste(sort(unique(species_name.x)), collapse = "; "),
    n_total_samples        = n(),
    .groups = "drop"
  )

waterbodies_per_polygon <- waterbodies_with_voronoi %>%
  filter(!is.na(processid)) %>%
  st_drop_geometry() %>%
  group_by(processid) %>%
  summarise(
    n_waterbodies = n(),
    waterbody_names = paste(unique(Waterbody), collapse = "; "),
    .groups = "drop"
  )

combined_summary <- species_counts_per_polygon %>%
  left_join(waterbodies_per_polygon, by = c("processid.y" = "processid")) %>%
  arrange(desc(polygon_species_count))

write_csv(combined_summary, "voronoi_combined_species_waterbodies_500m.csv")
cat("✅ Saved: voronoi_combined_species_waterbodies_500m.csv\n")





total_species_samples <- nrow(species_sf)
cat("🔢 Total species samples:", total_species_samples, "\n")
total_polygons <- nrow(vor_polygons_clipped)
cat("🧩 Total Voronoi polygons:", total_polygons, "\n")

species_poly <- st_join(
  species_sf,
  vor_polygons_clipped,
  join = st_within,
  left = FALSE
)

species_counts <- species_poly %>%
  st_drop_geometry() %>%
  group_by(processid.y) %>%
  summarise(
    n_species = n_distinct(species_name.x),  # use .x because species came from the left of the join
    .groups = "drop"
  )


multi_species_polygons <- species_counts %>%
  filter(n_species > 1)

cat("🔎 Polygons with >1 species:", nrow(multi_species_polygons), "\n")




polygons_without_water <- vor_polygons_clipped %>%
  filter(!processid %in% waterbodies_with_voronoi$processid) %>%
  pull(processid)

species_without_water <- species_with_polygons %>%
  filter(processid.y %in% polygons_without_water)

n_species <- species_without_water %>%
  st_drop_geometry() %>%
  distinct(species_name.x) %>%
  nrow()

n_samples <- nrow(species_without_water)

cat("🚫 Species *samples* without any waterbody in their polygon:", n_samples, "\n")
cat("🚫 Unique *species* in polygons without waterbodies:", n_species, "\n")









library(ggplot2)
library(dplyr)
library(readr)
library(maps)

species_clean <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Excels/branch/Cleanbranchcsv.csv") %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  select(species_name, lat, lon)

gemstat_clean <- read_csv2("C:/Users/lenas/Downloads/GFQA_v2/GEMStat_station_metadata.csv") %>%
  rename(lat = Latitude, lon = Longitude) %>%
  filter(!is.na(lat), !is.na(lon),
         between(lat, -90, 90),
         between(lon, -180, 180))

polluted_clean <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Waterbodies_with_Pollutants_and_Coords.csv") %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  select(Waterbody, lat, lon)

today_clean <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/geocoded_today.csv") %>%
  rename(site = Waterbody, lat = Latitude, lon = Longitude) %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  select(site, lat, lon)

fallback_clean <- read_csv("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/waterbodies_with_coords_fallback.csv") %>%
  rename(site = Waterbody, lat = Latitude, lon = Longitude) %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  select(site, lat, lon)

world_map <- map_data("world")

ggplot() +
  geom_polygon(data = world_map, aes(x = long, y = lat, group = group),
               fill = "gray90", color = "gray70") +
  
  geom_point(data = species_clean, aes(x = lon, y = lat),
             color = "blue", size = 1, alpha = 0.3) +
  
  geom_point(data = gemstat_clean, aes(x = lon, y = lat),
             color = "red", size = 2, alpha = 0.6) +
  
  geom_point(data = polluted_clean, aes(x = lon, y = lat),
             shape = 4, color = "purple", size = 2, stroke = 1.1, alpha = 0.8) +
  
  geom_point(data = today_clean, aes(x = lon, y = lat),
             color = "gold", size = 1.8, alpha = 0.7) +
  
  geom_point(data = fallback_clean, aes(x = lon, y = lat),
             color = "orange", size = 1.8, alpha = 0.7) +
  
  coord_fixed(1.3) +
  theme_minimal() +
  labs(
    title = "🌍 Global Map: Species (🔵), Pollution Sources (🔴🟣🟡🟠)",
    subtitle = "Overlapping datasets of species and pollution-related waterbodies",
    x = "Longitude", y = "Latitude"
  )




library(ggplot2)
library(maps)
library(sf)

world_map <- map_data("world")

species_unmatched_coords <- st_coordinates(species_unmatched)
species_unmatched_df <- species_unmatched %>%
  mutate(x = species_unmatched_coords[, 1],
         y = species_unmatched_coords[, 2]) %>%
  st_drop_geometry()

water_unmatched_coords <- st_coordinates(water_unmatched)
water_unmatched_df <- water_unmatched %>%
  mutate(x = water_unmatched_coords[, 1],
         y = water_unmatched_coords[, 2]) %>%
  st_drop_geometry()

ggplot() +
  geom_polygon(data = world_map, aes(x = long, y = lat, group = group),
               fill = "gray95", color = "gray70") +
  geom_point(data = species_unmatched_df, aes(x = x, y = y),
             color = "orange", alpha = 0.6, size = 1.5) +
  coord_fixed(1.3) +
  theme_minimal() +
  labs(title = "🟡 Species NOT assigned to any Voronoi polygon",
       x = "Longitude", y = "Latitude")

ggplot() +
  geom_polygon(data = world_map, aes(x = long, y = lat, group = group),
               fill = "gray95", color = "gray70") +
  geom_point(data = water_unmatched_df, aes(x = x, y = y),
             color = "purple", alpha = 0.6, size = 2) +
  coord_fixed(1.3) +
  theme_minimal() +
  labs(title = "🟣 Waterbodies NOT assigned to any Voronoi polygon",
       x = "Longitude", y = "Latitude")



















library(ggplot2)

voronoi_map_data <- vor_polygons_clipped %>%
  left_join(species_counts, by = c("processid" = "processid.y")) %>%
  mutate(
    species_category = case_when(
      is.na(n_species)         ~ "No data",
      n_species == 1           ~ "1 species",
      n_species > 1            ~ ">1 species"
    )
  )

ggplot() +
  geom_sf(data = voronoi_map_data, aes(fill = species_category), color = "gray30", size = 0.2) +
  scale_fill_manual(
    values = c("No data" = "lightgray", "1 species" = "skyblue", ">1 species" = "tomato"),
    name = "Species per Polygon"
  ) +
  labs(
    title = "Species Richness in 500m-Clustered Voronoi Polygons",
    subtitle = "Polygons colored by number of species inside",
    caption = "Red = polygons with more than one species"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    panel.background = element_rect(fill = "aliceblue")
  )




















species_plot     <- st_transform(species_sf, crs = 3857)
waterbodies_plot <- st_transform(waterbodies_sf, crs = 3857)
voronoi_plot     <- st_transform(vor_polygons_clipped, crs = 3857)

ggplot() +
  geom_sf(data = voronoi_plot, fill = NA, color = "gray60", size = 0.3) +
  geom_sf(data = waterbodies_plot, color = "blue", size = 1, shape = 21, fill = "lightblue") +
  geom_sf(data = species_plot, color = "red", size = 1.5) +
  labs(
    title = "🌍 Flat Map: Species and Waterbodies with 500m Clustered Voronoi",
    subtitle = "Red = Species Samples | Blue = Waterbodies | Gray = Voronoi Cells",
    caption = "Projection: EPSG:3857 (Web Mercator)"
  ) +
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "aliceblue"),
    panel.grid.major = element_line(color = "white"),
    plot.title = element_text(face = "bold", size = 14)
  )
















species_poly <- st_join(
  st_transform(species_sf, st_crs(vor_polygons_clipped)),
  vor_polygons_clipped,
  join = st_within,
  left = FALSE
) %>% st_drop_geometry()

species_poly_summary <- species_poly %>%
  group_by(processid.y, species_name.x) %>%
  summarise(
    species_count = n(),
    .groups = "drop"
  )

polygon_species_counts <- species_poly_summary %>%
  group_by(processid.y) %>%
  summarise(
    total_species_types = n(),  # how many different species types
    species_counts = paste0(species_name.x, " (", species_count, ")", collapse = "; "),
    total_samples = sum(species_count),
    .groups = "drop"
  )

multi_species_polygons <- polygon_species_counts %>%
  filter(total_species_types > 1)

cat("🌍 Total Voronoi polygons:", nrow(vor_polygons_clipped), "\n")
cat("🔎 Polygons with more than 1 species type:", nrow(multi_species_polygons), "\n\n")

print(multi_species_polygons %>% head(5))

# write_csv(polygon_species_counts, "voronoi_species_counts_per_polygon.csv")
cat("✅ Prepared species counts per polygon (in-memory)\n")







total_samples <- nrow(species_all)
cat("🔢 Total species samples:", total_samples, "\n")

total_polygons <- nrow(vor_polygons_clipped)
cat("🧩 Total Voronoi polygons:", total_polygons, "\n")

species_with_polygons <- st_join(
  st_transform(species_sf, st_crs(vor_polygons_clipped)),
  vor_polygons_clipped,
  join = st_within,
  left = FALSE
)

species_per_polygon <- species_with_polygons %>%
  st_drop_geometry() %>%
  group_by(processid.y) %>%
  summarise(
    n_species = n_distinct(species_name.x),
    species_list = paste(sort(unique(species_name.x)), collapse = "; "),
    .groups = "drop"
  )

multi_species_polygons <- species_per_polygon %>%
  filter(n_species > 1)

cat("🔎 Polygons with more than 1 species:", nrow(multi_species_polygons), "\n")




library(sf)
library(dplyr)
library(ggplot2)

fresh_raw <- st_read("path_to/SeaVoX_freshwater.shp")
fresh_3857 <- st_transform(fresh_raw, st_crs(vor_polygons))

vor_fresh <- st_intersection(vor_polygons, fresh_3857)

wb_fresh <- waterbodies_proj[st_intersects(waterbodies_proj, fresh_3857, sparse = FALSE), ]

ggplot() +
  geom_sf(data = vor_fresh, fill = NA, color = "gray70", size = 0.2) +
  geom_sf(data = species_proj, color = "red", size = 1) +
  geom_sf(data = wb_fresh, color = "blue", size = 0.7) +
  labs(
    title = "Global Voronoi (500 m) – Freshwater Only",
    subtitle = "Red = species | Blue = waterbodies | Gray = Voronoi (clipped)"
  ) +
  theme_minimal()


