library(sf)
library(rnaturalearth)
library(readODS)
library(dplyr)
library(tidyr)
library(ggplot2)

file_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/branch/Cleanbranch.ods"
zooplankton_data <- read_ods(file_path)

target_species <- "Daphnia magna"

species_data <- zooplankton_data %>%
  filter(grepl(target_species, species_name, ignore.case = TRUE)) %>%
  filter(!is.na(lat) & !is.na(lon))

cat("Total points for", target_species, ":", nrow(species_data), "\n")

species_points <- st_as_sf(species_data, coords = c("lon", "lat"), crs = 4326)

land <- ne_countries(scale = "medium", returnclass = "sf")

points_on_land <- st_intersection(species_points, st_union(land))

output_path <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/branch/daphnia_magna_on_land.ods"
write_ods(as.data.frame(st_drop_geometry(points_on_land)), output_path)




ggplot() +
  geom_sf(data = land, fill = "lightgrey", color = "darkgrey") +
  geom_sf(data = species_points, color = "red", size = 0.5, alpha = 0.5) +
  geom_sf(data = points_on_land, color = "blue", size = 0.5) +
  labs(title = paste(target_species, "Distribution"),
       subtitle = "All points (red) vs Points on land (blue)") +
  theme_minimal()

ggsave("C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/branch/daphnia_magna_map.png",
       width = 10, height = 6, dpi = 300)

cat("Total number of valid points:", nrow(species_points), "\n")
cat("Number of points on land:", nrow(points_on_land), "\n")
cat("Percentage on land:", round(nrow(points_on_land)/nrow(species_points)*100, 1), "%\n")
