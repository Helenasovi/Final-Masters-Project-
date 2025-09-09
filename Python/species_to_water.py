# -*- coding: utf-8 -*-
"""
Updated: May 26, 2025
Purpose: Count number of individuals per species and number of unique species per waterbody
"""
import geopandas as gpd
import pandas as pd
from shapely.geometry import Point
import os

# === Step 1: Load Species Data ===
species_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Data\excels\branch\Cleanbranchcsv.csv"
species_df = pd.read_csv(species_path)

lat_col = "lat"
lon_col = "lon"
species_col = "species_name"

species_gdf = gpd.GeoDataFrame(
    species_df,
    geometry=gpd.points_from_xy(species_df[lon_col], species_df[lat_col]),
    crs="EPSG:4326"
)

# === Step 2: Define folders with shapefiles ===
shapefile_folders = [
    r"C:\Users\lenas\Downloads\ne_10m_rivers_lake_centerlines",
    r"C:\Users\lenas\Downloads\ne_10m_lakes",
    r"C:\Users\lenas\Downloads\HydroLAKES_polys_v10_shp\HydroLAKES_polys_v10_shp",
    r"C:\Users\lenas\Downloads\8ark3lcpfw_GLWD_level1",
    r"C:\Users\lenas\Downloads\65sv5l285i_GLWD_level2"
]

def load_shapefile_from_folder(folder):
    for file in os.listdir(folder):
        if file.endswith(".shp"):
            shp_path = os.path.join(folder, file)
            try:
                gdf = gpd.read_file(shp_path)
                # Ensure CRS is EPSG:4326
                if gdf.crs is None:
                    gdf.set_crs("EPSG:4326", inplace=True)
                else:
                    gdf = gdf.to_crs("EPSG:4326")
                print(f"Loaded: {shp_path}")
                return gdf
            except Exception as e:
                print(f"Error loading {shp_path}: {e}")
    print(f"No shapefile found in: {folder}")
    return None

waterbodies = []
for folder in shapefile_folders:
    gdf = load_shapefile_from_folder(folder)
    if gdf is not None:
        waterbodies.append(gdf)

if len(waterbodies) == 0:
    raise ValueError("No valid waterbody files loaded. Please check file paths and formats.")

# === Step 3: Combine waterbodies and add unique ID ===
combined_waterbodies = pd.concat(waterbodies, ignore_index=True)
combined_waterbodies = combined_waterbodies.reset_index(drop=True)
combined_waterbodies['waterbody_id'] = combined_waterbodies.index.astype(str)

# Find possible name field (case insensitive)
name_field = None
for possible_name in ['name', 'NAME', 'Name']:
    if possible_name in combined_waterbodies.columns:
        name_field = possible_name
        break

cols_to_keep = ['waterbody_id']
if name_field:
    cols_to_keep.append(name_field)
cols_to_keep.append('geometry')

combined_waterbodies = combined_waterbodies[cols_to_keep]

# === Step 4: Spatial join species to waterbodies ===
joined = gpd.sjoin(species_gdf, combined_waterbodies, predicate='within', how='left')

# Add original species coordinates (lon, lat)
joined['lon'] = joined.geometry.x
joined['lat'] = joined.geometry.y

# Drop species points not within any waterbody polygon
joined = joined.dropna(subset=['waterbody_id'])

# === Step 5: Species counts per waterbody ===
species_counts = (
    joined.groupby(['waterbody_id', species_col])
    .size()
    .reset_index(name='individual_count')
)

# Unique species count per waterbody
unique_species_counts = (
    joined.groupby('waterbody_id')[species_col]
    .nunique()
    .reset_index(name='unique_species_count')
)

# Merge counts
final_result = pd.merge(species_counts, unique_species_counts, on='waterbody_id')

# Add waterbody names for convenience if available
if name_field:
    waterbody_names = combined_waterbodies[['waterbody_id', name_field]].drop_duplicates()
    final_result = final_result.merge(waterbody_names, on='waterbody_id', how='left')

# === Step 6: Save output CSV ===
output_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\species_per_waterbody_summary.csv"
final_result.to_csv(output_path, index=False)

print(f"\n✅ Summary saved to: {output_path}")
