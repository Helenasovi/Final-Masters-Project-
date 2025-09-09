
import geopandas as gpd
import pandas as pd
import matplotlib.pyplot as plt
from shapely.geometry import Point
import os

# === STEP 1: Load species data ===
csv_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Data\excels\branch\Cleanbranchcsv.csv"
df = pd.read_csv(csv_path)

# Create GeoDataFrame from lat/lon
gdf_species = gpd.GeoDataFrame(
    df,
    geometry=gpd.points_from_xy(df['lon'], df['lat']),
    crs="EPSG:4326"
)

# === STEP 2: Load water body shapefiles ===
water_files = [
    r"C:\Users\lenas\Downloads\ne_10m_rivers_lake_centerlines\ne_10m_rivers_lake_centerlines.shp",
    r"C:\Users\lenas\Downloads\ne_10m_lakes\ne_10m_lakes.shp",
    r"C:\Users\lenas\Downloads\8ark3lcpfw_GLWD_level1\glwd_1.shp",
    r"C:\Users\lenas\Downloads\65sv5l285i_GLWD_level2\glwd_2.shp"
]

water_layers = [gpd.read_file(path) for path in water_files]

# Merge into single GeoDataFrame
water_bodies = pd.concat(water_layers, ignore_index=True)

# Ensure water bodies have a common CRS
water_bodies = water_bodies.to_crs("EPSG:4326")

# === STEP 3: Spatial join: assign species to water bodies ===
joined = gpd.sjoin(gdf_species, water_bodies, how='inner', predicate='intersects')

# === STEP 4: Count species per water body ===
species_per_water_body = joined.groupby('index_right')['species_name'].nunique()

# Add counts to water body GeoDataFrame
water_bodies['species_count'] = water_bodies.index.map(species_per_water_body).fillna(0)

# === STEP 5: Plot the map ===
fig, ax = plt.subplots(figsize=(20, 10))
base = water_bodies.plot(
    ax=ax,
    column='species_count',
    cmap='plasma',
    legend=True,
    edgecolor='black',
    linewidth=0.3,
    missing_kwds={'color': 'lightgrey'},
)
gdf_species.plot(ax=base, color='blue', markersize=2, alpha=0.5, label='Species Points')

plt.title("Species Richness in Global Water Bodies", fontsize=18)
plt.axis('off')
plt.legend()
plt.tight_layout()
plt.show()
