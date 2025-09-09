# -*- coding: utf-8 -*-
"""
Created on Mon May 26 13:43:08 2025

@author: lenas
"""

import geopandas as gpd
import pandas as pd
import os

# Define pollutant data CSV files
pollutant_csv_paths = [
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\chlorophyll\chdataaaa.csv",
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\Global_Data_Set_(vs)_Public_view_refresh_new\Global_Data_Set_XvsX_0.csv",
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\urn_uuid_1b99dab9_d2e6_4e68_a49e_e36d0b2fbfa9\data\TREAM_siteLevel.csv"
]

# Waterbody shapefile folders
shapefile_folders = [
    r"C:\Users\lenas\Downloads\ne_10m_rivers_lake_centerlines",
    r"C:\Users\lenas\Downloads\ne_10m_lakes",
    r"C:\Users\lenas\Downloads\HydroLAKES_polys_v10_shp\HydroLAKES_polys_v10_shp",
    r"C:\Users\lenas\Downloads\8ark3lcpfw_GLWD_level1",
    r"C:\Users\lenas\Downloads\65sv5l285i_GLWD_level2"
]

def load_pollutant_data(csv_path):
    print(f"\nLoading pollutant data: {csv_path}")
    try:
        df = pd.read_csv(csv_path)
        lat_cols = [c for c in df.columns if c.lower() in ['lat', 'latitude', 'y', 'coord_y']]
        lon_cols = [c for c in df.columns if c.lower() in ['lon', 'longitude', 'lng', 'x', 'coord_x']]
        pollutant_cols = [c for c in df.columns if any(p in c.lower() for p in ['pollutant', 'parameter', 'substance', 'chlorophyll', 'contaminant'])]

        if not lat_cols or not lon_cols:
            print("  Skipping: No coordinate columns found.")
            return None
        lat, lon = lat_cols[0], lon_cols[0]

        df = df.dropna(subset=[lat, lon])
        if df.empty:
            print("  Skipping: No valid coordinates.")
            return None

        gdf = gpd.GeoDataFrame(
            df,
            geometry=gpd.points_from_xy(df[lon], df[lat]),
            crs="EPSG:4326"
        )
        gdf["source"] = os.path.basename(csv_path)
        gdf["pollutant"] = df[pollutant_cols[0]] if pollutant_cols else "Unknown"

        print(f"  Loaded {len(gdf)} records")
        return gdf[["geometry", "pollutant", "source"]]
    except Exception as e:
        print(f"  Error: {e}")
        return None

def load_shapefile(folder):
    print(f"\nProcessing shapefile folder: {folder}")
    if not os.path.exists(folder):
        print(f"  Folder not found: {folder}")
        return None

    for file in os.listdir(folder):
        if file.endswith(".shp"):
            try:
                path = os.path.join(folder, file)
                gdf = gpd.read_file(path).to_crs("EPSG:4326")

                name_col = next((col for col in gdf.columns if col.lower() in ["name", "lake_name", "geoname"]), None)
                gdf["name"] = gdf[name_col].fillna("Unnamed") if name_col else "Unnamed"

                gdf["waterbody_id"] = gdf.index.astype(str) + "_" + os.path.basename(folder)
                gdf["source"] = os.path.basename(folder)

                return gdf[["geometry", "waterbody_id", "name", "source"]]
            except Exception as e:
                print(f"  Error loading {file}: {e}")
    return None

# Load pollutant datasets
pollutant_gdfs = []
for path in pollutant_csv_paths:
    gdf = load_pollutant_data(path)
    if gdf is not None:
        pollutant_gdfs.append(gdf)

if not pollutant_gdfs:
    raise ValueError("No pollutant data loaded.")

pollutant_data = pd.concat(pollutant_gdfs, ignore_index=True)
print(f"\nTotal pollutant records: {len(pollutant_data)}")

# Load waterbody shapefiles
waterbodies = []
for folder in shapefile_folders:
    gdf = load_shapefile(folder)
    if gdf is not None:
        waterbodies.append(gdf)

if not waterbodies:
    raise ValueError("No waterbody data loaded.")

combined_waterbodies = pd.concat(waterbodies, ignore_index=True)
combined_waterbodies = combined_waterbodies[combined_waterbodies.geometry.is_valid]

print(f"\nTotal waterbodies: {len(combined_waterbodies)}")

# Spatial join
print("\nPerforming spatial join...")
try:
    joined = gpd.sjoin(pollutant_data, combined_waterbodies, how="left", predicate="within")
except Exception as e:
    print(f"  Error: {e}, trying 'intersects'...")
    joined = gpd.sjoin(pollutant_data, combined_waterbodies, how="left", predicate="intersects")

# Drop unmatched
matched = joined.dropna(subset=["waterbody_id"])
print(f"\nMatched pollutant records to waterbodies: {len(matched)}")

# Summarize pollutants per waterbody
pollutant_counts = matched.groupby(["waterbody_id", "pollutant"]).size().reset_index(name="count")
unique_pollutants = matched.groupby("waterbody_id")["pollutant"].nunique().reset_index(name="unique_pollutants")

# Merge and format
summary = pd.merge(pollutant_counts, unique_pollutants, on="waterbody_id")
summary = pd.merge(summary, combined_waterbodies[["waterbody_id", "name"]].drop_duplicates(), on="waterbody_id", how="left")
summary = summary[["waterbody_id", "name", "pollutant", "count", "unique_pollutants"]]

# Save
output_csv = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\pollutants_per_waterbody_summary.csv"
try:
    summary.to_csv(output_csv, index=False)
    print(f"\n✅ Pollutant summary saved to: {output_csv}")
    print(summary.head(10))
except Exception as e:
    print(f"Error saving summary: {e}")
