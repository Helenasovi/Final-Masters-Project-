# -*- coding: utf-8 -*-
"""
Created on Mon May 19 2025
@author: lenas
"""

import os
import pandas as pd
import geopandas as gpd
from shapely.geometry import Point
import re

# File paths to use
csv_files = [
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\qgis\chloropyll.csv",
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\qgis\crop.csv",
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\qgis\50m.csv",
    r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\qgis\species.csv"
]

gdfs = []

def deduplicate_columns(columns):
    seen = {}
    new_cols = []
    for col in columns:
        base = col
        count = seen.get(base, 0)
        new_col = f"{base}_{count}" if count else base
        seen[base] = count + 1
        new_cols.append(new_col)
    return new_cols

def clean_column_name(name):
    name = re.sub(r'[^a-zA-Z0-9_]', '_', name)
    return name[:30]  # truncate to 30 chars

possible_lat_cols = ['lat', 'latitude', 'y', 'Latitude']
possible_lon_cols = ['lon', 'longitude', 'long', 'x', 'Longitude']

for filepath in csv_files:
    print(f"Loading {filepath} ...")
    df = pd.read_csv(filepath, low_memory=False)

    # Find coordinate columns
    lat_col = next((c for c in df.columns if c.lower() in possible_lat_cols), None)
    lon_col = next((c for c in df.columns if c.lower() in possible_lon_cols), None)

    if lat_col and lon_col:
        df = df.dropna(subset=[lat_col, lon_col])
        geometry = [Point(xy) for xy in zip(df[lon_col], df[lat_col])]
        gdf = gpd.GeoDataFrame(df, geometry=geometry, crs="EPSG:4326")
        gdf = gdf.drop(columns=[lat_col, lon_col])
    else:
        print(f"Skipping {filepath} — no coordinates found.")
        continue

    prefix = os.path.splitext(os.path.basename(filepath))[0].replace(' ', '_').lower()
    gdf.columns = [
        col if col == 'geometry' else clean_column_name(f"{prefix}_{col}")
        for col in gdf.columns
    ]
    gdf.columns = deduplicate_columns(gdf.columns)

    gdfs.append(gdf)

if gdfs:
    combined = gpd.GeoDataFrame(pd.concat(gdfs, ignore_index=True), crs="EPSG:4326")
    output_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\qgis\combined_output.gpkg"
    combined.to_file(output_path, driver="GPKG")
    print(f"✅ Combined data saved to:\n{output_path}")
else:
    print("❌ No valid data to combine.")
