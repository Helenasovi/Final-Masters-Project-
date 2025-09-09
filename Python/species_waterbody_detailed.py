# -*- coding: utf-8 -*-
"""
Created on Mon May 26 09:19:17 2025

@author: lenas
"""
import geopandas as gpd
import pandas as pd
import os

# Load species data
species_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Data\excels\branch\Cleanbranchcsv.csv"
print("Loading species data...")
try:
    species_df = pd.read_csv(species_path, usecols=["lat", "lon", "species_name"])
    print(f"Loaded {len(species_df)} species records")
except Exception as e:
    print(f"Error loading species data: {e}")
    exit()

# Convert to GeoDataFrame
print("Converting to GeoDataFrame...")
species_gdf = gpd.GeoDataFrame(
    species_df,
    geometry=gpd.points_from_xy(species_df["lon"], species_df["lat"]),
    crs="EPSG:4326"
)

# Waterbody shapefile folders
shapefile_folders = [
    r"C:\Users\lenas\Downloads\ne_10m_rivers_lake_centerlines",
    r"C:\Users\lenas\Downloads\ne_10m_lakes",
    r"C:\Users\lenas\Downloads\HydroLAKES_polys_v10_shp\HydroLAKES_polys_v10_shp",
    r"C:\Users\lenas\Downloads\8ark3lcpfw_GLWD_level1",
    r"C:\Users\lenas\Downloads\65sv5l285i_GLWD_level2"
]

# Additional CSV waterbody data
csv_waterbody_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\Freshwater data\gemstat\Data all together\combined_data.csv"

def load_csv_waterbody(csv_path):
    """Load waterbody data from CSV file"""
    print(f"Processing CSV: {csv_path}")
    
    if not os.path.exists(csv_path):
        print(f"  CSV file not found: {csv_path}")
        return None
    
    try:
        # Read CSV - adjust column names as needed based on your CSV structure
        df = pd.read_csv(csv_path)
        print(f"  Loaded CSV with {len(df)} records")
        
        # Check for required coordinate columns (adjust names as needed)
        lat_cols = [col for col in df.columns if col.lower() in ['lat', 'latitude', 'y', 'coord_y']]
        lon_cols = [col for col in df.columns if col.lower() in ['lon', 'longitude', 'lng', 'x', 'coord_x']]
        
        if not lat_cols or not lon_cols:
            print(f"  Error: Could not find coordinate columns in CSV")
            print(f"  Available columns: {list(df.columns)}")
            return None
        
        lat_col = lat_cols[0]
        lon_col = lon_cols[0]
        print(f"  Using coordinates: {lat_col}, {lon_col}")
        
        # Remove rows with missing coordinates
        df = df.dropna(subset=[lat_col, lon_col])
        print(f"  Records with valid coordinates: {len(df)}")
        
        if len(df) == 0:
            print("  No valid coordinate data found")
            return None
        
        # Create GeoDataFrame
        gdf = gpd.GeoDataFrame(
            df,
            geometry=gpd.points_from_xy(df[lon_col], df[lat_col]),
            crs="EPSG:4326"
        )
        
        # Add metadata
        gdf["source"] = "combined_data_csv"
        gdf["waterbody_id"] = gdf.index.astype(str) + "_combined_data"
        
        # Handle name column
        name_cols = [col for col in df.columns if col.lower() in ['name', 'site_name', 'station_name', 'location', 'water_body']]
        if name_cols:
            gdf["name"] = gdf[name_cols[0]].fillna("Unnamed")
        else:
            gdf["name"] = "Unnamed"
        
        # Keep essential columns
        keep_cols = ["geometry", "waterbody_id", "name", "source"]
        gdf = gdf[keep_cols]
        
        print(f"  Created {len(gdf)} waterbody points from CSV")
        return gdf
        
    except Exception as e:
        print(f"  Error loading CSV: {e}")
        return None

def load_shapefile(folder):
    print(f"Processing folder: {folder}")
    
    # Check if folder exists
    if not os.path.exists(folder):
        print(f"  Folder not found: {folder}")
        return None
    
    for file in os.listdir(folder):
        if file.endswith(".shp"):
            try:
                path = os.path.join(folder, file)
                print(f"  Loading: {file}")
                gdf = gpd.read_file(path)
                
                # Check if empty
                if len(gdf) == 0:
                    print(f"  Empty shapefile: {file}")
                    continue
                
                # Convert CRS
                gdf = gdf.to_crs("EPSG:4326")
                
                # Add metadata
                gdf["source"] = os.path.basename(folder)
                gdf["waterbody_id"] = gdf.index.astype(str) + "_" + os.path.basename(folder)
                
                # Handle name columns more robustly
                name_col = None
                for col in ["name", "NAME", "Name", "GEONAME", "LAKE_NAME"]:
                    if col in gdf.columns:
                        name_col = col
                        break
                
                if name_col:
                    gdf["name"] = gdf[name_col].fillna("Unnamed")
                else:
                    gdf["name"] = "Unnamed"
                
                # Keep essential columns and geometry
                keep_cols = ["geometry", "waterbody_id", "name", "source"]
                gdf = gdf[keep_cols]
                
                print(f"  Loaded {len(gdf)} features from {file}")
                return gdf
                
            except Exception as e:
                print(f"  Error loading {file}: {e}")
                continue
    
    print(f"  No valid shapefiles found in {folder}")
    return None

# Load all shapefiles
waterbodies = []
for folder in shapefile_folders:
    gdf = load_shapefile(folder)
    if gdf is not None and len(gdf) > 0:
        waterbodies.append(gdf)

# Load CSV waterbody data
csv_gdf = load_csv_waterbody(csv_waterbody_path)
if csv_gdf is not None and len(csv_gdf) > 0:
    waterbodies.append(csv_gdf)

if not waterbodies:
    raise ValueError("No waterbody shapefiles loaded successfully.")

print(f"\nSuccessfully loaded {len(waterbodies)} waterbody datasets")

# Combine waterbodies efficiently
print("Combining waterbody datasets...")
combined = pd.concat(waterbodies, ignore_index=True)
print(f"Total waterbody features: {len(combined)}")

# Remove any rows with invalid geometry
combined = combined[combined.geometry.is_valid]
print(f"Valid geometry features: {len(combined)}")

# Ensure we have essential columns
combined = combined[["geometry", "waterbody_id", "name"]]

# Spatial join with better error handling
print("Performing spatial join...")
try:
    joined = gpd.sjoin(species_gdf, combined, how="left", predicate="within")
    print(f"Spatial join completed. {len(joined)} records after join")
except Exception as e:
    print(f"Error in spatial join: {e}")
    # Try with intersects instead of within
    print("Trying with 'intersects' predicate...")
    joined = gpd.sjoin(species_gdf, combined, how="left", predicate="intersects")

# Drop species not in any waterbody
initial_count = len(joined)
joined = joined.dropna(subset=["waterbody_id"])
print(f"Species in waterbodies: {len(joined)} (dropped {initial_count - len(joined)} not in waterbodies)")

if len(joined) == 0:
    print("Warning: No species found within waterbodies. Check coordinate systems and data alignment.")
    exit()

# Count species per waterbody
print("Calculating species counts...")
species_counts = joined.groupby(["waterbody_id", "species_name"]).size().reset_index(name="individual_count")
unique_species_counts = joined.groupby("waterbody_id")["species_name"].nunique().reset_index(name="unique_species_count")

# Merge counts
final_result = pd.merge(species_counts, unique_species_counts, on="waterbody_id", how="left")

# Get waterbody names
waterbody_names = combined[["waterbody_id", "name"]].drop_duplicates()
final_result = final_result.merge(waterbody_names, on="waterbody_id", how="left")

# Reorder columns for better readability
final_result = final_result[["waterbody_id", "name", "species_name", "individual_count", "unique_species_count"]]

print(f"Final result: {len(final_result)} records")
print(f"Unique waterbodies: {final_result['waterbody_id'].nunique()}")
print(f"Unique species: {final_result['species_name'].nunique()}")

# Save
output_csv = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\species_per_waterbody_summary.csv"
try:
    final_result.to_csv(output_csv, index=False)
    print(f"\n✅ Summary saved to: {output_csv}")
    
    # Show sample of results
    print("\nSample results:")
    print(final_result.head(10))
    
except Exception as e:
    print(f"Error saving file: {e}")
    # Try alternative path
    alt_path = "species_per_waterbody_summary.csv"
    final_result.to_csv(alt_path, index=False)
    print(f"Saved to current directory: {alt_path}")