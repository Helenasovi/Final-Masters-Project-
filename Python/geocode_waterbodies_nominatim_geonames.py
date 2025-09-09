# -*- coding: utf-8 -*-
"""
Created on Thu Jun 19 05:40:57 2025

@author: lenas
"""

import pandas as pd
import time
import requests
from geopy.geocoders import Nominatim
from tqdm import tqdm

# === CONFIG ===
INPUT_FILE = r'C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\all_waterbodies_list.csv'
OUTPUT_FILE = r'C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\waterbodies_with_coords_fallback.csv'
GEONAMES_USER = 'Helenasovi'  # <-- REPLACE with your GeoNames username

# === Load CSV ===
df = pd.read_csv(INPUT_FILE, header=None, names=["Waterbody"])
df["Latitude"] = None
df["Longitude"] = None

# === Nominatim setup ===
nominatim = Nominatim(user_agent="geoapi")

# === GeoNames fallback ===
def geonames_lookup(name):
    url = f"http://api.geonames.org/searchJSON?q={name}&maxRows=1&username={GEONAMES_USER}"
    try:
        r = requests.get(url).json()
        if r.get("geonames"):
            g = r["geonames"][0]
            return float(g["lat"]), float(g["lng"])
    except:
        return None, None
    return None, None

# === Geocode Loop ===
for i, row in tqdm(df.iterrows(), total=len(df)):
    name = row["Waterbody"]
    if pd.notna(name):
        try:
            loc = nominatim.geocode(name)
            if loc:
                df.at[i, "Latitude"] = loc.latitude
                df.at[i, "Longitude"] = loc.longitude
            else:
                lat, lon = geonames_lookup(name)
                df.at[i, "Latitude"] = lat
                df.at[i, "Longitude"] = lon
        except Exception as e:
            print(f"Error on {name}: {e}")
        time.sleep(1)

# === Save output ===
df.to_csv(OUTPUT_FILE, index=False)
print(f"✅ Done! Saved to: {OUTPUT_FILE}")
