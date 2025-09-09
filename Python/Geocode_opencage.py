# -*- coding: utf-8 -*-
"""
Created on Wed Jun 18 16:11:13 2025

@author: lenas
"""
import pandas as pd
from opencage.geocoder import OpenCageGeocode
import time
from tqdm import tqdm

# === CONFIGURATION ===
API_KEY = 'c5424c284fc54e758699f92c719c97c5'  # Replace this
csv_path = r'C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\all_waterbodies_list.csv'
output_path = r'C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\geocoded_today.csv'

CHUNK_SIZE = 2500    # Number of waterbodies to process today
SKIP = 0             # Set this to 2500 on day 2, 5000 on day 3, etc.

# === LOAD CSV and slice for today ===
df = pd.read_csv(csv_path, header=None, names=["Waterbody"])
df = df.iloc[SKIP:SKIP + CHUNK_SIZE].copy()
df["Latitude"] = None
df["Longitude"] = None

# === GEOCODE ===
geocoder = OpenCageGeocode(API_KEY)

for i, row in tqdm(df.iterrows(), total=df.shape[0]):
    name = row["Waterbody"]
    if pd.notna(name):
        try:
            results = geocoder.geocode(name)
            if results and len(results):
                df.at[i, "Latitude"] = results[0]['geometry']['lat']
                df.at[i, "Longitude"] = results[0]['geometry']['lng']
        except Exception as e:
            print(f"Error for {name}: {e}")
        time.sleep(1)  # 1 request/sec

# === SAVE OUTPUT ===
df.to_csv(output_path, index=False)
print(f"✅ Today's geocoded results saved to: {output_path}")
