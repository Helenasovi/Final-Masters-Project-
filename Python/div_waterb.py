# -*- coding: utf-8 -*-
"""
Created on Sun May 25 19:31:29 2025

@author: lenas
"""

import pandas as pd

# Load merged CSV file
input_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\species_waterbody_sequences.csv"
data = pd.read_csv(input_path)

# Show available column names
print("Available columns:", data.columns.tolist())

# Try to detect the correct waterbody column
possible_names = ['waterbody', 'waterbody_name', 'name', 'NAME', 'WaterBody', 'lake_name']
waterbody_col = None

for name in possible_names:
    if name in data.columns:
        waterbody_col = name
        break

if not waterbody_col:
    raise ValueError("Could not find a suitable waterbody column in the dataset.")

print(f"✅ Using '{waterbody_col}' as the waterbody column.")

# Calculate COI sequence diversity per waterbody
diversity = (
    data.dropna(subset=["sequence"])
    .groupby(waterbody_col)["sequence"]
    .nunique()
    .reset_index()
    .rename(columns={"sequence": "unique_sequences"})
    .sort_values(by="unique_sequences", ascending=False)
)

# Save results
output_path = r"C:\Users\lenas\OneDrive - Anglia Ruskin University\Documents\Desktop\TFM\sequence_diversity_per_waterbody.csv"
diversity.to_csv(output_path, index=False)

print(f"✅ Diversity saved to:\n{output_path}")
