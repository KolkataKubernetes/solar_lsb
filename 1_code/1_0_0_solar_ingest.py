import geopandas as gpd
import pandas as pd
import numpy as np
import shapely as shp
from shapely.ops import unary_union  # <- use ops
# import matplotlib.pyplot as plt  # not needed unless plotting

# -----------------------------
# CONFIG / LOAD
# -----------------------------
solar_path = '/mnt/aae/users/imajumdar/farmlandpreservation_data/0_inputs/uspvdbSHP/uspvdb_v3_0_20250430.shp'
SB_path    = '/mnt/aae/users/imajumdar/farmlandpreservation_data/0_inputs/SB/SB.shp'

solar = gpd.read_file(solar_path)
SB    = gpd.read_file(SB_path)

# Pick a projected CRS for WI (area/length sensible)
WI_EPSG = 3071  # Wisconsin Transverse Mercator

SB = SB.to_crs(epsg=WI_EPSG)
solar_wi = solar.query("p_state == 'WI'").to_crs(epsg=WI_EPSG)

# Ensure p_area and p_year are numeric
solar_wi['p_area'] = pd.to_numeric(solar_wi['p_area'], errors='coerce')
solar_wi['p_year'] = pd.to_numeric(solar_wi['p_year'], errors='coerce')

# PLSS Sections (FileGDB) — many Linux GDAL builds need a layer name.
plss_path = '/mnt/aae/users/imajumdar/farmlandpreservation_data/0_inputs/0_3_PLS_Sections.gdb'
# If this errors, list layers with: gpd.io.file.fiona.listlayers(plss_path) and set layer='YourLayer'
plss = gpd.read_file(plss_path)  # add layer='PLSS_Sections' if needed

# Helper: build a merged boundary geometry for a given subset of solar polygons
def build_merged_boundary(geom_iter):
    bnds = []
    for g in geom_iter:
        if (g is None) or g.is_empty:
            continue
        bnds.append(g.boundary)   # includes outer + holes; fine for boundary distance
    if not bnds:
        return None
    return unary_union(bnds)      # <- from shapely.ops

# -----------------------------
# Calculate distance from each PLSS section centroid to nearest solar boundary, by year
# -----------------------------
CRS_DIST = "EPSG:5070"  # NAD83 / Conus Albers (meters)
plss = plss.to_crs(CRS_DIST)
solar_wi = solar_wi.to_crs(CRS_DIST)

plss['centroid'] = plss.geometry.centroid

# Inclusive range of integer years (drop NaNs)
years_min = int(solar_wi['p_year'].dropna().min())
years_max = int(solar_wi['p_year'].dropna().max())
years = list(range(years_min, years_max + 1))  # inclusive

for y in years:
    sub = solar_wi.loc[solar_wi['p_year'] <= y]

    colname = f"solar_{y}"
    if sub.empty:
        plss[colname] = np.nan
        continue

    merged_bnd = build_merged_boundary(sub.geometry)
    if (merged_bnd is None) or merged_bnd.is_empty:
        plss[colname] = np.nan
        continue

    # distance to nearest boundary among ALL installed-by-y sites
    plss[colname] = plss['centroid'].apply(lambda p: p.distance(merged_bnd))

# Create PLSS concat for transaction merge


plss['concat'] = (
    plss['SEC'].astype(str) + "." +
    plss['TWP'].astype(str) + "N" + "." +
    plss['RNG'].astype(str) +
    plss['DIR_ALPHA']
)


# Save (drop geometry columns for CSV)
plss_save = plss.drop(columns=['geometry', 'centroid']).copy()
out_path = '/mnt/aae/users/imajumdar/solar/plss.csv'
plss_save.to_csv(out_path, index=False)
print(f"Wrote: {out_path}")
