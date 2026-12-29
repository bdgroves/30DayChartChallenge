"""Tuolumne County ridgelines: the data. Runs on GitHub Actions (dcc-2027-fetch.yml).

- Elevation: Mapzen/AWS Terrain Tiles (terrarium PNGs, zoom 11, about 60 m per pixel here), public, no key.
  Mostly USGS 3DEP in the US. https://registry.opendata.aws/terrain-tiles/
- County outline: US Census cartographic boundary, 2023, 1:500k (cb_2023_us_county_500k), GEOID 06109.

Writes data/elevation.npz (meters, int16, with the lon/lat edges) and data/county.geojson.
"""
import io
import json
import math
import time
import zipfile
from pathlib import Path

import numpy as np
import requests
from PIL import Image

OUT = Path(__file__).resolve().parent / "data"
OUT.mkdir(exist_ok=True)
UA = {"User-Agent": "30DayChartChallenge/2027 (github.com/bdgroves/30DayChartChallenge)"}
W, E, S, N = -120.71, -119.15, 37.58, 38.49      # Tuolumne County plus a small margin
Z = 11


def get(url, tries=4):
    for i in range(tries):
        try:
            r = requests.get(url, headers=UA, timeout=120)
            if r.status_code == 200:
                return r
            print(f"  {r.status_code} {url}")
        except requests.RequestException as e:
            print(f"  {type(e).__name__} {url}")
        time.sleep(5 * (i + 1))
    raise SystemExit(f"could not fetch {url}")


def tile_xy(lon, lat, z):
    n = 2 ** z
    return (int((lon + 180) / 360 * n),
            int((1 - math.asinh(math.tan(math.radians(lat))) / math.pi) / 2 * n))


def tile_lon(x, z):
    return x / 2 ** z * 360 - 180


def tile_lat(y, z):
    return math.degrees(math.atan(math.sinh(math.pi * (1 - 2 * y / 2 ** z))))


# ── county outline ────────────────────────────────────────────────────────────
import shapefile  # pyshp

z = zipfile.ZipFile(io.BytesIO(get("https://www2.census.gov/geo/tiger/GENZ2023/shp/cb_2023_us_county_500k.zip").content))
base = [n[:-4] for n in z.namelist() if n.endswith(".shp")][0]
sf = shapefile.Reader(shp=io.BytesIO(z.read(base + ".shp")), dbf=io.BytesIO(z.read(base + ".dbf")),
                      shx=io.BytesIO(z.read(base + ".shx")))
fields = [f[0] for f in sf.fields[1:]]
for rec, shp in zip(sf.records(), sf.shapes()):
    r = dict(zip(fields, rec))
    if r["GEOID"] == "06109":
        geo = shp.__geo_interface__
        break
else:
    raise SystemExit("Tuolumne County (06109) not found")
(OUT / "county.geojson").write_text(json.dumps({
    "type": "Feature",
    "properties": {"name": "Tuolumne County", "geoid": "06109",
                   "source": "US Census cartographic boundary file, 2023, 1:500k"},
    "geometry": geo}), encoding="utf-8")
print("wrote county.geojson")

# ── elevation ─────────────────────────────────────────────────────────────────
x0, y0 = tile_xy(W, N, Z)
x1, y1 = tile_xy(E, S, Z)
rows = []
for ty in range(y0, y1 + 1):
    row = []
    for tx in range(x0, x1 + 1):
        png = get(f"https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{Z}/{tx}/{ty}.png").content
        a = np.asarray(Image.open(io.BytesIO(png)).convert("RGB")).astype(np.float64)
        row.append(a[..., 0] * 256 + a[..., 1] + a[..., 2] / 256 - 32768)
    rows.append(np.hstack(row))
elev = np.vstack(rows)
print(f"{(x1 - x0 + 1) * (y1 - y0 + 1)} tiles, grid {elev.shape}, {elev.min():.0f} to {elev.max():.0f} m")

# pixel edges in lon/lat (Web Mercator rows are evenly spaced in y, not in latitude)
n_y, n_x = elev.shape
lons = np.array([tile_lon(x0 + i / 256, Z) for i in range(n_x + 1)])
lats = np.array([tile_lat(y0 + j / 256, Z) for j in range(n_y + 1)])
np.savez_compressed(OUT / "elevation.npz", elev=np.round(elev).astype(np.int16), lon_edges=lons, lat_edges=lats,
                    zoom=Z, source="AWS Terrain Tiles (terrarium), zoom 11")
print("wrote elevation.npz")
