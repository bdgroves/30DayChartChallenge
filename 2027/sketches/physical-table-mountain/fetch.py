"""Terrain around Table Mountain, Tuolumne County: AWS Terrain Tiles, zoom 13 (about 15 m a pixel). Runs on Actions."""
import io, math
from pathlib import Path
import numpy as np
import requests
from PIL import Image

OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
W, E, S, N, Z = -120.68, -120.36, 37.84, 38.08, 13
def xy(lon, lat):
    n = 2 ** Z
    return int((lon + 180) / 360 * n), int((1 - math.asinh(math.tan(math.radians(lat))) / math.pi) / 2 * n)
(x0, y0), (x1, y1) = xy(W, N), xy(E, S)
rows = []
for y in range(y0, y1 + 1):
    row = []
    for x in range(x0, x1 + 1):
        r = requests.get(f"https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{Z}/{x}/{y}.png", timeout=90); r.raise_for_status()
        a = np.asarray(Image.open(io.BytesIO(r.content)).convert("RGB")).astype(float)
        row.append(a[..., 0] * 256 + a[..., 1] + a[..., 2] / 256 - 32768)
    rows.append(np.hstack(row))
e = np.vstack(rows); ny, nx = e.shape; n = 2 ** Z
lon = np.array([(x0 + (i + .5) / 256) / n * 360 - 180 for i in range(nx)])
lat = np.array([math.degrees(math.atan(math.sinh(math.pi * (1 - 2 * (y0 + (j + .5) / 256) / n)))) for j in range(ny)])
np.savez_compressed(OUT / "elevation.npz", elev=np.round(e).astype(np.int16), lon=lon, lat=lat)
print(e.shape, e.min(), e.max())
