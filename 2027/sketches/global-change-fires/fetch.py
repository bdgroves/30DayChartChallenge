"""Fire perimeters touching Tuolumne County, from CAL FIRE's historic perimeter layer. Runs on GitHub Actions."""
import json
from pathlib import Path
import requests

OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
URL = "https://services1.arcgis.com/jUJYIo9tSA7EHvfZ/arcgis/rest/services/California_Historic_Fire_Perimeters/FeatureServer/0"
info = requests.get(URL, params={"f": "json"}, timeout=90).json()
print(info.get("name"), [f["name"] for f in info["fields"]])
print("last edit", info.get("editingInfo"))
feats, off = [], 0
while True:
    r = requests.get(URL + "/query", timeout=180, params={
        "where": "1=1", "geometry": "-120.66,37.63,-119.19,38.44", "geometryType": "esriGeometryEnvelope",
        "inSR": 4326, "outSR": 4326, "spatialRel": "esriSpatialRelIntersects", "outFields": "*",
        "orderByFields": info["objectIdField"], "maxAllowableOffset": 0.0003, "geometryPrecision": 5,
        "resultOffset": off, "resultRecordCount": 500, "f": "geojson"})
    r.raise_for_status()
    d = r.json()
    if "features" not in d:
        raise SystemExit(d)
    feats += d["features"]; off += len(d["features"])
    if len(d["features"]) < 500:
        break
print(len(feats), "perimeters")
(OUT / "fires.geojson").write_text(json.dumps({"type": "FeatureCollection", "source": URL, "features": feats}))
