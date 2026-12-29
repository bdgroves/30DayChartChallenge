"""Who manages the land in Tuolumne County: BLM's national surface management layer. Runs on Actions."""
import json
from pathlib import Path
import requests
OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
BASES = ["https://gis.blm.gov/arcgis/rest/services/lands/BLM_Natl_SMA_LimitedScale/MapServer",
         "https://gis.blm.gov/arcgis/rest/services/lands/BLM_Natl_SMA_Cached_without_PriUnk/MapServer",
         "https://gis.blm.gov/caarcgis/rest/services/lands/BLM_CA_LandStatus_SurfaceManagementAgency/FeatureServer"]
for b in BASES:
    try:
        info = requests.get(b, params={"f": "json"}, timeout=90).json(); print(b, [(l["id"], l["name"]) for l in info.get("layers", [])])
        for l in info.get("layers", []):
            if l.get("subLayerIds"): continue
            feats, off = [], 0
            while True:
                r = requests.get(f"{b}/{l['id']}/query", timeout=240, params={"where": "1=1", "geometry": "-120.66,37.63,-119.19,38.44", "geometryType": "esriGeometryEnvelope",
                    "inSR": 4326, "outSR": 4326, "outFields": "*", "maxAllowableOffset": .0003, "geometryPrecision": 5, "resultOffset": off, "resultRecordCount": 200, "f": "geojson"}).json()
                if not r.get("features"): print("  ", l["name"], str(r)[:200]); break
                feats += r["features"]; off += len(r["features"])
                if len(r["features"]) < 200: break
            if feats:
                from shapely import make_valid
                from shapely.geometry import mapping, shape
                from shapely.ops import unary_union
                co = make_valid(shape(json.loads((OUT.parents[1] / "tuolumne-ridgelines/data/county.geojson").read_text())["geometry"]))
                by = {}
                for f in feats:
                    g = make_valid(shape(f["geometry"])).intersection(co)
                    if g.area: by.setdefault(f["properties"]["ADMIN_AGENCY_CODE"], []).append(g)
                (OUT / "land.geojson").write_text(json.dumps({"type": "FeatureCollection", "source": f"{b}/{l['id']}, clipped to the county", "features": [
                    {"type": "Feature", "properties": {"agency": k}, "geometry": mapping(unary_union(v))} for k, v in by.items()]}))
                print("saved", l["name"], len(feats), feats[0]["properties"]); raise SystemExit
    except (requests.RequestException, ValueError, KeyError) as e:
        print(b, type(e).__name__, str(e)[:200])
raise SystemExit("no land layer worked")
