"""Official place names in Tuolumne County, from the USGS Geographic Names Information System. Runs on Actions."""
import io, zipfile
from pathlib import Path
import pandas as pd
import requests
OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
r = requests.get("https://prd-tnm.s3.amazonaws.com/StagedProducts/GeographicNames/DomesticNames/DomesticNames_CA_Text.zip", timeout=(20, 300)); r.raise_for_status()
z = zipfile.ZipFile(io.BytesIO(r.content)); n = [k for k in z.namelist() if k.lower().endswith(".txt")][0]
d = pd.read_csv(z.open(n), sep="|", dtype=str, encoding="utf-8-sig"); print(list(d.columns))
d = d[d.county_name == "Tuolumne"][["feature_id", "feature_name", "feature_class", "prim_lat_dec", "prim_long_dec"]]
d.to_csv(OUT / "names.csv", index=False); print(len(d)); print(d.feature_class.value_counts())
