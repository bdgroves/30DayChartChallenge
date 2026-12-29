"""Mines and prospects in Tuolumne County, from the USGS Mineral Resources Data System. Runs on Actions."""
import io, zipfile
from pathlib import Path
import pandas as pd
import requests
OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
r = requests.get("https://mrdata.usgs.gov/mrds/mrds-csv.zip", timeout=600); r.raise_for_status()
z = zipfile.ZipFile(io.BytesIO(r.content)); print(z.namelist())
d = pd.read_csv(z.open([n for n in z.namelist() if n.endswith(".csv")][0]), low_memory=False)
d = d[(d.state == "California") & d.latitude.between(37.6, 38.45) & d.longitude.between(-120.7, -119.15)]
keep = [c for c in ["dep_id", "site_name", "latitude", "longitude", "county", "commod1", "commod2", "commod3", "oper_type", "dep_type", "prod_size", "dev_stat", "yr_fst_prd", "yr_lst_prd", "disc_yr"] if c in d]
d[keep].to_csv(OUT / "mines.csv", index=False)
print(len(d)); print(d.county.value_counts().head()); print(d.dev_stat.value_counts())
