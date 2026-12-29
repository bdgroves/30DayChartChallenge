"""Mines and prospects in Tuolumne County, from the USGS Mineral Resources Data System. Runs on Actions."""
import io, time, zipfile
from pathlib import Path
import pandas as pd
import requests
OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
def grab(url, **k):
    for i in range(2):
        try:
            r = requests.get(url, timeout=(20, 90), headers={"User-Agent": "Mozilla/5.0 30DayChartChallenge (github.com/bdgroves)"}, **k)
            print(r.status_code, len(r.content), r.url[:140])
            if r.ok and len(r.content) > 5000: return r.content
        except requests.RequestException as e: print(type(e).__name__, url[:100])
        time.sleep(15 * (i + 1))
c = grab("https://mrdata.usgs.gov/mrds/mrds-csv.zip")
if c is None:                                         # the map service has the names, places and commodity codes
    c = grab("https://mrdata.usgs.gov/services/mrds", params={"service": "WFS", "version": "1.0.0", "request": "GetFeature", "typeName": "mrds", "bbox": "-120.7,37.6,-119.15,38.45"})
    if c is None: raise SystemExit("USGS is not answering")
    (OUT / "mines.gml").write_bytes(c); print(c[:1500].decode("utf-8", "replace")); raise SystemExit(0)
z = zipfile.ZipFile(io.BytesIO(c)); print(z.namelist())
d = pd.read_csv(z.open([n for n in z.namelist() if n.endswith(".csv")][0]), low_memory=False)
d = d[(d.state == "California") & d.latitude.between(37.6, 38.45) & d.longitude.between(-120.7, -119.15)]
keep = [c for c in ["dep_id", "site_name", "latitude", "longitude", "county", "commod1", "commod2", "commod3", "oper_type", "dep_type", "prod_size", "dev_stat", "yr_fst_prd", "yr_lst_prd", "disc_yr"] if c in d]
d[keep].to_csv(OUT / "mines.csv", index=False)
print(len(d)); print(d.county.value_counts().head()); print(d.dev_stat.value_counts())
