"""Tuolumne River flow above Hetch Hetchy (USGS 11274790): daily means for every year, and 15-minute readings
for the snowmelt season. Runs on Actions."""
import json
from pathlib import Path
import pandas as pd
import requests
OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
S = "https://waterservices.usgs.gov/nwis/"; SITE = "11274790"
def get(kind, **k):
    r = requests.get(S + kind, timeout=(20, 180), params={"format": "json", "sites": SITE, "parameterCd": "00060", **k}); r.raise_for_status()
    ts = r.json()["value"]["timeSeries"]
    if not ts: return None, pd.DataFrame()
    v = pd.DataFrame([x for b in ts[0]["values"] for x in b["value"]]); return ts[0]["sourceInfo"], v
i, d = get("dv", statCd="00003", startDT="2006-01-01", endDT="2026-12-28")
print(i["siteName"], i["geoLocation"]); print(len(d), d.iloc[0].tolist(), d.iloc[-1].tolist())
d[["dateTime", "value", "qualifiers"]].to_csv(OUT / "daily.csv", index=False)
for y in range(2017, 2027):
    try:
        _, v = get("iv", startDT=f"{y}-05-01T00:00-07:00", endDT=f"{y}-07-31T23:45-07:00")
        print(y, len(v))
        if len(v): v[["dateTime", "value"]].to_csv(OUT / f"iv_{y}.csv", index=False)
    except requests.RequestException as e: print(y, e)
