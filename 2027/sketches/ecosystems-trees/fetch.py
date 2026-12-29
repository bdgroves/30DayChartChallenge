"""Tree sightings in and around Tuolumne County with coordinates, from GBIF (mostly iNaturalist). Runs on Actions."""
import csv
from pathlib import Path
import requests
OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
SP = ["Quercus douglasii", "Pinus sabiniana", "Quercus kelloggii", "Pinus ponderosa", "Calocedrus decurrens", "Pinus lambertiana",
      "Sequoiadendron giganteum", "Abies concolor", "Abies magnifica", "Pinus jeffreyi", "Pinus contorta", "Tsuga mertensiana", "Pinus albicaulis", "Juniperus grandis"]
A = "https://api.gbif.org/v1/"
with open(OUT / "trees.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(["species", "lat", "lon", "uncertainty_m", "year", "basis", "dataset", "elevation_m"])
    for s in SP:
        m = requests.get(A + "species/match", params={"name": s, "kingdom": "Plantae"}, timeout=60).json()
        off = n = 0
        while off < 9900:
            r = requests.get(A + "occurrence/search", timeout=120, params={"taxonKey": m["usageKey"], "hasCoordinate": "true",
                "hasGeospatialIssue": "false", "decimalLatitude": "37.63,38.44", "decimalLongitude": "-120.66,-119.19", "limit": 300, "offset": off}).json()
            for o in r["results"]:
                w.writerow([s, o["decimalLatitude"], o["decimalLongitude"], o.get("coordinateUncertaintyInMeters", ""), o.get("year", ""), o.get("basisOfRecord"), o.get("datasetName") or o.get("datasetKey"), o.get("elevation", "")]); n += 1
            off += 300
            if r["endOfRecords"]: break
        print(s, m.get("scientificName"), m.get("matchType"), n, "of", r["count"])
