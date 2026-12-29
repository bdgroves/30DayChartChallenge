"""Tioga Road opening and closing dates by year, from the National Park Service. Runs on GitHub Actions.
The table on https://www.nps.gov/yose/planyourvisit/seasonal.htm loads from this JSON file."""
import json
from pathlib import Path
import requests

OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
ID = "3100211F-F070-1219-7FB48285E8D08EFB"
r = requests.get(f"https://www.nps.gov/common/uploads/sortable_dataset/yose/{ID}/{ID}.json",
                 headers={"User-Agent": "Mozilla/5.0 30DayChartChallenge (github.com/bdgroves)"}, timeout=90)
r.raise_for_status()
d = json.loads(r.content.decode("utf-8-sig"))
(OUT / "roads.json").write_text(json.dumps(d, indent=1), encoding="utf-8")
print(len(d["DATA"]), d["DATA"][:3])
