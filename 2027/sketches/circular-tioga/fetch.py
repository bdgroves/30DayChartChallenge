"""Tioga Road opening and closing dates by year, from the National Park Service. Runs on GitHub Actions."""
import io
from pathlib import Path
import pandas as pd
import requests

OUT = Path(__file__).resolve().parent / "data"; OUT.mkdir(exist_ok=True)
URL = "https://www.nps.gov/yose/planyourvisit/tiogaopen.htm"
r = requests.get(URL, headers={"User-Agent": "Mozilla/5.0 30DayChartChallenge (github.com/bdgroves)"}, timeout=90)
r.raise_for_status()
tables = pd.read_html(io.StringIO(r.text))
for i, t in enumerate(tables):
    t.to_csv(OUT / f"table{i}.csv", index=False)
    print(i, t.shape, list(t.columns))
import bs4
(OUT / "page.txt").write_text(bs4.BeautifulSoup(r.text, "html.parser").get_text("\n", strip=True), encoding="utf-8")
