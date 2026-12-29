"""Tuolumne County population, 1850-2020: more than a century below its Gold Rush count."""
import csv, sys
from pathlib import Path
import numpy as np
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
rows = list(csv.DictReader(open(H / "data/population.csv")))
y = np.array([int(r["year"]) for r in rows]); p = np.array([int(r["population"]) for r in rows])
peak = p[y == 1860][0]
fig, ax = dcc.figure("square", box=(0.09, 0.14, 0.85, 0.62))
yy = np.arange(1850, 2021); pp = np.interp(yy, y, p)
ax.fill_between(yy, 0, pp, color=dcc.GOLD, alpha=.28, lw=0)
low = (yy >= 1860) & (pp <= peak)
ax.fill_between(yy, pp, peak, where=low, color=dcc.LAVA, alpha=.16, lw=0)
ax.plot([1860, 1962.5], [peak, peak], color=dcc.LAVA, lw=1.2, ls=(0, (4, 3)))
ax.plot(y, p, color=dcc.INK, lw=2.2); ax.plot(y, p, "o", color=dcc.INK, ms=4)
def lab(x, yv, s, **k): ax.text(x, yv, s, **{**dict(family=dcc.TEXT, size=9.5, color=dcc.INK, linespacing=1.45), **k})
lab(1852, peak + 3600, "1860: 16,229\nThe Gold Rush high", ha="left", va="bottom")
lab(1914, peak + 700, "A hundred years below the 1860 count", color=dcc.LAVA, ha="center", va="bottom", style="italic")
lab(1890, 4700, "1890: 6,082", ha="center", va="top")
lab(1901, 13500, "1900: a second gold rush", ha="left", va="center", size=8.5)
lab(1969, 24000, "1970: 22,169\nPast it at last", ha="right", va="bottom")
lab(2018, 57800, "2020: 55,620", ha="right", va="bottom")
ax.set_xlim(1846, 2024); ax.set_ylim(0, 63000)
ax.set_yticks(range(0, 60001, 10000), ["0"] + [f"{k},000" for k in range(10, 61, 10)])
ax.set_xticks(range(1860, 2021, 20))
for t in ax.get_xticklabels() + ax.get_yticklabels(): t.set_fontfamily(dcc.MONO)
frame(fig, "Historical", "The county that emptied out",
      "The Gold Rush filled Tuolumne County fast, and then the people left. In 1960, a full\ncentury later, it still had fewer residents than it did in 1860.",
      "US CENSUS COUNTS, 1850–2020, VIA WIKIPEDIA", "One dot per census; the lines between are straight interpolation.")
save(fig, __file__, "Line chart of Tuolumne County's population. It nearly doubles from 8,351 in 1850 to 16,229 in 1860, falls to 6,082 by 1890, jumps to 11,166 in 1900, and stays below the 1860 count through 1960. It then climbs steeply from 22,169 in 1970 to 55,620 in 2020.")
