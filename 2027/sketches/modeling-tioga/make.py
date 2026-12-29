"""Predicting Tioga Road's opening day from the April 1 snowpack, 1980-2025."""
import json, sys
from datetime import date, datetime, timedelta
from pathlib import Path
import numpy as np
from scipy import stats
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
doy = lambda s: datetime.strptime("2001 " + s, "%Y %b %d").timetuple().tm_yday
day = lambda v: (date(2001, 1, 1) + timedelta(days=int(round(v)) - 1)); nice = lambda v: f"{day(v):%B} {day(v).day}"
D = [(int(r[0]), int(r[-1].strip("%")), doy(r[2])) for r in json.load(open(H.parent / "circular-tioga/data/roads.json"))["DATA"] if r[0].isdigit() and int(r[0]) >= 1980]
Y, x, y = (np.array(c, float) for c in zip(*D)); n = len(x)
f = stats.linregress(x, y); res = y - f.intercept - f.slope * x; s = np.sqrt((res ** 2).sum() / (n - 2)); sx = ((x - x.mean()) ** 2).sum()
t = stats.t.ppf(.9, n - 2); pred = lambda q: f.intercept + f.slope * q; half = lambda q: t * s * np.sqrt(1 + 1 / n + (q - x.mean()) ** 2 / sx)
loo = np.array([abs(y[i] - np.polyval(np.polyfit(np.delete(x, i), np.delete(y, i), 1), x[i])) for i in range(n)])
inside = np.mean(np.abs(res) <= half(x))
print(f"n={n} slope {f.slope:.3f} d/%  r2 {f.rvalue**2:.2f} s {s:.1f}; leave-one-out median miss {np.median(loo):.1f} mean {loo.mean():.1f}; inside {inside:.0%}")
for q in (50, 100, 150, 200): print(q, nice(pred(q)), nice(pred(q) - half(q)), nice(pred(q) + half(q)))
fig, ax = dcc.figure("square", box=(.115, .15, .825, .61)); dcc.style_axes(ax, grid="both")
g = np.linspace(0, 255, 200)
ax.fill_between(g, pred(g) - half(g), pred(g) + half(g), color=dcc.LAKE, alpha=.16, lw=0); ax.plot(g, pred(g), color=dcc.LAKE, lw=2)
ax.scatter(x, y, s=34, color=dcc.INK, zorder=5, ec=dcc.PARCHMENT, lw=.8)
for yr, dx, dy, ha in ((2023, -6, 1, "right"), (2015, -1, 5, "left"), (1988, 6, -3.5, "left"), (2019, 6, 2, "left"), (1983, 5, -4, "left"), (1996, 6, -3, "left"), (2020, 0, 5, "center"), (2017, 6, -4.5, "left")):
    i = list(Y).index(yr); big = yr == 2023
    ax.text(x[i] + dx, y[i] + dy, f"{yr}" + (": July 22" if big else " (pandemic closure)" if yr == 2020 else ""), family=dcc.TEXT, size=10 if big else 8.5, color=dcc.LAVA if big else dcc.STONE, ha=ha, va="center")
i = list(Y).index(2023); ax.scatter(x[i], y[i], s=60, color=dcc.LAVA, zorder=6)
ax.text(8, doy("Jul 13"), f"Every extra 10 points of snow\nholds the road shut about\n{f.slope * 10:.0f} more days.", family=dcc.TITLE, weight=900, size=14, color=dcc.LAKE, va="center", linespacing=1.35)
ax.set_xlim(0, 255); ax.set_ylim(doy("Apr 15"), doy("Jul 31"))
tk = ["Apr 15", "May 1", "May 15", "Jun 1", "Jun 15", "Jul 1", "Jul 15"]; ax.set_yticks([doy(k) for k in tk], tk); ax.set_xticks(range(0, 251, 50), [f"{k}%" for k in range(0, 251, 50)])
for l in ax.get_xticklabels() + ax.get_yticklabels(): l.set_fontfamily(dcc.MONO)
ax.set_xlabel("April 1 snowpack, % of average, Tuolumne River drainage", size=9.5, labelpad=8)
frame(fig, "Modeling", "Tell me the snow, I'll guess the day",
      f"Tioga Road's opening day against the April 1 snowpack, 1980–2025. Snow alone explains about\n{f.rvalue**2:.0%} of the difference between years. A normal year points to {nice(pred(100))}.",
      "NATIONAL PARK SERVICE, YOSEMITE", f"Line: linear fit. Band: 80% prediction range. Tested on years it hadn't seen, the typical miss is {np.median(loo):.0f} days.")
save(fig, __file__, f"Scatter plot of 46 years of Tioga Road opening dates against April 1 snowpack, with a rising trend line. More snow means a later opening, about {f.slope * 10:.0f} days for each extra 10 percentage points. 2023 had 244 percent of average snow and opened July 22, the latest. At average snow the line gives {nice(pred(100))}.")
