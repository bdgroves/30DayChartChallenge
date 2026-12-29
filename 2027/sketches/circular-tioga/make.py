"""Tioga Road's open season, 1980-2025, one ring per year."""
import json, sys
from datetime import datetime
from pathlib import Path
import numpy as np, matplotlib as mpl
from matplotlib.colors import LinearSegmentedColormap, Normalize
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
doy = lambda s: datetime.strptime("2001 " + s, "%Y %b %d").timetuple().tm_yday
rows = []
for r in json.load(open(H / "data/roads.json"))["DATA"]:
    if r[0].isdigit() and int(r[0]) >= 1980:
        rows.append((int(r[0]), doy(r[2]), doy(r[3]), int(r[-1].strip("%"))))
rows.sort(); assert len(rows) == 46
days = {y: b - a for y, a, b, s in rows if y != 2010}
med = np.median(list(days.values())); print("median open days", med, "shortest", min(days.items(), key=lambda t: t[1]), "longest", max(days.items(), key=lambda t: t[1]))
print("corr", np.corrcoef([r[1] for r in rows], [r[3] for r in rows])[0, 1])
fig = dcc.plt.figure(figsize=dcc.SIZES["square"], facecolor=dcc.NIGHT); fig._dmc_dark = True
ax = fig.add_axes((0.10, 0.105, 0.70, 0.70), projection="polar"); ax.set_facecolor(dcc.NIGHT)
ax.set_theta_zero_location("N"); ax.set_theta_direction(-1); ax.axis("off")
cm = LinearSegmentedColormap.from_list("snow", ["#e0662f", "#e9b04c", "#f3e7c4", "#8fc3dc", "#3b8fc4"]); nm = Normalize(0, 200)
th = lambda d: (d - 1) / 365 * 2 * np.pi
R0 = 20
for y, a, b, s in rows:
    r = R0 + y - 1980
    ax.plot(np.linspace(0, 2 * np.pi, 361), [r] * 361, color="#2a3038", lw=.6)
    end = b if y != 2010 else doy("Nov 1")
    t = np.linspace(th(a), th(end), 200)
    ax.plot(t, [r] * 200, color=cm(nm(s)), lw=3.0, solid_capstyle="butt")
    if y == 2010:
        ax.plot(np.linspace(th(end), th(doy("Nov 18")), 20), [r] * 20, color=cm(nm(s)), lw=1, ls=":")
top = R0 + 45
ax.set_ylim(0, top + 7)
for m in range(12):
    d = datetime(2001, m + 1, 1).timetuple().tm_yday
    ax.plot([th(d)] * 2, [R0 - 1, top + 1.5], color=dcc.NIGHT, lw=.9, zorder=5)
    mid = th(d + 15); deg = np.degrees(mid)
    ax.text(mid, top + 4.5, datetime(2001, m + 1, 1).strftime("%b").upper(), family=dcc.MONO, size=8.5, color=dcc.MIST, ha="center", va="center", rotation=(-deg if deg < 90 or deg > 270 else 180 - deg))
ax.text(0, 0, f"{med:.0f}", family=dcc.TITLE, weight=900, size=34, color=dcc.WHITE, ha="center", va="center")
fig.text(0.45, 0.418, "days open in a\ntypical year", family=dcc.TEXT, size=8.5, color=dcc.MIST, ha="center", va="top", linespacing=1.5)
def call(y, xy, s, d):
    r = R0 + y - 1980
    ax.annotate(s, xy=(th(d), r), xytext=xy, textcoords="figure fraction", family=dcc.TEXT, size=8.8, color=dcc.WHITE, linespacing=1.5, va="center",
                arrowprops=dict(arrowstyle="-", color=dcc.WHITE, lw=.8, shrinkB=0), zorder=20)
g = {y: (a, b, s) for y, a, b, s in rows}
call(2015, (0.80, 0.315), "2015: 7% of normal\nsnow. Open May 4", g[2015][0])
call(2023, (0.05, 0.135), "2023: 244% of normal\nsnow. Open July 22", g[2023][0])
fig.text(0.60, 0.60, "ROAD CLOSED", family=dcc.MONO, size=9, color=dcc.MIST, ha="center", bbox=dict(fc=dcc.NIGHT, ec="none", pad=3))
fig.text(0.80, 0.70, "Inner ring: 1980\nOuter ring: 2025", family=dcc.TEXT, style="italic", size=8.5, color=dcc.MIST, linespacing=1.6)
cax = fig.add_axes((0.79, 0.125, 0.15, 0.012)); cb = mpl.colorbar.ColorbarBase(cax, cmap=cm, norm=nm, orientation="horizontal", ticks=[0, 100, 200])
cb.outline.set_visible(False); cax.tick_params(length=0, colors=dcc.MIST, labelsize=7); cax.set_xticklabels(["0%", "100%", "200%+"], family=dcc.MONO)
cax.set_title("April 1 snow, % of average", family=dcc.TEXT, size=7.5, color=dcc.MIST, pad=5)
frame(fig, "Circular", "The road that waits for the snow",
      "Tioga Road climbs to the highest highway pass in California. Each ring is a year; the\ncolored part is when you could drive it. Deep snow (blue) means a late start.",
      "NATIONAL PARK SERVICE, YOSEMITE", "The NPS table's 2010 closing date looks like a mix-up, so that ring fades out and isn't in the 174.")
save(fig, __file__, f"Circular chart with 46 rings, one for each year from 1980 to 2025, showing when Tioga Road was open. The road is typically open about {med:.0f} days, from late May to mid November. Years with deep snow open latest: July 22 in 2023, with 244 percent of average snow, against May 4 in 2015, with 7 percent.")
