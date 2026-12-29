"""The Tuolumne River's daily snowmelt pulse above Hetch Hetchy (USGS 11274790)."""
import sys
from pathlib import Path
import numpy as np, pandas as pd
import matplotlib.dates as md
from scipy.signal import find_peaks
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
def iv(y):
    v = pd.read_csv(H / f"data/iv_{y}.csv"); v = v[v.value >= 0]
    return pd.Series(v.value.values, index=pd.to_datetime(v.dateTime, utc=True).dt.tz_convert("America/Los_Angeles")).sort_index()
DV = pd.read_csv(H / "data/daily.csv"); DV = DV[DV.value >= 0]; full = DV.groupby(DV.dateTime.str[:4]).size(); full = {int(k) for k, v in full.items() if v >= 360}   # years without a gap
best = None                                             # the steadiest 14 days: big daily swings, little drift
for f in sorted((H / "data").glob("iv_*.csv")):
    if int(f.stem[3:]) not in full: continue
    s = iv(int(f.stem[3:])); dd = s.groupby(s.index.date).agg(["max", "min", "mean", "count"])
    for i in range(len(dd) - 14):
        w = dd.iloc[i:i + 14]
        if (w["count"] < 95).any() or (w.index[-1] - w.index[0]).days != 13: continue
        a = (w["max"] - w["min"]); sc = a.min() / (w["mean"].std() + 60)
        if best is None or sc > best[0]: best = (sc, int(f.stem[3:]), w.index[0], w.index[-1])
_, Y, d0, d1 = best; s = iv(Y); s = s[(s.index.date >= d0) & (s.index.date <= d1)]
raw = s; s = s.rolling(9, center=True, min_periods=1).mean()          # two-hour average, for the wiggle in the gauge
pk = find_peaks(s.rolling(9, center=True, min_periods=1).mean().values, distance=70, prominence=100)[0]
hr = np.array([(s.index[k].hour + s.index[k].minute / 60 + 12) % 24 - 12 for k in pk]); mid = np.median(hr)
sw = [s[s.index.date == d].max() - s[s.index.date == d].min() for d in sorted(set(s.index.date))]
print(Y, d0, d1, "peaks", len(pk), "median hour", mid, hr.round(1), "typical swing", np.median(sw))
fig, ax = dcc.figure("square", dark=True, box=(.10, .41, .855, .345)); X = s.index.tz_localize(None)
for d in pd.date_range(X[0].normalize() - pd.Timedelta("1D"), X[-1].normalize()):
    ax.axvspan(d + pd.Timedelta("20h"), d + pd.Timedelta("29h"), color="#232c3a", lw=0, zorder=0)
for w, a in ((7, .08), (4, .16)): ax.plot(X, s.values, color="#7cc4e8", lw=w, alpha=a)
ax.plot(X, s.values, color="#a9dcf5", lw=1.7); ax.scatter(X[pk], s.values[pk], s=20, color=dcc.GOLD, zorder=5)
lo, hi = s.min(), s.max(); ax.set_ylim(lo - .12 * (hi - lo), hi + .22 * (hi - lo)); ax.set_xlim(X[0], X[-1])
ax.xaxis.set_major_locator(md.DayLocator(interval=2)); ax.xaxis.set_major_formatter(md.DateFormatter("%b %-d")); ax.yaxis.set_major_formatter(lambda v, _: f"{v:,.0f}")
ax.text(0, 1.02, "Cubic feet per second, two-hour average. Blue bands are night.", transform=ax.transAxes, family=dcc.TEXT, style="italic", size=8.5, color=dcc.MIST, va="bottom")
clock = f"{int(round(abs(mid))) or 12} {'a.m.' if mid >= 0 else 'p.m.'}" if round(mid) else "midnight"
q = max(pk[2:-2], key=lambda k: s.values[k]); ax.text(X[q], s.values[q] + .06 * (hi - lo), f"high water, {X[q]:%-I:%M %p}".lower().replace("am", "a.m.").replace("pm", "p.m."), family=dcc.TEXT, size=9, color=dcc.GOLD, ha="center", va="bottom")
D = pd.read_csv(H / "data/daily.csv"); D["t"] = pd.to_datetime(D.dateTime).dt.tz_localize(None); D = D[(D.t.dt.year == Y) & (D.value >= 0)]
bx = fig.add_axes((.10, .145, .855, .15)); bx.set_facecolor(dcc.NIGHT); dcc.style_axes(bx, True); bx.fill_between(D.t, 0, D.value, color="#4d8fb3", lw=0, alpha=.8)
bx.axvspan(X[0], X[-1], color=dcc.GOLD, alpha=.35, lw=0); bx.set_xlim(D.t.min(), D.t.max()); bx.set_ylim(0); bx.yaxis.set_major_locator(dcc.plt.MaxNLocator(3)); bx.yaxis.set_major_formatter(lambda v, _: f"{v:,.0f}")
bx.xaxis.set_major_locator(md.MonthLocator()); bx.xaxis.set_major_formatter(md.DateFormatter("%b"))
bx.text(0, 1.06, f"All of {Y}: the river's year is one big spring melt. Gold marks the two weeks above.", transform=bx.transAxes, family=dcc.TEXT, style="italic", size=8.5, color=dcc.MIST, va="bottom")
for a in (ax, bx):
    a.grid(False, axis="x")
    for l in a.get_xticklabels() + a.get_yticklabels(): l.set_fontfamily(dcc.MONO); l.set_fontsize(8)
frame(fig, "Seasons", "The river has a heartbeat",
      f"Above Hetch Hetchy, the spring sun melts snow all afternoon. The water takes hours to come\ndown the canyon, so the Tuolumne River swells every night and peaks around {clock.rstrip('.')}.",
      "USGS GAUGE 11274790, TUOLUMNE RIVER ABOVE HETCH HETCHY", f"{d0:%b} {d0.day} to {d1:%b} {d1.day}, {Y}: chosen as the steadiest two weeks of snowmelt in years with complete records, 2018–2026.")
save(fig, __file__, f"Line chart of the Tuolumne River above Hetch Hetchy over two weeks in {Y}. The flow rises and falls once a day like a heartbeat, by about {np.median(sw):,.0f} cubic feet per second, with peaks around {clock.rstrip('.')}. A smaller chart shows the whole year, dominated by the spring snowmelt.")
