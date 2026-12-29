"""Table Mountain: a lava-filled river channel that became a ridge."""
import sys
from pathlib import Path
import numpy as np
from matplotlib.colors import LightSource, LinearSegmentedColormap
from scipy.ndimage import gaussian_filter, label, map_coordinates
from shapely import contains_xy
from shapely.geometry import LineString
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
z = np.load(H / "data/elevation.npz"); e = z["elev"].astype(float); lo, la = z["lon"], z["lat"]
c = np.cos(np.radians(37.95)); FT = 3.28084
# hand-traced centerline, used only to pick the ridge out of the other high ground
TR = [(-120.414, 38.009), (-120.426, 37.997), (-120.435, 37.985), (-120.443, 37.970), (-120.438, 37.961), (-120.451, 37.953), (-120.457, 37.935), (-120.478, 37.919), (-120.482, 37.905), (-120.489, 37.894), (-120.503, 37.895), (-120.512, 37.901), (-120.530, 37.910), (-120.558, 37.909)]
buf = LineString([(x * c, y) for x, y in TR]).buffer(.0052)
LO, LA = np.meshgrid(lo * c, la)
ridge = contains_xy(buf, LO, LA) & (e - gaussian_filter(e, 45) > 16)
lb, n = label(ridge); size = np.bincount(lb.ravel()); ridge = np.isin(lb, [i for i in range(1, n + 1) if size[i] > 400])
X0, X1, Y0, Y1 = -120.585, -120.375, 37.878, 38.022
i = (la > Y0) & (la < Y1); j = (lo > X0) & (lo < X1); sub = np.ix_(i, j)
E, R = e[sub], ridge[sub]
hs = LightSource(315, 32).hillshade(E, vert_exag=2.4, dx=15, dy=15)
dark = LinearSegmentedColormap.from_list("n", ["#07090c", "#232a33", "#66717d"])(hs)[..., :3]
gold = LinearSegmentedColormap.from_list("g", ["#5c2c0a", "#d98a26", "#ffe6a3"])(hs)[..., :3]
a = np.clip(gaussian_filter(R.astype(float), 1.2), 0, 1)[..., None]
img = dark * (1 - a) + gold * a
gy, gx = np.gradient(E); flat = gaussian_filter(((np.hypot(gx, gy) == 0)).astype(float), 5) > .93
lw, n = label(flat); sz = np.bincount(lw.ravel()); lake = np.isin(lw, [k for k in range(1, n + 1) if sz[k] > 15000]) & ~R
img[lake] = np.array([.16, .30, .39])
fig = dcc.plt.figure(figsize=dcc.SIZES["portrait"], facecolor=dcc.NIGHT); fig._dmc_dark = True
ax = fig.add_axes((.05, .335, .90, .49)); ax.axis("off")
ax.imshow(img, extent=(X0, X1, Y0, Y1), aspect="auto", interpolation="lanczos"); ax.set_xlim(X0, X1); ax.set_ylim(Y0, Y1)
def t(x, y, s, **k): ax.text(x, y, s, **{**dict(family=dcc.MONO, size=7.5, color=dcc.WHITE, ha="center", va="center"), **k})
t(-120.535, 37.990, "NEW MELONES LAKE", color="#a9cfe0")
ax.plot(-120.4227, 37.9533, "o", color=dcc.WHITE, ms=3.5); t(-120.4197, 37.9533, "JAMESTOWN", ha="left")
ax.plot(-120.3822, 37.9841, "o", color=dcc.WHITE, ms=3.5); t(-120.3845, 37.9841, "SONORA", ha="right")
A, B = (-120.492, 37.966), (-120.418, 37.929)
ax.plot([A[0], B[0]], [A[1], B[1]], color=dcc.WHITE, lw=1, ls=(0, (3, 2))); t(A[0] - .003, A[1] + .001, "A", size=10); t(B[0] + .003, B[1] - .001, "B", size=10)
s = np.linspace(0, 1, 700); px, py = A[0] + s * (B[0] - A[0]), A[1] + s * (B[1] - A[1])
ci = np.interp(px, lo, np.arange(len(lo))); ri = np.interp(-py, -la, np.arange(len(la)))
prof = map_coordinates(e, [ri, ci], order=1) * FT; on = map_coordinates(ridge.astype(float), [ri, ci], order=1) > .5
L = np.hypot((B[0] - A[0]) * c * 111.32, (B[1] - A[1]) * 111.0) * .621371; mi = s * L
print(f"section {L:.1f} mi; ridge top {prof[on].max():.0f} ft, {mi[on].min():.2f}-{mi[on].max():.2f} mi; elevation at ends {prof[0]:.0f}, {prof[-1]:.0f}")
bx = fig.add_axes((.115, .125, .835, .15)); bx.set_facecolor(dcc.NIGHT)
bx.fill_between(mi, 700, prof, color="#39434e", lw=0); cap = prof[on].max() - 130
bx.fill_between(mi, cap, prof, where=on & (prof > cap), color=dcc.GOLD, lw=0); bx.plot(mi, prof, color=dcc.WHITE, lw=1)
dcc.style_axes(bx, True, ""); bx.set_xlim(0, L); bx.set_ylim(700, 2000); bx.set_yticks([1000, 1500, 2000], ["1,000", "1,500", "2,000 ft"], family=dcc.MONO, size=7.5)
bx.set_xticks(range(0, int(L) + 1), [f"{k} mi" for k in range(0, int(L) + 1)], family=dcc.MONO, size=7.5)
top = mi[on][prof[on].argmax()]
bx.text(top, prof[on].max() + 70, "the old river's lava", family=dcc.TEXT, style="italic", size=9, color=dcc.GOLD, ha="center", va="bottom")
bx.text(.03, 1880, "A", family=dcc.MONO, size=10, color=dcc.WHITE); bx.text(L - .03, 1880, "B", family=dcc.MONO, size=10, color=dcc.WHITE, ha="right")
fig.text(.05, .297, "SLICED FROM A TO B (HEIGHT EXAGGERATED)", family=dcc.MONO, size=7.5, color=dcc.MIST)
frame(fig, "Physical", "The river that turned to stone",
      "About 10 million years ago, lava poured down an ancient river channel and hardened.\nThe softer land around it wore away. The river's path is now a ridge: Table Mountain.",
      "AWS TERRAIN TILES (USGS 3DEP)  ·  GEOLOGY VIA WIKIPEDIA", "Gold marks the ridge as picked out of the terrain data, not a geologic map. Lava thickness in the slice is illustrative.")
save(fig, __file__, "Shaded relief map of the hills west of Sonora with Table Mountain in gold, a narrow ridge that winds across the land like a river, passing Jamestown and New Melones Lake. Below, a cross-section shows the ridge standing hundreds of feet above the ground on both sides.")
