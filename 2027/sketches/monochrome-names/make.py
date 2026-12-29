"""The best place names in Tuolumne County, all official (USGS GNIS), in one ink."""
import csv, json, sys
from pathlib import Path
import numpy as np
import matplotlib.patheffects as pe
from matplotlib.colors import LightSource, LinearSegmentedColormap
from shapely import contains_xy, make_valid
from shapely.geometry import shape
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
PICK = """Toejam Lake|Chewing Gum Lake|Squabbletown|Butcher Knife Ridge|Louse Canyon|Looney Creek|Dead Horse Gulch|Experimental Gulch|Styx Pass|Confidence|Million Dollar Spring|Hells Half Acre|Night Cap Peak|Puppy Dome
Poopenaut Valley|Freeze-Out Spring|Coffin Hollow|Fiddlers Green|Crazy Mule Gulch|Bummers Flat|Unicorn Peak|Contention Ridge|Two Dog Pass|Shoofly Meadow|Inferno Lakes|Sardine Meadow|Paper Cabin Ridge|Jupiter|Bumblebee
Horse and Cow Meadow|Second Garrotte|Rough and Ready Creek|Hungry Flat|Moody Gap|Doghead Peak|Six-bit Gulch|Smoothwire Creek|Poor Mans Gulch|Jawbone Falls|Hardscrabble Gulch|Big Humbug Creek|Amelia Earhart Peak|Skunk Creek|Tip Top Peak|Lunch Meadow""".replace("\n", "|").split("|")
BIG = {"Toejam Lake", "Chewing Gum Lake", "Squabbletown", "Butcher Knife Ridge", "Hells Half Acre", "Poopenaut Valley", "Million Dollar Spring", "Crazy Mule Gulch", "Bummers Flat", "Unicorn Peak", "Styx Pass", "Louse Canyon"}
rows = list(csv.DictReader(open(H / "data/names.csv"))); N = len(rows); by = {}
for r in rows: by.setdefault(r["feature_name"], (float(r["prim_long_dec"]), float(r["prim_lat_dec"])))
miss = [p for p in PICK if p not in by]; assert not miss, miss
co = make_valid(shape(json.load(open(H.parent / "tuolumne-ridgelines/data/county.geojson"))["geometry"])); c = np.cos(np.radians(38.03))
z = np.load(H.parent / "tuolumne-ridgelines/data/elevation.npz"); e = z["elev"].astype(float)[::2, ::2]; lo, la = z["lon_edges"][:-1][::2], z["lat_edges"][:-1][::2]
hs = LightSource(315, 40).hillshade(e, vert_exag=2.2, dx=120, dy=120); LO, LA = np.meshgrid(lo, la); ins = contains_xy(co, LO, LA)
rgba = LinearSegmentedColormap.from_list("i", ["#6f685c", "#cfc6b4", "#fdfaf4"])(hs); rgba[..., 3] = ins
fig = dcc.plt.figure(figsize=dcc.SIZES["square"], facecolor=dcc.PARCHMENT); ax = fig.add_axes((.025, .095, .95, .72)); ax.axis("off")
ax.imshow(rgba, extent=(lo[0] * c, lo[-1] * c, la[-1], la[0]), aspect="equal", interpolation="bilinear")
b = co.bounds; ax.set_xlim(b[0] * c - .05, b[2] * c + .05); ax.set_ylim(b[1] - .03, b[3] + .02)
fig.canvas.draw(); rd = fig.canvas.get_renderer(); taken = []; skip = []
pts = {p: ax.transData.transform((by[p][0] * c, by[p][1])) for p in PICK}
def hit(q, r=0): return any(q[0] < t[2] + r and q[2] > t[0] - r and q[1] < t[3] + r and q[3] > t[1] - r for t in taken)
for x, y in pts.values(): taken.append((x - 3, y - 3, x + 3, y + 3))
box = fig.bbox
for p in sorted(PICK, key=lambda p: (p not in ("Toejam Lake", "Chewing Gum Lake", "Hells Half Acre"), p not in BIG, PICK.index(p))):
    big = p in BIG; kw = dict(family=dcc.TITLE if big else dcc.TEXT, weight=900 if big else 400, size=11.5 if big else 7.6, color=dcc.INK); x, y = pts[p]
    t = ax.text(0, 0, p, **kw); w, h = t.get_window_extent(rd).width, t.get_window_extent(rd).height * .82; t.remove()
    for dx, dy in ((8, 0), (-w - 8, 0), (-w / 2, h / 2 + 5), (-w / 2, -h / 2 - 5), (4, h / 2 + 3), (4, -h / 2 - 3), (-w - 4, h / 2 + 3), (-w - 4, -h / 2 - 3), (-w * .25, h / 2 + 5), (-w * .75, -h / 2 - 5), (-w * .75, h / 2 + 5), (-w * .25, -h / 2 - 5)):
        q = (x + dx, y + dy - h / 2, x + dx + w, y + dy + h / 2)
        own = (x - 3, y - 3, x + 3, y + 3); taken.remove(own); bad = hit(q, 1.2) or q[0] < box.width * .03 or q[2] > box.width * .97; taken.append(own)
        if not bad:
            X, Y = ax.transData.inverted().transform((x + dx, y + dy)); ax.text(X, Y, p, va="center", zorder=6, path_effects=[pe.withStroke(linewidth=2.6, foreground="#f5f0e8")], **kw); ax.plot(by[p][0] * c, by[p][1], "o", ms=3.2 if big else 2.2, color=dcc.INK); taken.append(q); break
    else: skip.append(p)
shown = len(PICK) - len(skip); assert "Toejam Lake" not in skip; print(by["Hells Half Acre"], by["Toejam Lake"], by["Chewing Gum Lake"], N, "names; shown", shown, "skipped", skip)
g = max(getattr(co, "geoms", [co]), key=lambda q: q.area); x, y = map(np.array, g.exterior.xy); ax.plot(x * c, y, color=dcc.INK, lw=.8)
frame(fig, "Monochrome", "There really is a Toejam Lake",
      f"Every name on this map is official. Tuolumne County has {N:,} of them on the federal list,\nand the miners, sheepherders and mapmakers who chose them were not a dull crowd.",
      "USGS GEOGRAPHIC NAMES INFORMATION SYSTEM  ·  AWS TERRAIN TILES", "A hand-picked few, each placed at its official location.")
save(fig, __file__, f"One-ink shaded relief map of Tuolumne County with {shown} unusual official place names, including " + ", ".join(sorted(BIG - set(skip))) + ".")
