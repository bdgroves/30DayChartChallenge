"""Where Tuolumne County's trees live, by elevation: each tree shape is a real distribution of sightings."""
import collections, csv, sys
from pathlib import Path
import numpy as np
from matplotlib.colors import LinearSegmentedColormap
from scipy.stats import gaussian_kde
from shapely import contains_xy, make_valid
from shapely.geometry import shape
import json
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
co = make_valid(shape(json.load(open(H.parent / "tuolumne-ridgelines/data/county.geojson"))["geometry"]))
z = np.load(H.parent / "tuolumne-ridgelines/data/elevation.npz"); e, lo, la = z["elev"], z["lon_edges"], z["lat_edges"]
NAME = {"Quercus douglasii": "Blue oak", "Pinus sabiniana": "Gray pine", "Quercus kelloggii": "Black oak", "Pinus ponderosa": "Ponderosa pine", "Calocedrus decurrens": "Incense cedar",
        "Pinus lambertiana": "Sugar pine", "Sequoiadendron giganteum": "Giant sequoia", "Abies concolor": "White fir", "Abies magnifica": "Red fir", "Pinus contorta": "Lodgepole pine",
        "Juniperus grandis": "Sierra juniper", "Tsuga mertensiana": "Mountain hemlock", "Pinus albicaulis": "Whitebark pine"}
T = collections.defaultdict(set)
for r in csv.DictReader(open(H / "data/trees.csv")):
    x, y, u = float(r["lon"]), float(r["lat"]), float(r["uncertainty_m"] or 9e9)
    if r["species"] in NAME and u <= 250 and contains_xy(co, x, y):
        T[r["species"]].add((round(x, 4), round(y, 4), e[np.searchsorted(-la, -y) - 1, np.searchsorted(lo, x) - 1] * 3.28084))   # one per spot
V = {k: np.array([q[2] for q in v]) for k, v in T.items()}; order = sorted(V, key=lambda k: np.median(V[k])); N = sum(map(len, V.values()))
for k in order: print(NAME[k], len(V[k]), np.percentile(V[k], [10, 50, 90]).round())
fig, ax = dcc.figure("portrait", box=(.115, .125, .84, .70))
g = np.linspace(0, 12500, 700); cm = LinearSegmentedColormap.from_list("t", ["#a8973f", "#7d8f45", "#4f7347", "#2f5a4a", "#2c4f5c"])
for i, k in enumerate(order):
    v = V[k]; d = gaussian_kde(v, bw_method=max(480 / v.std(), .3))(g); a, b = np.percentile(v, [5, 95]); m = (g >= a - 250) & (g <= b + 350); w = d / d.max() * .47
    ax.fill_betweenx(g[m], i - w[m], i + w[m], color=cm(i / 12), lw=0, zorder=5); ax.plot([i, i], [a - 560, b], color="#6b4a2f", lw=1.6, zorder=4, solid_capstyle="butt")
    ax.text(i, b + 480, NAME[k], family=dcc.TEXT, size=9, rotation=90, ha="center", va="bottom", color=dcc.INK) if i < 7 else ax.text(i, a - 700, NAME[k], family=dcc.TEXT, size=9, rotation=90, ha="center", va="top", color=dcc.INK)
ax.set_xlim(-.7, 12.7); ax.set_ylim(0, 12500); ax.set_xticks([]); ax.set_yticks(range(0, 12001, 2000), [f"{q:,}" + (" ft" if q == 12000 else "") for q in range(0, 12001, 2000)])
ax.spines["bottom"].set_visible(False)
for nm, ft in (("Sonora", 1785), ("Pinecrest", 5620), ("Tuolumne Meadows", 8600), ("Tioga Pass", 9945)):
    ax.axhline(ft, color=dcc.LAVA, lw=.7, ls=(0, (2, 3)), zorder=1); L = ft > 6000
    ax.text(-.6 if L else 12.6, ft + 60, nm, family=dcc.TEXT, style="italic", size=8.5, color=dcc.LAVA, ha="left" if L else "right", va="bottom")
frame(fig, "Ecosystems", "Drive uphill and the forest changes",
      f"Thirteen trees of Tuolumne County, placed by the elevation where people have found them.\nEach shape is widest where that tree turns up most often. Built from {N:,} spots.",
      "GBIF (MOSTLY INATURALIST)  ·  AWS TERRAIN TILES", "People log trees near roads, trails and famous groves, so widths show sightings, not a true tree count.")
save(fig, __file__, "Thirteen tree-shaped distributions arranged from low to high elevation in Tuolumne County, climbing from lower left to upper right: " + ", ".join(NAME[k].lower() for k in order) + ". Blue oak and gray pine grow near Sonora's elevation, sugar pine and giant sequoia near 5,000 feet, and whitebark pine above 10,000 feet.")
