"""Who manages Tuolumne County, as a county made of hexagons."""
import json, math, sys
from pathlib import Path
import numpy as np
from matplotlib.patches import Rectangle, RegularPolygon
from shapely import contains_xy, make_valid
from shapely.geometry import shape
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
co = make_valid(shape(json.load(open(H.parent / "tuolumne-ridgelines/data/county.geojson"))["geometry"])); G = {}
for f in json.load(open(H / "data/land.geojson"))["features"]: G[f["properties"]["agency"]] = make_valid(shape(f["geometry"]))
sh = {k: g.area / co.area * 100 for k, g in G.items()}; print({k: round(v, 2) for k, v in sh.items()}, "sum", round(sum(sh.values()), 2))
C = {"USFS": ("National forest", dcc.SAGE), "NPS": ("Yosemite", "#2f4f3a"), "BLM": ("Other federal and tribal", dcc.GOLD), "UND": ("Private, state and local", "#d3c7b0")}
grp = {"USFS": "USFS", "NPS": "NPS", "BLM": "BLM", "USBR": "BLM", "BIA": "BLM", "UND": "UND", "PVT": "UND", "ST": "UND", "LG": "UND"}
tot = {k: sum(v for a, v in sh.items() if grp[a] == k) for k in C}; fed = 100 - tot["UND"]; s100 = sum(tot.values())
print(tot, "federal", fed, "without BIA", fed - sh["BIA"])
c = math.cos(math.radians(38.03)); b = co.bounds; r = .0115; dx, dy = math.sqrt(3) * r, 1.5 * r
fig = dcc.plt.figure(figsize=dcc.SIZES["square"], facecolor=dcc.PARCHMENT); ax = fig.add_axes((.05, .225, .90, .565)); ax.axis("off"); n = 0
for j in range(int((b[3] - b[1]) / dy) + 3):
    for i in range(int((b[2] - b[0]) * c / dx) + 3):
        X, Y = b[0] * c + (i + (j % 2) / 2) * dx, b[1] + j * dy
        a = np.linspace(0, 2 * np.pi, 7)[:-1]; P = [(X, Y)] + [(X + .6 * r * math.cos(q), Y + .6 * r * math.sin(q)) for q in a]
        px, py = np.array([p[0] / c for p in P]), np.array([p[1] for p in P])
        if contains_xy(co, px, py).sum() < 4: continue
        v = {k: 0 for k in C}
        for k, g in G.items(): v[grp[k]] += contains_xy(g, px, py).sum()
        ax.add_patch(RegularPolygon((X, Y), 6, radius=r * .93, color=C[max(v, key=v.get)][1], lw=0)); n += 1
ax.set_xlim(b[0] * c - r, b[2] * c + r); ax.set_ylim(b[1] - r, b[3] + r); ax.set_aspect("equal")
fig.text(.70, .735, f"{fed:.0f}%", family=dcc.TITLE, weight=900, size=50, color="#2f4f3a", va="center"); fig.text(.70, .675, "belongs to all of us", family=dcc.TEXT, style="italic", size=11.5, color=dcc.STONE, va="center")
bx = fig.add_axes((.05, .165, .90, .035)); bx.axis("off"); x = 0
for k in ("UND", "BLM", "USFS", "NPS"):
    w = tot[k] / s100 * 100; bx.add_patch(Rectangle((x, 0), w - .3, 1, color=C[k][1]))
    up = k == "BLM"
    bx.text(x, 1.3 if up else -.35, f"{C[k][0]} {tot[k]:.0f}%", family=dcc.TEXT, size=8.8, color=dcc.INK, va="bottom" if up else "top"); x += w
bx.set_xlim(0, 100); bx.set_ylim(0, 1); print(n, "hexes")
frame(fig, "Part-to-Whole", "Three of every four acres are public",
      "Most of Tuolumne County is federal land: Stanislaus National Forest through the middle,\nYosemite along the crest. Towns, ranches and everyone's homes share the rest.",
      "BLM SURFACE MANAGEMENT AGENCY LAYER  ·  US CENSUS", "Each hexagon takes the color of whoever manages most of it. Percentages come from the full map, not the hexagons.")
save(fig, __file__, f"Map of Tuolumne County built from hexagons colored by land manager. National forest covers {tot['USFS']:.0f} percent in the middle, Yosemite National Park {tot['NPS']:.0f} percent in the east, other federal and tribal land {tot['BLM']:.0f} percent, and private, state and local land {tot['UND']:.0f} percent, mostly in the western foothills.")
