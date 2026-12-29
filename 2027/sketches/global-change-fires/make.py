"""Every mapped fire in Tuolumne County since the 1900s, by decade."""
import collections, json, math, sys
from pathlib import Path
from shapely import make_valid
from shapely.geometry import shape
from shapely.ops import unary_union
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
co = make_valid(shape(json.load(open(H.parent / "tuolumne-ridgelines/data/county.geojson"))["geometry"]))
K = math.cos(math.radians(38.03)) * 111.32 * 111.0 * 247.105      # square degrees to acres here
yr = collections.defaultdict(list)
for f in json.load(open(H / "data/fires.geojson"))["features"]:
    if f["properties"]["YEAR_"] and f["geometry"]:
        g = make_valid(shape(f["geometry"])).intersection(co)
        if g.area * K >= 1: yr[int(f["properties"]["YEAR_"])].append(g)
year = {y: unary_union(g) for y, g in yr.items()}                  # merged within a year, so overlaps count once
dec = {d: [g for y, g in year.items() if y // 10 * 10 == d] for d in range(1900, 2030, 10)}
ac = {d: sum(g.area for g in v) * K for d, v in dec.items()}
ever = unary_union(list(year.values())); share = ever.area / co.area
early = sum(ac[d] for d in range(1900, 1980, 10))
print({d: round(a) for d, a in ac.items()}, f"1900s-70s {early:,.0f}; ever {share:.1%}; years {min(year)}-{max(year)}")
assert ac[2010] > early
def draw(ax, g, **k):
    for q in getattr(g, "geoms", [g]):
        if q.geom_type == "Polygon": ax.fill(*q.exterior.xy, **k)
        elif hasattr(q, "geoms"): draw(ax, q, **k)
fig = dcc.plt.figure(figsize=dcc.SIZES["portrait"], facecolor=dcc.PARCHMENT)
W, HT = .285, .138; b = co.bounds
def panel(x, y, w, h, gs, lab, sub, hot=False):
    ax = fig.add_axes((x, y, w, h)); ax.axis("off")
    draw(ax, co, color="#e2dac8", lw=0)
    for g in gs: draw(ax, g, color=dcc.LAVA, alpha=.82, lw=0)
    ax.plot(*max(getattr(co, "geoms", [co]), key=lambda q: q.area).exterior.xy, color=dcc.STONE, lw=.5)
    ax.set_xlim(b[0], b[2]); ax.set_ylim(b[1], b[3]); ax.set_aspect(1 / math.cos(math.radians(38.03)), anchor="W")
    ax.text(.74, 1.0, lab, transform=ax.transAxes, family=dcc.TITLE, weight=900, size=13 if w < .3 else 20, color=dcc.LAVA if hot else dcc.INK, va="top")
    ax.text(.74, .85 if w < .3 else .90, sub, transform=ax.transAxes, family=dcc.MONO, size=6.6 if w < .3 else 9, color=dcc.INK if hot else dcc.STONE, va="top", linespacing=1.5)
    return ax
for i, d in enumerate(dec):
    r, c = divmod(i, 3)
    a = panel(.05 + c * .305, .672 - r * .144, W, HT * .92, dec[d], "2020–25" if d == 2020 else f"{d}s", f"{round(ac[d], -3):,.0f} acres", d == 2010)
    if d == 2010: a.annotate("Rim Fire, 2013", xy=(-119.95, 37.86), xytext=(-119.78, 37.66), family=dcc.TEXT, style="italic", size=7.5, color=dcc.LAVA)
fig.text(.375, .195, "All of it together", family=dcc.TITLE, weight=900, size=17, color=dcc.INK, va="top")
fig.text(.375, .163, f"{share:.0%} of the county has burned\nat least once since the 1900s.", family=dcc.TEXT, size=9.5, color=dcc.STONE, va="top", linespacing=1.6)
ax = fig.add_axes((.72, .096, .25, HT * .92)); ax.axis("off"); draw(ax, co, color="#e2dac8", lw=0); draw(ax, ever, color=dcc.LAVA, alpha=.82, lw=0)
ax.set_xlim(b[0], b[2]); ax.set_ylim(b[1], b[3]); ax.set_aspect(1 / math.cos(math.radians(38.03)))
ax.plot(*max(getattr(co, "geoms", [co]), key=lambda q: q.area).exterior.xy, color=dcc.STONE, lw=.5)
frame(fig, "Global Change", "One decade outburned eight",
      f"More of Tuolumne County burned in the 2010s ({round(ac[2010], -3):,.0f} acres) than in the first\neight decades on record put together ({round(early, -3):,.0f}). Most of it was one fire.",
      "CAL FIRE HISTORIC FIRE PERIMETERS  ·  US CENSUS", "Mapped fires inside the county only. Early records miss some, especially small ones.")
save(fig, __file__, f"Thirteen small maps of Tuolumne County, one per decade from the 1900s to the 2020s, with burned areas in red. The 2010s map is dominated by the 2013 Rim Fire: about {round(ac[2010], -3):,.0f} acres burned that decade, more than the {round(early, -3):,.0f} acres of the 1900s through 1970s combined. A last map shows that {share:.0%} of the county has burned at least once.")
