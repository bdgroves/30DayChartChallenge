"""Tuolumne County, line by line: the county drawn as east-west elevation profiles.

A 2027 sketch (no day yet). Data from fetch.py (run on Actions). Writes out/chart.png,
out/chart-dark.png, out/alt.txt and, with --gif, out/animation.gif.
"""
import json
import sys
from pathlib import Path

import numpy as np
import matplotlib.pyplot as plt
from matplotlib.path import Path as MPath
from scipy.ndimage import gaussian_filter1d

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parents[1] / "toolkit"))
import dcc  # noqa: E402

FT = 3.28084
N_LINES = 64
LIFT = 16             # the highest point rises this many line spacings above its baseline
LAT0 = 38.0           # for the east-west scale (cos of latitude)

d = np.load(HERE / "data" / "elevation.npz")
elev = d["elev"].astype(float)
lon = (d["lon_edges"][:-1] + d["lon_edges"][1:]) / 2
lat = (d["lat_edges"][:-1] + d["lat_edges"][1:]) / 2          # north to south

geo = json.loads((HERE / "data" / "county.geojson").read_text())["geometry"]
polys = geo["coordinates"] if geo["type"] == "MultiPolygon" else [geo["coordinates"]]
LON, LAT = np.meshgrid(lon, lat)
pts = np.column_stack([LON.ravel(), LAT.ravel()])
inside = np.zeros(len(pts), bool)
for poly in polys:
    inside |= MPath(poly[0]).contains_points(pts)
    for hole in poly[1:]:
        inside &= ~MPath(hole).contains_points(pts)
mask = inside.reshape(elev.shape)

# facts from the grid, inside the county
e_in = np.where(mask, elev, np.nan)
hi = np.unravel_index(np.nanargmax(e_in), elev.shape)
lo = np.unravel_index(np.nanargmin(e_in), elev.shape)
print(f"county grid: {mask.sum():,} px; high {e_in[hi]:.0f} m ({e_in[hi]*FT:,.0f} ft) at {lat[hi[0]]:.3f},{lon[hi[1]]:.3f};"
      f" low {e_in[lo]:.0f} m ({e_in[lo]*FT:,.0f} ft) at {lat[lo[0]]:.3f},{lon[lo[1]]:.3f}")

rows_in = np.where(mask.any(axis=1))[0]
north, south = lat[rows_in[0]], lat[rows_in[-1]]
line_lats = np.linspace(north, south, N_LINES)
spacing = (north - south) / (N_LINES - 1)
scale = LIFT * spacing / np.nanmax(e_in)
x = (lon - lon.mean()) * np.cos(np.radians(LAT0))

_best = (-1, 0, 0)
for _i, _la in enumerate(line_lats):
    _r = int(np.argmin(np.abs(lat - _la)))
    _p = np.where(mask[_r], gaussian_filter1d(elev[_r], 1.2), -1)
    if _p.max() > _best[0]:
        _best = (_p.max(), _i, int(_p.argmax()))
top = _best[1:]
print(f"highest drawn point: line {top[0]}, {lat[int(np.argmin(np.abs(lat - line_lats[top[0]])))]:.3f}, {lon[top[1]]:.3f}")

PLACES = [  # name, lat, lon, label side (+1 right, -1 left), extra lift of the label in spacings
    ("Sonora", 37.9841, -120.3822, -1, 2.0),
    ("Columbia", 38.0363, -120.4010, -1, 2.5),
    ("Pinecrest", 38.1916, -119.9963, -1, 3.0),
    ("Hetch Hetchy", 37.9600, -119.7700, -1, 6.0),
    ("Tuolumne Meadows", 37.8735, -119.3591, -1, 2.5),
    ("Mount Dana", None, None, -1, 6.0),        # the highest point on the drawn lines
]


def add_line(ax, i, paper, ink):
    la = line_lats[i]
    r = int(np.argmin(np.abs(lat - la)))
    prof = gaussian_filter1d(elev[r], 1.2)
    m = mask[r]
    y = la + np.where(m, prof, 0) * scale
    z = 10 + i * 2                                           # southern lines in front
    ax.fill_between(x, la, y, where=m, color=paper, lw=0, zorder=z, interpolate=False)
    ax.plot(x, np.where(m, y, np.nan), color=ink, lw=0.9, zorder=z + 1, solid_capstyle="round")


def draw(dark=False, upto=None, title=True):
    paper = dcc.NIGHT if dark else dcc.PARCHMENT
    ink = dcc.WHITE if dark else dcc.INK
    soft = dcc.MIST if dark else dcc.STONE
    fig, ax = dcc.figure("square", dark=dark, box=(0.05, 0.09, 0.90, 0.75), axes=False)
    n = N_LINES if upto is None else upto
    for i in range(n):
        add_line(ax, i, paper, ink)
    if title:
        for name, pla, plo, side, up in PLACES:
            if pla is None:                                 # the highest point on any drawn line
                i, c = top
            else:
                i = int(np.argmin(np.abs(line_lats - pla)))
                c = int(np.argmin(np.abs(lon - plo)))
            if i >= n:
                continue
            r = int(np.argmin(np.abs(lat - line_lats[i])))
            px = x[c]
            py = line_lats[i] + gaussian_filter1d(elev[r], 1.2)[c] * scale
            ty = py + up * spacing
            ax.plot([px, px], [py + 0.15 * spacing, ty], color=dcc.GOLD, lw=0.8, zorder=500)
            ax.plot(px, py, "o", ms=2.6, color=dcc.GOLD, zorder=501)
            txt = name.upper()
            ax.text(px + side * 0.004, ty, txt, family=dcc.MONO, size=7, color=ink, zorder=502,
                    ha="left" if side > 0 else "right", va="center",
                    bbox=dict(boxstyle="square,pad=0.15", fc=paper, ec="none"))
        ax.annotate("", xy=(x.max() - 0.02, south - 1.2 * spacing), xytext=(x.max() - 0.17, south - 1.2 * spacing),
                    arrowprops=dict(arrowstyle="-|>", color=soft, lw=0.7), zorder=600)
        ax.text(x.max() - 0.18, south - 1.2 * spacing, "EAST, TO THE SIERRA CREST", family=dcc.MONO, size=6.5,
                color=soft, ha="right", va="center")
        ax.text(x.min() + 0.02, south - 1.2 * spacing, "WEST: THE FOOTHILLS", family=dcc.MONO, size=6.5,
                color=soft, ha="left", va="center")
    ax.set_xlim(x.min(), x.max())
    ax.set_ylim(south - 1.8 * spacing, north + LIFT * spacing * 0.75)
    ax.set_aspect("equal")
    return fig, ax


def frame(fig):
    dcc.day_info = lambda day: {"theme": "Tuolumne County", "title": "Tuolumne, line by line"}
    dcc.frame(
        fig, 0,
        subtitle=(f"My home county as {N_LINES} east–west slices of elevation. The land climbs from about\n"
                  f"{round(e_in[lo] * FT, -2):,.0f} ft at the western edge, past Sonora and the old gold towns,\n"
                  f"to more than 13,000 ft on the Sierra crest at Mount Dana and Mount Lyell."),
        source="AWS TERRAIN TILES (USGS 3DEP), ZOOM 11  ·  US CENSUS COUNTY BOUNDARY 2023",
        note="Heights exaggerated for drama; every line is a real profile.")
    fig.texts[0].set_text("#30DAYCHARTCHALLENGE  ·  2027 SKETCH  ·  TUOLUMNE COUNTY")


if __name__ == "__main__":
    out = HERE / "out"
    out.mkdir(exist_ok=True)
    for dark, name in ((False, "chart"), (True, "chart-dark")):
        fig, ax = draw(dark)
        frame(fig)
        fig.savefig(out / f"{name}.png", dpi=dcc.DPI, facecolor=fig.get_facecolor())
        plt.close(fig)
        print("saved", name)
    if "--gif" in sys.argv:                                   # the lines arrive north to south, then the labels
        from PIL import Image
        import io
        frames = []
        def grab(fig):
            buf = io.BytesIO()
            fig.savefig(buf, dpi=100, facecolor=fig.get_facecolor())
            return Image.open(buf).convert("P", palette=Image.ADAPTIVE, colors=32)
        fig, ax = draw(True, upto=0, title=False)
        frame(fig)
        for i in range(N_LINES):
            add_line(ax, i, dcc.NIGHT, dcc.WHITE)
            frames.append(grab(fig))
        plt.close(fig)
        fig, ax = draw(True)
        frame(fig)
        frames.append(grab(fig))
        plt.close(fig)
        durs = [70] * N_LINES + [6000]
        frames[0].save(out / "animation.gif", save_all=True, append_images=frames[1:], duration=durs, loop=0,
                       optimize=True)
        print("saved animation.gif", len(frames), "frames")
    (out / "alt.txt").write_text(
        f"Tuolumne County, California, drawn as {N_LINES} stacked east-west elevation profiles, like a ridgeline "
        f"plot. In the west the lines are nearly flat foothills around Sonora and Columbia; moving east they rise "
        f"into the Sierra Nevada, past Pinecrest, Hetch Hetchy and Tuolumne Meadows, to the tallest spikes on the "
        f"crest near Mount Dana, more than 13,000 feet.\n", encoding="utf-8")
