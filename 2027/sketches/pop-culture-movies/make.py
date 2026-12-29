"""The screen credits of Sierra No. 3, the steam engine in Jamestown."""
import collections, csv, sys
from pathlib import Path
from matplotlib.patches import Rectangle
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
rows = list(csv.DictReader(open(H / "data/sierra_no3.csv"))); n = len(rows)
nf = sum(r["kind"] == "film" for r in rows); dec = collections.Counter(int(r["year"]) // 10 * 10 for r in rows)
print(n, nf, n - nf, sorted(dec.items()))
fig, ax = dcc.figure("portrait", dark=True, box=(.05, .085, .90, .755), axes=False)
W, HH = 9.0, 9.44; ax.set_xlim(0, W); ax.set_ylim(0, HH)
BIG = {"High Noon", "Back to the Future Part III", "Unforgiven", "Petticoat Junction", "Little House on the Prairie", "Pale Rider", "Gunsmoke", "Bonanza", "Lassie", "The A-Team", "The Virginian", "Rawhide", "The Lone Ranger", "Duel in the Sun"}
fig.canvas.draw(); rd = fig.canvas.get_renderer()
def width(s, sz, w):
    t = ax.text(0, 0, s, family=dcc.TITLE if w else dcc.TEXT, weight=900 if w else 400, size=sz); b = t.get_window_extent(rd); t.remove()
    return b.width / ax.get_window_extent(rd).width * W
X0 = 1.35; y = HH - .25
for d in range(1920, 2020, 10):
    items = sorted((r for r in rows if int(r["year"]) // 10 * 10 == d), key=lambda r: (int(r["year"]), r["title"]))
    lines, x = [[]], X0
    for r in items:
        big = r["title"] in BIG; sz = 11.5 if big else 7.6; w = width(r["title"], sz, big)
        if x + w > W: lines.append([]); x = X0
        lines[-1].append((x, r, sz, big)); x += w + .26
    h = max(len(lines), 1) * .262 + .17
    ax.add_patch(Rectangle((X0 - .22, y - h + .16), .035, h - .1, color=dcc.GOLD if items else "#2a3038"))
    ax.text(X0 - .36, y, f"{d}s", family=dcc.MONO, size=9.5, color=dcc.WHITE if items else dcc.STONE, ha="right", va="center")
    ax.text(X0 - .36, y - .2, f"{len(items)}" if items else "none", family=dcc.MONO, size=7, color=dcc.GOLD if items else dcc.STONE, ha="right", va="center")
    for k, L in enumerate(lines):
        for x, r, sz, big in L:
            ax.text(x, y - k * .262, r["title"], family=dcc.TITLE if big else dcc.TEXT, weight=900 if big else 400, size=sz, va="center",
                    color=("#fff3d0" if big else dcc.WHITE) if r["kind"] == "film" else ("#ffc65c" if big else "#d9a441"))
    y -= max(h, .42) + .115
print("bottom", y)
ax.text(W - 3.1, .42, "White: movies", family=dcc.MONO, size=8, color=dcc.WHITE); ax.text(W - 1.55, .42, "Gold: television", family=dcc.MONO, size=8, color="#ffc65c")
frame(fig, "Pop Culture", "The hardest-working actor in Jamestown",
      f"It's a steam engine. Sierra No. 3 has at least {n} dated screen credits, from The Terror in\n1920 to Back to the Future. You can visit it at Railtown 1897, right in town.",
      "WIKIPEDIA, SIERRA NO. 3; IMTDB", "Shows are listed once, by the first year given. A partial list: Railtown says its trains were in over 200 productions.")
save(fig, __file__, f"A wall of film and television titles, grouped by decade, that featured the steam locomotive Sierra No. 3 from Jamestown, California. There are {n}: {nf} movies and {n - nf} television productions, from The Terror in 1920 to Ultimate Restorations in 2014. The 1960s and 1970s have the most. Big names include High Noon, Petticoat Junction, Little House on the Prairie, Back to the Future Part III and Unforgiven.")
