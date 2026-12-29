"""990 pounds of gold in a week: the Bonanza Mine, Sonora, 1879, as standard 400-ounce bars."""
import sys
from pathlib import Path
from matplotlib.patches import Polygon
H = Path(__file__).resolve().parent; sys.path.insert(0, str(H.parent))
from sketch import dcc, frame, save
LB = 990; KG = LB * 0.45359237
BAR_LB = 400 * 0.0311034768 / 0.45359237            # a 400 troy ounce bar, in pounds
bars = round(LB / BAR_LB); side = (KG / 19.32 * 1000) ** (1 / 3) / 2.54   # inches, pure gold
print(f"{LB / BAR_LB:.2f} bars of {BAR_LB:.1f} lb; cube {side:.1f} in")
assert bars == sum(range(1, 9))
fig, ax = dcc.figure("square", dark=True, box=(0.05, 0.10, 0.90, 0.72), axes=False)
F, T, S, E_ = "#d59d33", "#f3cf7c", "#8f6419", "#3a2a0c"
def bar(x, y, z):                                    # front face is a trapezoid, like a cast bar
    w, h, t, dx, dy = .92, .50, .09, .20, .16
    a, b, c, d = (x, y), (x + w, y), (x + w - t, y + h), (x + t, y + h)
    o = lambda q: (q[0] + dx, q[1] + dy)
    for pts, col in (([b, o(b), o(c), c], S), ([d, c, o(c), o(d)], T), ([a, b, c, d], F)):
        ax.add_patch(Polygon(pts, fc=col, ec=E_, lw=.8, zorder=z, joinstyle="round"))
    ax.text(x + w / 2, y + h / 2, "400 OZ", family=dcc.MONO, size=5.6, color=E_, ha="center", va="center", zorder=z)
n = 0
for r in range(8):
    for k in reversed(range(8 - r)):
        n += 1; bar(k + r * .5, r * .52, 10 + r * 10 + (8 - k))
assert n == bars
ax.set_xlim(-.6, 8.8); ax.set_ylim(-1.75, 4.9); ax.set_aspect("equal")
ax.text(-.45, 4.35, "990 lb", family=dcc.TITLE, weight=900, size=36, color=T, va="center")
ax.text(-.45, 3.72, "in one week, 1879", family=dcc.TEXT, size=11, color=dcc.WHITE, va="center")
ax.text(5.65, 4.3, f"Stacked as today's standard\nbars, that's {bars} of them,\nabout 27 lb each", family=dcc.TEXT, size=9.5, color=dcc.MIST, va="center", linespacing=1.6)
ax.text(4.1, -.95, f"Melted into one block of pure gold, it would be a cube just {side:.0f} inches on a side.\nThe whole week would fit on a kitchen chair, if the chair could take it.",
        family=dcc.TEXT, style="italic", size=10, color=dcc.WHITE, ha="center", va="center", linespacing=1.7)
frame(fig, "Pictogram", "One very good week in Sonora",
      "In 1879 the miners at Sonora's Bonanza Mine struck it very rich: 990 pounds of gold came\nout in a single week, worth over $300,000 at the time.",
      "BONANZA MINE HISTORICAL MARKER, SONORA (HMDB 7565)", "Bar and cube sizes assume pure gold; what came out of the ground was less pure and bulkier.")
save(fig, __file__, f"A pyramid of {bars} gold bars, eight on the bottom row and one on top, showing the 990 pounds of gold taken from Sonora's Bonanza Mine in one week in 1879. As pure gold it would make a cube about {side:.0f} inches on a side.")
