"""Builds index.html: Table Mountain in 3D, with a slider from ancient river valley to today's ridge.
Today's land is real elevation (../physical-table-mountain/data). The older land is an illustration made from it."""
import base64, io
from pathlib import Path
import numpy as np
from PIL import Image
from scipy.ndimage import distance_transform_edt, gaussian_filter, label
from shapely import contains_xy
from shapely.geometry import LineString
H = Path(__file__).resolve().parent
z = np.load(H.parent / "physical-table-mountain/data/elevation.npz"); e = z["elev"].astype(float); lo, la = z["lon"], z["lat"]; c = np.cos(np.radians(37.95))
TR = [(-120.414, 38.009), (-120.426, 37.997), (-120.435, 37.985), (-120.443, 37.970), (-120.438, 37.961), (-120.451, 37.953), (-120.457, 37.935), (-120.478, 37.919), (-120.482, 37.905), (-120.489, 37.894), (-120.503, 37.895), (-120.512, 37.901), (-120.530, 37.910), (-120.558, 37.909)]
line = LineString([(x * c, y) for x, y in TR]); LO, LA = np.meshgrid(lo * c, la)
ridge = contains_xy(line.buffer(.0052), LO, LA) & (e - gaussian_filter(e, 45) > 16)
lb, n = label(ridge); sz = np.bincount(lb.ravel()); ridge = np.isin(lb, [i for i in range(1, n + 1) if sz[i] > 400])
gy, gx = np.gradient(e); fl = gaussian_filter((np.hypot(gx, gy) == 0).astype(float), 5) > .93
lb, n = label(fl); sz = np.bincount(lb.ravel()); lake = np.isin(lb, [k for k in range(1, n + 1) if sz[k] > 15000]) & ~ridge
X0, X1, Y0, Y1 = -120.585, -120.375, 37.878, 38.022
s = np.ix_(np.where((la > Y0) & (la < Y1))[0][::2], np.where((lo > X0) & (lo < X1))[0][::2])
now, R, K = gaussian_filter(e, .6)[s], ridge[s], lake[s]; LOs, LAs = LO[s], LA[s]
tops = R & (now > gaussian_filter(now, 6))                                   # the flat top, not the flanks
_, (ii, jj) = distance_transform_edt(~tops, return_indices=True); top = gaussian_filter(now[ii, jj], 14)
chan = contains_xy(line.buffer(.0021), LOs, LAs) | R                          # the channel, gaps filled in
d = distance_transform_edt(~chan) * 30.0                                      # metres from the channel
detail = now - gaussian_filter(now, 12)
past = np.maximum(top + 150 * (1 - np.exp(-d / 900)) + .55 * detail * np.clip(d / 300, 0, 1), top); past = np.where(chan, top, past)
past = np.maximum(gaussian_filter(past, 1), np.where(chan, now * R, 0))
print(now.shape, "now", now.min(), now.max(), "past", past.min(), past.max(), "lava", chan.mean())
def png(h, m):
    h = np.round(h * 10).astype(int); a = np.dstack([h // 256, h % 256, m]).astype(np.uint8); b = io.BytesIO(); Image.fromarray(a).save(b, "PNG", optimize=True); return "data:image/png;base64," + base64.b64encode(b.getvalue()).decode()
t = (H / "template.html").read_text(encoding="utf-8")
soft = lambda m: np.round(gaussian_filter(m.astype(float), .8) * 120)
t = t.replace("__NOW__", png(now, soft(R) + 121 * K)).replace("__PAST__", png(past, soft(chan)))
t = t.replace("__BOX__", f"[{X0},{X1},{Y0},{Y1}]").replace("__PATH__", str([list(p) for p in TR]))
(H / "index.html").write_text(t, encoding="utf-8"); print(round(len(t) / 1e6, 2), "MB")

# --site DIR: the same page for brooksgroves.com/table-mountain/ (its own copy of three.js, link-preview tags, a way home)
import re, sys
if "--site" in sys.argv:
    D = Path(sys.argv[sys.argv.index("--site") + 1]); D.mkdir(parents=True, exist_ok=True); U = "https://brooksgroves.com/table-mountain/"
    desc = "Table Mountain in 3D: spin it, and move a slider from an ancient river valley to lava to the ridge above Jamestown, California."
    s = t.replace("<title>The river that turned to stone</title>", "<title>Table Mountain in 3D — Brooks Groves</title>")
    s = re.sub(r'<meta name="claude:search"[^>]*>', f"""<meta name="description" content="{desc}">
<meta name="theme-color" content="#14171c">
<link rel="canonical" href="{U}">
<meta property="og:type" content="website"><meta property="og:site_name" content="Brooks Groves">
<meta property="og:title" content="Table Mountain in 3D"><meta property="og:description" content="{desc}"><meta property="og:url" content="{U}">
<meta property="og:image" content="{U}og.jpg"><meta name="twitter:card" content="summary_large_image"><meta name="twitter:image" content="{U}og.jpg">
<link rel="icon" href="data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'><text y='.9em' font-size='90'>🌲</text></svg>">""", s)
    s = re.sub(r'https://cdnjs[^"]*three.min.js', "vendor/three.min.js", s); s = re.sub(r'https://cdn.jsdelivr[^"]*OrbitControls.js', "vendor/OrbitControls.js", s)
    s = re.sub(r"<!--FOOT-->.*?<!--/FOOT-->", '<a href="/blog/river-to-stone-post.html">Read the story</a> · <a href="/tuolumne/">Tuolumne County</a><br>© 2026 Brooks Groves · <a href="/about.html#using-my-maps">Using my maps</a>', s)
    (D / "index.html").write_text(s, encoding="utf-8"); print("site copy", D)
