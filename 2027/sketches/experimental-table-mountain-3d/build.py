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
