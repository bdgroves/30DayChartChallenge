# Tuolumne County sketches

Practice charts for April 2027, made on 2026 prompts while we wait for the official 2027 list. Not days; nothing here gets posted.

| 2026 prompt | Chart | The surprise |
|---|---|---|
| Physical | [The river that turned to stone](physical-table-mountain/out/chart.png) | Table Mountain is an ancient river channel, filled with lava, now a ridge. |
| Circular | [The road that waits for the snow](circular-tioga/out/chart.png) | Tioga Road is open about 174 days in a typical year; in 2023 it opened July 22. |
| Global Change | [One decade outburned eight](global-change-fires/out/chart.png) | More burned in the 2010s than in the 1900s through 1970s combined. |
| Historical | [The county that emptied out](historical-population/out/chart.png) | Fewer people in 1960 than in 1860. |
| Pictogram | [One very good week in Sonora](pictogram-bonanza/out/chart.png) | 990 lb of gold in a week, 1879. |
| (none) | [Tuolumne, line by line](tuolumne-ridgelines/out/chart.png) | About 200 ft to over 13,000 ft in one county. |

Each folder: `make.py` (run `python make.py`; the fire and Table Mountain charts also need `shapely`), `data/`, `out/chart.png` and `out/alt.txt`.
A `fetch.py` runs on Actions (*Fetch 2027 chart data*). `sketch.py` is the shared frame.

Check before any of these become real days:
- **Tioga:** NPS lists 2010's closing as "Jan 17", which matches its own note about the 2011–12 season, so 2010 is left out of the 174.
- **Population:** counts came from Wikipedia's census table; check against the Census Bureau.
- **Bonanza:** the only source is the historical marker, which was put up in 1988. An 1879 newspaper would be better.
- **Table Mountain:** the gold ridge was picked from terrain, guided by a hand-traced line. A USGS geologic map would settle its edges.
- **Fires:** CAL FIRE's early records are incomplete. Areas that burned in more than one year count each time in the decade totals.
