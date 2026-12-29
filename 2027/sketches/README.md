# Tuolumne County sketches

Practice charts for April 2027, made on 2026 prompts while we wait for the official 2027 list. Not days; nothing here gets posted.

| 2026 prompt | Chart | The surprise |
|---|---|---|
| Physical | [The river that turned to stone](physical-table-mountain/out/chart.png) | Table Mountain is an ancient river channel, filled with lava, now a ridge. |
| Circular | [The road that waits for the snow](circular-tioga/out/chart.png) | Tioga Road is open about 174 days in a typical year; in 2023 it opened July 22. |
| Global Change | [One decade outburned eight](global-change-fires/out/chart.png) | More burned in the 2010s than in the 1900s through 1970s combined. |
| Historical | [The county that emptied out](historical-population/out/chart.png) | Fewer people in 1960 than in 1860. |
| Pictogram | [One very good week in Sonora](pictogram-bonanza/out/chart.png) | 990 lb of gold in a week, 1879. |
| Ecosystems | [Drive uphill and the forest changes](ecosystems-trees/out/chart.png) | Thirteen trees, each with its own elevation, from blue oak to whitebark pine. |
| Pop Culture | [The hardest-working actor in Jamestown](pop-culture-movies/out/chart.png) | One steam engine, 78 dated screen credits. |
| Part-to-Whole | [Three of every four acres are public](part-to-whole-land/out/chart.png) | 75% of the county is federal land. |
| Modeling | [Tell me the snow, I'll guess the day](modeling-tioga/out/chart.png) | April 1 snow predicts Tioga's opening, typically within 8 days. |
| Seasons | [The river has a heartbeat](seasons-river/out/chart.png) | Snowmelt makes the Tuolumne River peak around 1 a.m., night after night. |
| Monochrome | [There really is a Toejam Lake](monochrome-names/out/chart.png) | 1,075 official place names, some of them unforgettable. |
| Experimental | [Table Mountain in 3D](experimental-table-mountain-3d/index.html) (interactive; open the file in a browser) | Drag a slider from river valley to lava to today's ridge. |
| (none) | [Tuolumne, line by line](tuolumne-ridgelines/out/chart.png) | About 200 ft to over 13,000 ft in one county. |

Each folder: `make.py` (run `python make.py`; most of the map charts also need `shapely`), `data/`, `out/chart.png` and `out/alt.txt`.
A `fetch.py` runs on Actions (*Fetch 2027 chart data*). `sketch.py` is the shared frame.

Not finished: `wealth-mines/` (every USGS-recorded mine in the county). The USGS mrdata server was down on Dec 29, 2026 (tried three times); run the fetch
again with `only: wealth-mines`.

Check before any of these become real days:
- **3D Table Mountain:** `build.py` fills `template.html` and writes `index.html`; edit those, not `index.html`. Today's land is real;
  the river valley and lava flow are an illustration.
- **River:** two weeks picked for steady melt; other weeks are messier. In May and June the average peak falls between midnight and 5 a.m.
  depending on the year. Recent readings are still marked provisional by USGS.
- **Movies:** titles and years are from Wikipedia's Sierra No. 3 page, except the years for *Pale Rider* and *Duel in the Sun* (IMTDb).
  Two titles without a year there are left out, and none were checked one by one.
- **Trees:** sightings, not a survey. Red fir (25 spots), ponderosa pine (38), whitebark pine (41) and blue oak (44) are thin.
- **Land:** the 25% "private, state and local" is mostly land BLM marks as undetermined, which is how it shows private land.
- **Tioga:** NPS lists 2010's closing as "Jan 17", which matches its own note about the 2011–12 season, so 2010 is left out of the 174.
- **Population:** counts came from Wikipedia's census table; check against the Census Bureau.
- **Bonanza:** the only source is the historical marker, which was put up in 1988. An 1879 newspaper would be better.
- **Table Mountain:** the gold ridge was picked from terrain, guided by a hand-traced line. A USGS geologic map would settle its edges.
- **Fires:** CAL FIRE's early records are incomplete. Areas that burned in more than one year count each time in the decade totals.
