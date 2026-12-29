# Sketch: Tuolumne, line by line

A first try at the Tuolumne County idea for April 2027 (see `../../tuolumne-ideas.md`). It isn't a day yet;
it becomes one once the prompts are out. A fit for something like Physical, Multiscale or Experimental.

Tuolumne County drawn as 64 east–west elevation profiles, stacked so the southern lines hide the ones behind them.

![Tuolumne, line by line](out/chart-dark.png)

- `out/chart.png` (parchment), `out/chart-dark.png`, `out/animation.gif` (the lines arrive north to south), `out/alt.txt`.
- Data: `fetch.py` on Actions (*Fetch 2027 chart data*): AWS Terrain Tiles at zoom 11 (USGS 3DEP in the US)
  and the 2023 Census county boundary.
- `python make.py --gif` re-renders everything.
- Heights are exaggerated; the profiles themselves are real. The 60 m grid tops out a little under the
  surveyed summits, so the chart says "more than 13,000 ft" instead of a summit height.
