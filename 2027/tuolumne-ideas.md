# Tuolumne County: an idea bank for April 2027

A sketch, not a plan. The idea is one month and one county: Brooks's home county, given the data love it
rarely gets. The official prompts come out in March. When they do, we match these ideas to the prompts.
Nothing here is final, and any fact used on a chart gets checked against its source first.

## Making it come alive

The challenge runs on images, so every day needs a strong still PNG first: house style, readable on a phone.
Some days can also have a "go deeper" version on the gallery that the post links to:

- **Interactive pages:** hover, sliders and scrolling stories, published as Claude artifacts or on the gallery.
  For example, drag through the years and watch Columbia's population rise and fall.
- **Animation:** the toolkit already makes GIFs (day 27 last year). Good candidates are snowpack melting,
  fire perimeters growing, and the river's year.
- **Terrain and 3D:** the county runs from the foothills to the Sierra crest. A 3D relief map with data
  draped over it shows that better than a flat map can.
- **Sound:** a year of Tuolumne River flow played as a tone, posted as a short video.
- **Illustration:** AI-made art (Claude, ChatGPT and others) works for texture and mood, like a gold pan,
  a train or a granite dome, but never for the data itself. Label it as AI art when it's used.
- **One thread:** a small recurring mark, such as a county outline or a pine, so the 30 charts read as a set.

## Ideas by category

The five categories come back every year, six days each, so the ideas are grouped by category.

### Comparisons
- Tuolumne vs. California vs. the US: median age, housing costs, broadband, veterans (slope or dot plot).
- Then and now: Sonora, Columbia and Jamestown by year (slope).
- Who owns the land? National forest, Yosemite, BLM, private (part-to-whole or waffle).
- Hetch Hetchy: the county's water, San Francisco's tap (pictogram: one drop = N people served).
- Gold Rush towns that thrived vs. towns that vanished (mosaic or small multiples).

### Distributions
- Elevation of every road, town, lake or campground, from the foothills to Tioga Pass (multiscale).
- Fire sizes over a century: many small fires, a few giants (distribution with a long tail).
- Home values across the county's towns (ridgeline or beeswarm).
- Tioga Road opening dates over the years (circular or strip plot).
- Mines in the USGS mineral database by commodity and depth (physical).

### Relationships
- Snowpack vs. river flow vs. reservoir level: the water cycle in one chart (ecosystems).
- Forest before and after the Rim Fire, and what grew back (ecosystems).
- Tourism vs. jobs: Yosemite visitors and county employment by month (correlation, with a "causation?" twist).
- Where the county's water goes: Tuolumne River → Don Pedro, Hetch Hetchy → the Bay (flow or Sankey).
- Geocaches by elevation and difficulty (last year's geocache data, local edition).

### Timeseries
- County population since 1850: the Gold Rush boom, the long quiet and the retiree wave (historical).
- Railtown and the Sierra Railway: when the lines came and went (historical).
- Snowpack and temperature over decades (global change, at the scale of home).
- A year at Tuolumne Meadows: snow, wildflowers, visitors, the road closing (seasons).
- Tree die-off in the drought years and what came after (evolution).

### Uncertainties
- Small-county noise: why a population of about 55,000 makes rates jump around, shown honestly with intervals.
- Will Tioga open by Memorial Day? A forecast fan from snowpack (modeling).
- Fire risk outlook for the county (trend with uncertainty bands).
- Dark skies over the high country: light pollution from the valley vs. the crest (space, monochrome).
- Animated fire perimeter growth (animation).

## Sponsor days

Each year a few prompts are tied to one data source (2026 had RSF, UNICEF, GHDx, FlowingData and SCMP).
For those: put Tuolumne in that source's world ("the county vs. the world"), or make an honest exception
and say so on the chart, like last year's substitutions.

## Data to look at (names, to check before use)

- **People:** US Census (decennial back to 1850, ACS), California Department of Finance estimates,
  EDD labor data, Zillow home values (used in 2026).
- **Water:** CDEC (snow courses, Don Pedro, New Melones, Hetch Hetchy), USGS stream gauges on the Tuolumne
  and Stanislaus, SFPUC reports.
- **Fire and forest:** CAL FIRE fire perimeters (FRAP), USFS aerial tree mortality surveys, Stanislaus
  National Forest.
- **Mountains and parks:** NPS visitor statistics for Yosemite, Tioga Road opening history (NPS),
  NOAA station data for Sonora.
- **History:** the California Digital Newspaper Collection (old local papers), USGS mineral resources data,
  Railtown 1897 State Historic Park.
- **Nature:** iNaturalist and eBird sightings in the county.
- **Land and terrain:** USGS elevation data, public land ownership layers.

All fetching runs on GitHub Actions (`fetch.py` per day, like 2026), since this workspace can only reach GitHub.

## Open questions for Brooks

- Which places and stories matter most to you? Favorite spots, family history, the things outsiders get wrong.
- Any personal data to fold in: photos, geocache finds, hikes, old family papers?
- One week built around water or fire, or spread across the month?
- How many days get a "go deeper" interactive version? Every day is a lot; once a week is easier to manage.
