# Ontario schools: one page per school

A website with one page per Ontario school and one per school board. A page brings together what EQAO's open data and the Ministry of
Education's open data say about the school, organized by question rather than by source, with figures where a comparison or a shape is the
point and tables where exact numbers are.

The site is a demonstration of the R package [OnSchools](https://OnSchools.data.Locklin.science/) and depends on it: its school
data comes from OnSchools's tables, and it needs the package to build (`Remotes:` in `DESCRIPTION`). Its code shows how to use
OnSchools in a real project. The package's code is at [JasonLocklin/OnSchools](https://github.com/JasonLocklin/OnSchools).

## Who it is for

Each school's own community: its students, staff and parents, who want to know about their school, who its students are
and how they are doing. Staff use it to apply for grants (they need the demographics, exactly, with year and source). Principals use it for program
planning, and parent councils to understand their community. The site informs. By design, it never ranks, never favours comparing schools,
and never punishes or embarrasses a school. So:

- **One school per page, and no school beside another.** No rankings, league tables, "similar schools", neighbours, or lists ordered by
  results. The index is ordered by name. The board and Ontario appear only as context for the school's own figures.
- **Who the students are comes before how they did,** and with the same weight.
- **Neutral wording and colour.** No red, no warning signs, no "below", "failing" or "worst". A change is a number with its sign, never
  coloured. Levels and answers use the same calm palette throughout.
- **Context that prevents a wrong reading.** The number of students next to every share, and a plain note where a group is small (EQAO's
  percentages move by many points from year to year in a small school). Where EQAO withholds a value, the page explains "Not reported".
- **Usable as evidence.** Every value shown can be read as a number in a table (not only from a figure), with its school year and source,
  so it can be quoted in a grant application or a plan.
- A future feature (the map, a search) follows the same rules: it finds a school, it never colours or orders schools by results.

## Accessibility (WCAG 2.2 AA)

Quarto's axe-core run checks the pages (`quarto render --profile a11y`, `_quarto-a11y.yml`). The published site does not carry axe-core.
axe cannot look inside a figure, so the figures follow their own rules (`R/figures.R`):

- **Alt text with the values.** Each figure function writes a text alternative giving everything the figure shows, numbers included
  (`labs(alt = )`). knitr takes a figure's alt attribute only from `fig.alt`. So pages show figures with `show_figure()`, and the plot
  hook set by `use_alt_text()` gives each figure its own. A new figure must be shown with `show_figure()`.
- **Contrast.** Lines and points at least 3:1 against white (board `#5B88AE`, Ontario `#8A8A8A`). A value written on a fill is dark or
  white, whichever contrasts more (`ink()`), at least 4.5:1.
- **Not colour alone.** Each line has its own point shape, bars carry their values, and the maps' pins have a list beside them.
- Tables have headers for every cell (the school's facts: row headers and a column heading).

## Finding a school

The home page (`index.qmd`) shows the boards on a map of Ontario (R's `mapgl`, MapLibre, on our own tiles: see below) and in a list by system. A board's page
(`_board.qmd`, one stub per board in `boards/`) shows its schools on a map of the board and in a list by level and name. A pin's popup
links to the board's or the school's page. Schools are named without their number, and no list or pin is ordered or coloured by results.

- **Board areas** are the Ministry's school board boundaries from Ontario GeoHub
  ([School Board Boundaries](https://geohub.lio.gov.on.ca/datasets/601abb68588c4a258c23a12c911f18f9), Open Government Licence – Ontario). `prepare_board_shapes.R` reads the four systems' shapefiles in `SchoolBoardBoundaries.zip` (downloaded by hand) into `board_shapes.geojson`: simplified to 100 m, islands under 1 km² dropped. Boards of different
  systems overlap. Three northern boards are not in the file (James Bay Lowlands, Moose Factory Island, Moosonee): their pages show the
  schools only. The province's map simplifies them again to 1 km.
- **A board's pin** is its head office, from the boundary file. Its pop-up names the city. The source cuts city names at 14
  characters, and `prepare_board_shapes.R` restores the three it cuts or misspells. The three boards without a boundary keep the middle
  of their schools. Pins closer than 6 km (two Toronto boards' head offices are 1.5 km apart) are spread on a ring of 6 km, and schools at the
  same place on a ring of 120 m.
- `make_pages.R` computes all this once into `_selector.rds` (R/boards.R), and the pages only read it.
- **The base map is our own:** Protomaps' daily OpenStreetMap build cut to Ontario, one PMTiles file that the web server serves at
  `/tiles/ontario.pmtiles` (the browser reads it by byte ranges). The style is written in R (`R/basemap.R`): Protomaps' minimal "white"
  flavour, roads a shade darker, no labels. To refresh the tiles (every few months), with go-pmtiles (the newest build's name is in
  `https://build-metadata.protomaps.dev/builds.json`):
  `pmtiles extract https://build.protomaps.com/<yyyymmdd>.pmtiles ontario.pmtiles --bbox=-95.2,41.6,-74.3,56.9 --maxzoom=12`, then
  `prepare_tiles.py` (only what the maps draw).

## A page

| Section | What | Form |
|---|---|---|
| The school | level, grades, system, enrolment, French programs, Specialist High Skills Major programs (2025-26), licensed child care in the building (only when present), board (linked to its page), address, phone, website; a map of the streets around it, the main streets named | table; figure (ggplot2 map, OpenStreetMap) |
| Achievement | the share at the provincial standard, every year of the open data, school with its board and the province, a panel per subject | figure (lines, the latest value written) |
| The latest results | the latest year, its change over one and three years, the board and the province | table |
| Achievement levels | the latest year's levels, school and province, the shares above and beneath the standard beside its line | figure (stacked columns) |
| The students | the students enrolled each year since 2011-12 and by grade (2024-25); the Ministry's demographics, the table with every year of the 2021 Census (2022-23 on); who wrote each EQAO test (EQAO's open data: first language; Grades 9 and 10 also language learners and special education), beside the province | figures (a line; columns; dots per row) beside tables of the exact values |
| What students say | the questionnaire by theme (agree, not sure, disagree), technology and language at home, and, collapsed, each question's share agreeing every year since 2021-22 | figures (stacked bars; dots per row) |
| Using this data | the school's pages at EQAO and the Ministry (links only), the sources and tools in APA style, how to save a chart, rights (the site's text and charts are CC BY-NC 4.0). One file, `_sources.qmd`, is on every page (home, boards, schools), after the page's own sources in `page_sources` (a school's: its pages at the publishers; home and boards: the board boundaries) | fold-out |
| The school board | its schools, students and French programs, credits and graduation with the province; written once per board and included as text | table |

## Files

| File | What it does |
|---|---|
| `_school.qmd` | the page: every school's stub includes it with its own `params$school` |
| `R/data.R` | one function per kind of data, each a tidy tibble from the catalog |
| `R/figures.R` | one function per figure (ggplot2), and the look they share (`theme_site()`) |
| `_brand.yml`, `R/brand.R` | every colour of the site, by name (brand.yml): Quarto reads it for the pages (over the Lux theme), `R/brand.R` for the figures and maps (`brand_colour("school")`) |
| `make_pages.R` | the stubs (`schools/<number>.qmd`, `boards/<number>.qmd`) and `_selector.rds`, from a CSV of schools |
| `about.qmd` | the About page: who the site is for, how to read the numbers, the data and the code |
| `index.qmd`, `_board.qmd`, `R/boards.R` | the school selector: the boards, then a board's schools, on a map and in a list |
| `_compress.R` | after a render (`just render`): `.br` and `.gz` copies for the web server. Keep both: the server sends one per request, Brotli to browsers over HTTPS (15 to 20% smaller than gzip), gzip to the rest. The extra copies cost disk only |
| `_quarto.yml` | the website: navbar, figures as SVG files (`dev: svglite`), no smart punctuation |
| `favicon.svg` | the site's icon, a computer: [svgrepo.com/svg/477108](https://www.svgrepo.com/svg/477108/computer), by Jack Liu, public domain (svgrepo's PD licence). The uploader's comment and fixed size removed |
| `favicon_alternative.svg` | an alternative icon, not used: [svgrepo.com/svg/165321](https://www.svgrepo.com/svg/165321/computer), SVG Repo License (no attribution required), cleaned the same way |

Figures are drawn with 14-point text (`theme_site()`), one subject per figure. A grade's subjects sit in a Quarto layout div
(`::: {layout-ncol=3}`): side by side on a wide screen, and stacked below 768 pixels (Quarto's own CSS). So labels stay readable on a phone
(checked at 390 pixels wide, 2026-11-28). Keep both when adding a figure. To change a figure, change its function in `R/figures.R`. To add a
section, add its data function to `R/data.R` and a chunk to `_school.qmd`. Plotting is ggplot2 only, and there is no hand-written JavaScript: the selector maps are R's `mapgl`.

## Building

You need R, Quarto, [just](https://just.systems) and the packages in `DESCRIPTION`
(`pak::local_install_deps()`). The pages read OnSchools's latest downloaded data release:

```sh
Rscript -e 'OnSchools::onschools_download()'
just build sample_schools.csv   # the whole site for the schools in a CSV (school_number, school_name), in _site/
```

`just build` runs three steps, which you can also run alone:

```sh
just pages sample_schools.csv   # the pages of the schools in the list, their boards' pages
just build-objects              # every block of every school page, into objects/
just render                     # the site, from the blocks as they are
```

A school page is made of blocks: a table, a group of figures or a paragraph. Each script in `blocks/` makes the blocks of one part of
the page (`results.R`: the EQAO results), with the helpers only that part uses (the code they share is in `R/block_setup.R`;
the code every script and page shares, in `R/setup.R`), and saves each block of each school as
`objects/<school number>/<block>.rds`. The page (`_school.qmd`) only puts the blocks back, so it renders in a few seconds. So:

- To change one part of the page, open its script. Source it (RStudio's Source button): it builds its blocks for the example school,
  771686 (it has every part of the page).
- To see that school's page, render `_school.qmd` itself (RStudio's Render button): its parameters default to the example school.
  `_board.qmd` defaults to its board (it needs `just pages` once). Change the page's layout or wording there; the blocks stay as they
  are. `just page 771686` renders the school's page as the site shows it.
- `just build-objects results` rebuilds the blocks of one script for every school page; `just build-objects results sample` only
  for the 20 schools of `sample_schools.csv`, `just build-objects results 771686` for one school. `just build-objects` runs every script at
  once, one R process each.

The local maps of a school page need OpenStreetMap's roads, water and parks around it: `just osm <ontario-latest.osm.pbf>` reduces
Geofabrik's Ontario extract (<https://download.geofabrik.de/north-america/canada/ontario-latest.osm.pbf>, about 1 GB) to
`osm/ontario_layers.gpkg` (or set `SCHOOL_SITE_OSM` to the file for `blocks/map.R`). Without it, the pages have no local map. The board areas
(`board_shapes.geojson`) are in the repository, and `just boards SchoolBoardBoundaries.zip` makes them again from a new download.

## What the pages may use

Open data only: no value that only EQAO's or the Ministry's web pages show. The board's and province's demographic averages are
OnSchools's own (the schools' shares weighted by enrolment, the `board_percent` and `province_percent` on each school's row). They are within 0.35
points of the province's published values.

## Licence

The site's text, tables and charts: [CC BY-NC 4.0](LICENSE.md). The data: Open Government Licence – Ontario (EQAO and the Ministry of
Education, as OnSchools credits them). The maps: © OpenStreetMap contributors (ODbL). This site is neither affiliated nor associated with
EQAO or the Ontario Ministry of Education, and is not approved, endorsed or sponsored by them.

Attestation: LLMs were used in the development of this project. It is not AI-free code.
