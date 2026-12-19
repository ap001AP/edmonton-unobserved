# Edmonton, Unobserved

**Every light in Edmonton, until you look.**

[![tests](https://github.com/ap001AP/edmonton-unobserved/actions/workflows/tests.yml/badge.svg?branch=main)](https://github.com/ap001AP/edmonton-unobserved/actions/workflows/tests.yml)

**[Open the live map](https://ap001ap.github.io/edmonton-unobserved/)**

![Edmonton's power lines with drones, gremlins, demons and fireflies](images/cover.png)

Edmonton's real power lines, drawn as a quantum cloud. Until you look at a part of the city, its grid is a purple haze. Move your cursor and the haze snaps into the actual circuits underneath. You can pull the plug, watch a blackout cross the river, link twin neighbourhoods, release bots, and replay the night in January 2024 when Alberta came close to rotating outages.

The quantum side is imagined. The data underneath it is real and tested.

## What to try

| Do this | What happens |
|---|---|
| Move the cursor | Haze collapses into the real power lines near you |
| Click | A measurement ripple spreads across the city, with an organ chord when Sound is on |
| Press and hold | Pull the plug. Darkness spreads along the lines and has to find a river crossing |
| **Observe everything** | The whole map at once: overhead lines in cyan, underground in pink |
| **River slits** | The river crossings act like slits in the double-slit experiment |
| **Entangle** | Each area lights up with its most similar twin across the river |
| **Bots** | Drones, gremlins, Maxwell's demons and fireflies, each with its own rules |
| **Jan 13, 2024** | Replay the alert night, hour by hour, with Edmonton's real power use |
| **Sound** | A hum that follows the lines, with an organ score for blackouts |

Drag to move, scroll or pinch to zoom, and press **Whole map** to see everything.

## Findings

### 73% of Edmonton's mapped power lines are underground

| | Overhead | Underground |
|---|---|---|
| 5 kV | 30 km | 12 km |
| 15 kV | 1,219 km | 2,993 km |
| 25 kV | 410 km | 1,554 km |
| **Total** | **1,659 km** | **4,560 km** |

The older core of the city is mostly overhead, with a ring of underground lines around it and an underground downtown. That pattern lines up with the age of neighbourhoods, but this project has not tested that link.

### Edmonton answered the January 2024 alert

![Edmonton's power use on January 13, 2024, against a usual winter evening](images/alert-night.png)

At 6:44 p.m. on January 13, 2024, every phone in Alberta received an emergency alert asking people to cut their power use. Between the 6 p.m. and 7 p.m. hours, Edmonton's use fell **6.4%**. On a usual winter evening it falls **2.3%**. That was the largest drop of all **91 winter evenings in 2024**.

The drop came after the alert, but the alert may not explain all of it. The grid operator was also calling for voltage reductions that afternoon. No one in Alberta lost power to rotating outages that night.

### Twin neighbourhoods

The city is split into 1.5 km squares. Each square is described by its power lines: kilometres of line, share underground, share above 20 kV, and share running along the street grid. Each one is then matched to the most similar square across the river. That gives **112 pairs**, and **53 squares** have nothing similar enough across the river to be paired.

## Real or imagined

| Real | Imagined |
|---|---|
| Every power line's location, voltage, and whether it is overhead or underground | The haze, waves and pulses |
| Kilometre totals | How a blackout spreads (it follows the lines, not EPCOR's real switching) |
| The places where lines cross the river | Which neighbourhoods go dark during the alert night |
| Twin pairs, from the method above | The bots and how they behave |
| Edmonton's hourly power use and temperature on January 13, 2024 | All of the sound |
| The timeline of the alert | |

The river is traced from the gap that the river valley leaves in the power lines. It is approximate, not survey data.

## How it works

R prepares and tests the data. The page is a single HTML file that draws around 200,000 points with WebGL and reads small JSON files.

| Step | Script | What it does |
|---|---|---|
| 1 | `R/01_get_circuits.R` | Downloads EPCOR's circuit layer from Edmonton's open data portal in pages, with retries |
| 2 | `R/02_clean_circuits.R` | Splits, removes duplicate lines (even if drawn backwards), joins connected pieces and simplifies the shapes to within 5 m |
| 3 | `R/03_export_page_data.R` | Packs the lines into compact JSON and finds where they cross the river |
| 4 | `R/04_entangle_areas.R` | Describes each 1.5 km square and pairs it with its closest twin across the river |
| 5 | `R/05_build_alert_night.R` | Builds the January 13, 2024 data and compares the evening with every other winter evening |

Cleaning shrank the map from 85,494 line pieces and 977,106 points to 37,715 lines and 159,273 points, while keeping 98.6% of the length.

### Testing

`tests/testthat/` holds 81 tests. They check the functions on small made-up examples and then check the real outputs. Examples:

- Cleaning keeps every kilometre, and the exported files match the cleaned data for every voltage class.
- Every twin pair is mutual and actually crosses the river, and twins are far more alike than random pairs.
- The page's numbers for January 13 match the raw AESO and Environment Canada files.

A test also caught a wrong claim. The first version said January 13 had the largest evening drop of the whole year, but July 31 dropped more. The claim is now about winter evenings only.

GitHub runs the tests on every push. The raw data is not in the repository, so tests that need it are skipped there and run locally.

### Performance

When you pull the plug, the page works out how the darkness will spread across the whole city. That work runs in a background worker and starts the moment you press, so the map does not freeze.

## Run it yourself

1. Install R packages: `install.packages(c("sf", "ggplot2", "jsonlite", "testthat", "servr"))`
2. Download the data into `data/raw/`:
   - [Planning Area Load - Hourly - 2024](https://www.aeso.ca/market/market-and-system-reporting/data-requests/planning-area-hourly-load-and-generation/) from AESO
   - Hourly data for Edmonton Blatchford, January 2024, from [Environment Canada](https://climate.weather.gc.ca/)
   - The circuit layer is downloaded by step 1
3. From the project root, run the scripts in order, for example `source("R/01_get_circuits.R")`
4. Run the tests: `testthat::test_dir("tests/testthat")`
5. Open the page: `servr::httd("docs")`. Opening `index.html` directly will not load the data.

## Data sources

- **Power lines:** EPCOR's [Circuit Layer](https://data.edmonton.ca/dataset/Map-View-Circuit-Layer/xqd4-39pi), City of Edmonton Open Data Portal. Not a replacement for utility locates.
- **Power use:** AESO, Planning Area Load - Hourly - 2024, Edmonton planning area.
- **Temperature:** Environment and Climate Change Canada, Edmonton Blatchford hourly data.
- **January 13, 2024 timeline:** AESO news release, Alberta Emergency Alert archive, and the Market Surveillance Administrator's January and April 2024 event report.

## Built with

R (sf, ggplot2, jsonlite, testthat), WebGL, the Web Audio API and a Web Worker, with no frameworks or map services.