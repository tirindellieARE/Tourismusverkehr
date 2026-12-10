# Origin → Destination travel-time pipeline (car + PT) in R

Computes, for every trip origin outside Switzerland, the car and public-transport
travel time to the tourist's actual reported destination in Switzerland. `grenz`
(which border crossing the trip used) is carried through as a descriptive label
only -- it is not a coordinate and is not used in the routing. Output feeds a
mode-choice model.

## Layout

```
Scripts/02_travel_time/
├─ MIV/                             # car
│   ├─ 01_download.R                #   OSM extracts: merge and clip for the OSRM server
│   └─ 02_car_osrm.R                #   car times via local OSRM, one row per trip of agqpv.csv
├─ OEV/                             # public transport with r5r, one network per country (see below)
│   ├─ 00_clean_CH_gtfs.R           #   Swiss timetable: frequencies expanded (ch.freqfixed.gtfs.zip)
│   ├─ FR_CH/  01_clean_paris, 02_clean_lyon, 03_..._build_network, 04_..._route_all
│   ├─ DE_CH/  01_clean_de_gtfs, 02_..._build_network, 03_..._route_all
│   ├─ IT_CH/  00_netex_to_gtfs, 01_..._build_network, 02_..._route_all
│   └─ AT_CH/  01_clean_at_gtfs, 02_..._build_network, 03_..._route_all
├─ hesta_pasta_clean.R              # hotel data
└─ butta/                           # old and discarded scripts, kept for reference only (not documented)
Scripts/config.yml                  # ALL paths and parameters — edit here
Scripts/00_setup.R                  # packages, config, helpers (source first, always)
data/input/                         # agqpv.csv, zones_communes.gpkg, osm/, gtfs/ ...
data/r5_rail_ch_<xx>/               # the r5r network of each country (created by the build scripts)
data/output/                        # all outputs (csv/, gtfs/)
```

## Public transport (r5r): the method, common to all countries

R5 cannot build one network for the whole study area (limit 975,000 km²), so every country has its own network
(Switzerland + one country; Italy only north of 41°N) and is routed on its own. A trip is routed from the **rail
station nearest to the origin** to the **destination** (the point the tourist reported). Trips with the same
origin, destination and type (day / overnight) are routed once (a *pair*). Day trips leave between 07:00 and 10:00,
overnight trips between 07:00 and 17:00, on one representative Tuesday (`pt.departure_date`, 17 November 2026).
Per pair, r5r gives the **median** (`pt_time_min`) and the **fastest** (`pt_time_fastest_min`) time over that window.
A pair is **flagged** when its time depends on a long walk: with every walk capped at 15 minutes the fastest time
becomes more than 10 minutes slower, or no route exists. For flagged pairs the script asks r5r for the actual
itinerary (the fastest departure, tried every 5 minutes) and uses it only if its total time agrees with the matrix
time within 5 minutes. If its **first leg is a long walk (> 15 min)** to another stop, the **origin is moved**: that
stop becomes the departure station, provided it is in the origin country (or in Switzerland, within 10 km of the
origin). If its **last leg is a long walk**, the **destination is moved**: the stop where that walk begins becomes
the arrival station (`arr_station`). The pairs with a new station are routed again. Pairs that are still flagged
and pairs without any time are **left out** of the file. A Swiss station that is the nearest one but is more than
10 km from the origin is not used as first choice (the nearest station outside Switzerland is used instead). Two
more details: destinations more than 200 m from any street are moved onto the nearest street before routing, and
the itineraries of all flagged pairs are saved (`pt_ch_xx_itineraries.csv`) to be inspected.
**The times do not include getting from the origin to `dep_station`, nor from `arr_station` to the destination:**
route these two parts separately (car, walk or bus). Details of each step: header of the `*_route_all.R` scripts.

### Results per country (runs of 9–10 December 2026)

| | France | Germany | Italy | Austria |
|---|---|---|---|---|
| Survey trips routed (origins) | 3,228 (3 border regions) | 4,831 | 3,130 (north of 41°N; 36 trips further south not routed) | 899 |
| Unique pairs (day + overnight) | 2,181 (1,537 + 644) | 3,545 (1,420 + 2,125) | 1,888 (914 + 974) | 663 (334 + 329) |
| Pairs flagged (step 3) | 90 (4.1%) | 131 (3.7%) | 128 (6.8%) | 24 (3.6%) |
| Itineraries used (step 4) | 84 | 118 | 118 | 24 |
| Pairs with a moved **origin** (new departure station) | 60 | 13 | 81 | 11 |
| Pairs with a moved **destination** (new arrival station) | 18 | 55 | 37 | 14 |
| Destinations moved onto a street | 0 | 8 | 4 | 0 |
| Pairs still flagged after the new routing (left out) | 16 | 68 | 17 | 2 |
| **Trips with a time** (left out) | **3,188** (40, 1.2%) | **4,583** (248, 5.1%) | **3,043** (87, 2.8%) | **871** (28, 3.1%) |
| – day trips / overnight trips | 2,416 / 772 | 2,266 / 2,317 | 1,589 / 1,454 | 465 / 406 |
| **Mean median time, day trips** (hours) | 2.44 | 2.54 | 3.29 | 2.10 |
| **Mean median time, overnight trips** (hours) | 4.14 | 5.72 | 4.99 | 6.18 |
| Median of the median time, day / overnight (h) | 1.90 / 3.98 | 1.65 / 5.55 | 2.65 / 5.07 | 1.48 / 5.70 |
| Mean fastest time, day / overnight (h) | 1.87 / 3.22 | 2.13 / 5.01 | 2.62 / 4.06 | 1.62 / 5.24 |
| 90th percentile, day / overnight (h) | 5.1 / 6.6 | 5.7 / 9.5 | 6.3 / 7.9 | 3.9 / 11.0 |
| Longest time (h) | 13.7 | 15.3 | 15.3 | 14.7 |
| Distance origin → departure station, median (km) | 1.2 | 0.6 | 1.4 | 1.9 |
| Trips with a departure station more than 10 km from the origin | 221 | 133 | 213 | 64 |
| Network: area / build time | not noted / 1 h 12 min | 712,000 km² / 3 h 14 min | 711,000 km² / 1 h 20 min | 303,000 km² / 31 min |
| Routing time | 38 min | 150 min | 43 min | 17 min |
| Timetables | SNCF national, Paris, Lyon, Dijon | DE (trains everywhere, buses within 50 km of CH) | Trenitalia (from NeTEx) + Trenord | OeBB (almost only trains) |

Output files: `data/output/csv/pt_ch_{fr,de,it,at}_times.csv` (one row per routed trip, key `orig_row_index`) and
`pt_ch_{fr,de,it,at}_itineraries.csv` (legs of the flagged pairs).

**Reading the table**
- "Mean median time" is the mean over trips of the median time of the departure window. Times start at the departure
  station: the access to it is not included, so country times are not comparable if the stations are far from the
  origins (see the distance rows).
- **The Italian and French files were made before the 10 km Swiss-station rule, and the German one before the
  extension of step 5 to nearby Swiss stations; the Austrian file already follows both rules.** In Italy 176 of the
  3,043 trips start at a Swiss station (about 110 of them more than 10 km from the origin: Livigno, Aosta valley,
  Bormio, Val Venosta), in France the rule would replace 37 pairs. Rerun Italy and France to apply the rules.
- The Italian and Austrian timetables have no regional buses (Austria: no city transport either), so trips from
  places without a train station are often left out or start with a long first walk. In Austria,
  23 of the 28 left-out trips come from origins more than 200 km from Switzerland.
- In every country except Austria some itineraries are not used (France 6, Germany 13, Italy 10, Austria 0): most are
  5–50 minutes faster than the matrix time for the same pair, a few are walk-only (border towns). The pair stays flagged.
- Walks to a heritage or mountain railway station can be picked as "nearest station" (Germany, Italy), giving long
  first walks.

### Networks and what was learned

| | France | Germany | Italy | Austria |
|---|---|---|---|---|
| Scripts | `FR_CH/03_…build_network.R` | `DE_CH/02_…build_network.R` | `IT_CH/01_…build_network.R` | `AT_CH/02_…build_network.R` |
| Map in the network | 3.0 GB | 5.9 GB | 2.9 GB | 1.3 GB |
| Public transport stops | about 87,000 | about 103,000 | about 71,000 | 3,175 Austrian (plus the Swiss ones) |
| Area | not noted | 712,000 km² | 711,000 km² | 303,000 km² |
| Built on | 11 Nov 2026 | 8 Dec 2026 | 9 Dec 2026 | 10 Dec 2026 |
| Build time (r5r only) | 1 h 12 min (from file times) | 3 h 14 min (+3 min clipping) | 1 h 20 min (+4 min merging, clipping) | 31 min (+1.5 min) |
| `network.dat` | 4.9 GB | 6.9 GB | 4.3 GB | 3.4 GB |

Measured on the model machine (32 threads, `java_max_mem` 150 GB). A network is only built again after changing the
timetables, the trips or the area.

- **Area limit (975,000 km²).** France is cut to the three regions that border Switzerland plus Île-de-France (Paris, where
  many trips change trains); Italy to origins north of 41°N (`oev_ch_it.min_origin_lat`); Germany and Austria are complete.
- **Germany: memory.** The first build with all German bus stops (434,500) ran out of Java memory after 3 h 40 min while
  r5r still reported success. Buses are now kept only within 50 km of Switzerland (`BUS_KM` in `DE_CH/01_clean_de_gtfs.R`)
  and the build script stops if `network.dat` is missing.
- **Italy: no usable GTFS.** The Trenitalia timetable only exists as NeTEx (22,844 trips). `IT_CH/00_netex_to_gtfs.R` converts
  it and merges Trenord (GTFS) into `it.gtfs.zip` (31,314 trips). Two Casalnuovo stops had wrong coordinates (fixed in the
  script). The feed has no regional buses.
- **Austria: feed in a subfolder.** r5r cannot read a GTFS zip whose files sit in a subfolder, and `shapes.txt` is 670 MB:
  `AT_CH/01_clean_at_gtfs.R` re-zips only what r5r needs (1 MB). The feed is almost only OeBB trains.
- **Swiss timetable.** Frequency-based trips are expanded into explicit stop times (`OEV/00_clean_CH_gtfs.R`): r5r's
  itinerary function refuses networks with a `frequencies` table. Taxi routes (`route_type` 1500) are removed (not
  supported by R5).
- **Walks decide the results.** The matrix time often starts with a walk of an hour or more from a far station. The method
  above (flag, read the itinerary, move the station, route again) deals with this instead of a fixed walk cap.
- **Swiss stations as start.** The nearest station can be in Switzerland (Livigno, Aosta valley, Bormio, Val Venosta; in France
  37 pairs). Since 10 December a Swiss station is only the first choice within 10 km of the origin, and a long first walk may
  end at a Swiss station within 10 km.
- **Itinerary vs matrix.** r5r sometimes gives an itinerary 5–50 minutes faster than the matrix time for the same departure.
  Such pairs stay flagged and are left out; the reason is not known.

### Run order (PT)

Each country: clean the timetable (where there is a `01_clean_*`), build the network once, then route. Run the build
and routing scripts in a **fresh R session** (the Java heap, `java_max_mem` in `config.yml`, must be set before r5r
loads). Swiss timetable first: `OEV/00_clean_CH_gtfs.R`. Example Austria:

```r
source("Scripts/02_travel_time/OEV/AT_CH/01_clean_at_gtfs.R")             # → data/output/gtfs/at.gtfs.clean.zip
source("Scripts/02_travel_time/OEV/AT_CH/02_pt_r5r_ch_at_build_network.R") # → data/r5_rail_ch_at/ (once)
source("Scripts/02_travel_time/OEV/AT_CH/03_pt_r5r_ch_at_route_all.R")     # → pt_ch_at_times.csv
```

The routing scripts save checkpoints (Germany, Italy, Austria) and continue where they stopped if run again.


## Car (OSRM)

Local OSRM server through the R package `osrm.backend` (no Docker on this machine). `02_car_osrm.R` reads the survey file
`agqpv.csv` (the same file as the PT routing), routes every unique origin/destination pair one at a time (`osrmRoute()`),
and writes `data/output/csv/car_times.csv`: one row per trip, key `orig_row_index` (as in `pt_ch_xx_times.csv`), with
`car_time_min` and `car_dist_km`. The results of the earlier run (before origins and destinations were corrected) are in
`data/output/butta/`.

Notes for a many-to-many (`/table`) query, in case one is built again (e.g. every origin to every zone centroid): this server
caps the table at 10,000 cells (src × dst), and a request with more than about 2,200–2,400 coordinates (src + dst) dies
without an error message. Both limits apply at once; a balanced split (e.g. 30 origins × 330 destinations) is about 4× faster
per cell than a skewed one. Re-measure these if the OSRM binary or host changes.
Two bugs were fixed: the server process dies with its parent R session (start it from a script that blocks, as a detached
process), and `osrmRoute()` in `osrm` 5.0.0 returns a named vector (`r["duration"]`), not a list.

### Car: run order

Set the working directory to the project root, then from an R session **inside your activated conda `r5`
env**:

```r
source("Scripts/02_travel_time/MIV/01_download.R")   # → data/input/osm/network.osm.pbf for OSRM (only if it has to be made again)
# start the OSRM server (see 02_car_osrm.R header) in a separate terminal
source("Scripts/02_travel_time/MIV/02_car_osrm.R")   # → data/output/csv/car_times.csv
```

## Prerequisites

- Conda env `r5` with: r5py's R cousin **r5r**, **sf**, **dplyr**, **readr**,
  **osrm**, plus **openjdk 21** and the **osmium-tool** CLI.
  (r5r is needed for the PT scripts in `OEV/`.)
- **OSRM server** for the car step — Docker image is simplest if Docker is
  available (see `02_car_osrm.R` header); otherwise the R package
  **osrm.backend** downloads real OSRM binaries and runs the server without
  Docker or a compiler. Either way, leave the server running before `02_car_osrm.R`.
- Some **GTFS feeds require manual download** (FR/IT/AT). Put the zips in
  `data/input/gtfs/` (the Italian one is made by `OEV/IT_CH/00_netex_to_gtfs.R`).

## Reproducibility

`data/osm/` and `data/gtfs/` hold the exact input snapshots used. Archive these
alongside the scripts — Geofabrik and the GTFS portals serve *latest* data, so
pinning URLs is not enough; pin the files.

## Caching behaviour

Every step in `01_download.R` (each country extract, `merged.osm.pbf`,
`network.osm.pbf`) only checks whether its output file already
exists locally — it never checks whether the remote source has changed, and
there's no re-fetch/rebuild-on-change logic anywhere in the script. Re-running
after a partial run resumes where it left off; re-running after a full run
does nothing.

**Gotcha:** `network.osm.pbf` is clipped to a bounding box computed from
`agqpv.csv` *at the moment `01_download.R` runs*. If `agqpv.csv`
changes afterward (different origins or destinations), the bbox
is **not** recomputed — `network.osm.pbf` keeps whatever extent it was built
with, silently. To force a rebuild (new bbox, or to pick up newer upstream
OSM data), manually delete the relevant file(s) in `data/input/osm/` (and the OSRM files
`network.osrm.*`) before re-running — the script has no flag or check to force
this itself.

## Known limitations (document these in your methodology)

1. **`02_car_osrm.R` and the PT routing scripts route to respondents' actual reported
   destination coordinate**, not a zone centroid (verified: median ~63km
   from the corresponding border crossing, not the same point). Car and PT
   both use the same destination point, so the modal comparison stays
   consistent.
2. **`grenz` is a label, not a coordinate.** Some `grenz` values are
   aggregate "Gruppe" catchments covering several nearby crossings, so
   grouping/reporting by `grenz` mixes those together -- but this has no
   effect on the routing itself, which always uses the tourist's own
   reported destination coordinate.
3. **Italian and Austrian timetables are incomplete** (no regional buses); PT times may be
   missing or overstated where feeds are thin. Trips without a reliable PT time are not in
   the output file (they are not written as `NA`).
4. **Car routing is free-flow** (OSRM has no congestion layer) — consistent
   with the off-peak PT assumption, but not peak-hour realistic.
5. **PT time is the median over a 3-hour (day) or 10-hour (overnight) morning window** on one representative
   weekday; long international trips are sensitive to this choice.
