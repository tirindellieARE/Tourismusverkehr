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

- Each country is routed separately because of r5r implicit limits (max study area is 975,000 km²)
- A trip is routed from the origin station to the destination coordinates
- Day trips leave between 07:00 and 10:00 and overnight trips between 07:00 and 17:00

**The routing steps**

1. every unique pair is routed once with travel_time_matrix function in r5r, all limits relaxed
2. it is then routed a second time with walking time capped at 15'
3. the difference in travel time between the two matrices is computed and cases whose difference is above 10' (or without a route when walking is capped) are flagged
4. for these flagged trips the precise itinerary is computed
5. mostly three cases are the cause of this difference: 
  - first long walking leg to a different first station --> assign station the first PT leg starts from as origin station 
  - transfer walking leg --> add GTFS data of city transport (only Lion and Paris fall in this category)
  - long walk to destination --> assign last stop as destination **to reevaluate, maybe just leave it as it is to take inaccessibility into account** 
6. travel_time_matrix is rerun for paris whose origin/destination have been changed or with long tranfer walk. All other pairs are left out (really few and not worth investigating further)

N.B. 

- for origins close to the border, a new starting station in CH is only taken if it is within 10km from the origin --> **to review**
- The times do not include getting from the origin to `dep_station`, nor from `arr_station` to the destination for pairs with last long walk

### Results per country (runs of 9–10 December 2026)

| | France | Germany | Italy | Austria |
|---|---|---|---|---|
| Survey trips routed (origins) | 3,228 (3 border regions) | 4,831 | 3,130 (north of 41°N; 36 trips further south not routed) | 899 |
| Unique pairs (day + overnight) | 2,181 (1,537 + 644) | 3,545 (1,420 + 2,125) | 1,888 (914 + 974) | 663 (334 + 329) |
| Pairs flagged (step 3) | 91 (4.2%) | 131 (3.7%) | 128 (6.8%) | 24 (3.6%) |
| Itineraries used (step 4) | 85 | 118 | 118 | 24 |
| Pairs with a moved **origin** (new departure station) | 64 | 13 | 86 | 11 |
| Pairs with a moved **destination** (new arrival station) | 18 | 55 | 37 | 14 |
| Destinations moved onto a street | 0 | 8 | 4 | 0 |
| Pairs still flagged after the new routing (left out) | 13 | 68 | 12 | 2 |
| **Trips with a time** (left out) | **3,193** (35, 1.1%) | **4,583** (248, 5.1%) | **3,010** (120, 3.8%) | **871** (28, 3.1%) |
| – day trips / overnight trips | 2,421 / 772 | 2,266 / 2,317 | 1,564 / 1,446 | 465 / 406 |
| **Mean median time, day trips** (hours) | 2.44 | 2.54 | 3.37 | 2.10 |
| **Mean median time, overnight trips** (hours) | 4.15 | 5.72 | 5.06 | 6.18 |
| Median of the median time, day / overnight (h) | 1.90 / 3.98 | 1.65 / 5.55 | 2.67 / 5.13 | 1.48 / 5.70 |
| Mean fastest time, day / overnight (h) | 1.87 / 3.23 | 2.13 / 5.01 | 2.69 / 4.13 | 1.62 / 5.24 |
| 90th percentile, day / overnight (h) | 5.1 / 6.6 | 5.7 / 9.5 | 6.4 / 8.0 | 3.9 / 11.0 |
| Longest time (h) | 13.7 | 15.3 | 15.3 | 14.7 |
| Distance origin → departure station, median (km) | 1.2 | 0.6 | 1.4 | 1.9 |
| Trips with a departure station more than 10 km from the origin (share of the trips with a time) | 221 (6.9%) | 133 (2.9%) | 175 (5.8%) | 64 (7.3%) |
| Network: area / build time | not noted / 1 h 12 min | 712,000 km² / 3 h 14 min | 711,000 km² / 1 h 20 min | 303,000 km² / 31 min |
| Routing time | 48 min | 150 min | 50 min | 17 min |
| Timetables | SNCF national, Paris, Lyon, Dijon | DE (trains everywhere, buses within 50 km of CH) | Trenitalia (from NeTEx) + Trenord | OeBB (almost only trains) |


**Check again**

- In every country except Austria some itineraries are not used (France 6, Germany 13, Italy 10, Austria 0): most are 5–50 minutes faster than the matrix time for the same pair, a few are walk-only (border towns). The pair stays flagged.
- Walks to a heritage or mountain railway station can be picked as "nearest station" (Germany, Italy), giving long first walks.

### Networks and what was learned

| | France | Germany | Italy | Austria |
|---|---|---|---|---|
| Scripts | `FR_CH/03_…build_network.R` | `DE_CH/02_…build_network.R` | `IT_CH/01_…build_network.R` | `AT_CH/02_…build_network.R` |
| Map in the network | 3.0 GB | 5.9 GB | 2.9 GB | 1.3 GB |
| Public transport stops | about 87,000 | about 103,000 | about 71,000 | 3,175 Austrian (plus the Swiss ones) |
| Area | not noted | 712,000 km² | 711,000 km² | 303,000 km² |
| Built on | 11 Nov 2026 | 8 Dec 2026 | 9 Dec 2026 | 10 Dec 2026 |
| Build time (r5r only) | 1 h 12 min (from file times) | 3 h 14 min (+3 min clipping) | 1 h 20 min (+4 min merging, clipping) | 31 min (+1.5 min) |
| Routing time, all trips (7 steps) | 48 min | 2 h 30 min | 50 min | 17 min |
| `network.dat` | 4.9 GB | 6.9 GB | 4.3 GB | 3.4 GB |


**NB**
- Area limit (975,000 km²). France is cut to the three regions that border Switzerland plus Île-de-France (Paris, where
  many trips change trains); Italy to origins north of 41°N (`oev_ch_it.min_origin_lat`); Germany and Austria are complete.
- Germany: Buses are kept only within 50 km of Switzerland --> **eventually try with no buses to see if anything changes (to cut computation time)**


## Car (OSRM)

Local OSRM server through the R package `osrm.backend` (no Docker on this machine). `02_car_osrm.R` reads the survey file
`agqpv.csv` (the same file as the PT routing), routes every unique origin/destination pair one at a time (`osrmRoute()`),
and writes `data/output/csv/car_times.csv`: one row per trip, key `orig_row_index` (as in `pt_ch_xx_times.csv`), with
`car_time_min` and `car_dist_km`. **Run of 10 December 2026: 12,879 trips (8,401 pairs), all with a route, 2.8 minutes; median 1.7 h and 123 km.**

Notes for a many-to-many (`/table`) query, in case one is built again (e.g. every origin to every zone centroid): this server
caps the table at 10,000 cells (src × dst), and a request with more than about 2,200–2,400 coordinates (src + dst) dies
without an error message. Both limits apply at once; a balanced split (e.g. 30 origins × 330 destinations) is about 4× faster
per cell than a skewed one. Re-measure these if the OSRM binary or host changes.
Two bugs were fixed: the server process dies with its parent R session (start it from a script that blocks, as a detached
process), and `osrmRoute()` in `osrm` 5.0.0 returns a named vector (`r["duration"]`), not a list.
The road graph (`data/input/osm/network.osrm.*`, built in August) can only be read by `osrm-routed` v26.8.0 (in the `osrm.backend` cache); the newer v26.11.0 fails with "Datatype size does not match file size". Start the server with v26.8.0 or build the graph again.



## Prerequisites

- Conda env `r5` with: r5py's R cousin **r5r**, **sf**, **dplyr**, **readr**,
  **osrm**, plus **openjdk 21** and the **osmium-tool** CLI.
  (r5r is needed for the PT scripts in `OEV/`.)
- **OSRM server** for the car step — Docker image is simplest if Docker is
  available (not our case); otherwise the R package
  **osrm.backend** downloads real OSRM binaries and runs the server without
  Docker or a compiler. Either way, leave the server running before `02_car_osrm.R`.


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

1. **PT time is the median over a 3-hour (day) or 10-hour (overnight) morning window** on one representative
   weekday; long international trips are sensitive to this choice.
