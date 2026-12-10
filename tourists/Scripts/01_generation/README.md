# 01_generation: from the raw survey to `agqpv.csv`

Turns the raw border survey (AGQPV, year in `config.yml`: `generation.survey_year`, now 2015) into the trip table used by the travel-time scripts.
Run in order, from the project root. Paths and parameters are in `Scripts/config.yml`
(`generation:` block). Input folders: `data/input/csv`, `data/input/gpkg`. Output folder: `data/output/csv`.

```
raw survey -> 01 -> agqpv_clean.csv -> 03 -> agqpv_clean_destinations.csv -> 04 -> agqpv_clean_origins.csv -> 05 -> agqpv.csv
                                 02 (only for a new survey year) -> geonames_snapshots.yml, read by 03 and 04
```

Helper files: `geonames_snapshots.yml` (survey year → GeoNames dump date) and `geonames_paths.R` (finds the dump files of the survey year; used by 02, 03 and 04).

## 01_agqpv_clean.R: clean the survey
| | |
|---|---|
| **Input** | • `Finale_Auswertungsdatenbank_AGQPV2015_V2.csv` (raw survey) |
| **Output** | • `agqpv_clean.csv` (12,920 trips) |

**Steps**

1. Keep leisure trips (`FAHRTZWECK == 5`) with destination in Switzerland that did not start in Switzerland
   (`STARTORTLANDISO != "CH"`) and whose residents do not live in Switzerland (`WOHNORTLAND != 1`; code in
   `config.yml`, `filter.exclude_residence_country`).

2. Select and rename the columns (origin, destination, residence country as `residence_country`, nights, weight,
   GeoNames ID of the destination, origin place name and GeoNames ID as `origin_place`, `origin_geonameid`).

3. Drop trips without origin or destination coordinates.

4. Add the border mode label.

## 02_find_geonames_dump.R: find the GeoNames dump of the survey (start by hand, once per survey)
| | |
|---|---|
| **Input** | • `agqpv_clean.csv`<br>• `survey_year` in `config.yml`<br>• web archive (web.archive.org), only for a new year |
| **Output** | • `geonames_snapshots.yml` (one more line: survey year → dump date)<br>• `geonames_CH_<date>/` and `geonames_foreign_<date>/` in `data/input/csv` |

**Why.** The survey stored GeoNames IDs and coordinates, and GeoNames only publishes its current dump. Scripts 03 and 04 need the dump of the survey's date.

1. If the survey year is already in `geonames_snapshots.yml` (2015 → 2013-05-06), the script says so and stops.
2. Otherwise it looks in the web archive for copies of the Swiss, German, French, Italian and Austrian dumps, from the survey year back four years (`geonames_search` in `config.yml`).
3. It downloads each candidate date and tests it on the survey: at least 95% of the IDs found, and at least 95% of the matched points within 100 m, for destinations and origins.
4. The passing candidate with the best coordinate agreement is kept and recorded in `geonames_snapshots.yml`; the other downloads are deleted. If none passes, nothing is changed.

## 03_destination_assignment.R: fix and re-assign the destinations
| | |
|---|---|
| **Input** | • `agqpv_clean.csv`<br>• `geonames_CH_<date>/CH.txt` (GeoNames dump of the survey year, see `geonames_snapshots.yml`)<br>• `hesta_pasta_clean.csv` (hotels: LV95 coordinates, arrivals, nights)<br>• `communes.gpkg`<br>• `districts_swissboundaries3d.gpkg` (swissBOUNDARIES3D 2026-01) |
| **Output** | • `agqpv_clean_destinations.csv` (same trips as `agqpv_clean.csv`, new destination) |

**Why.** Many survey destinations are not a real place: the survey geocoded them to a GeoNames record of
a canton (ADM1), district (ADM2) or commune (ADM3), whose point is arbitrary (e.g. the Neuchâtel point lies
in the lake).

- **68.3%** of trips keep their survey destination, because it is already a specific place. GeoNames feature codes
  kept as they are: `PPL` (populated place), `PPLA`, `PPLA2`, `PPLA3` (seat of a first/second/third-order division),
  `PPLX` (section of a populated place), `PPLL` (populated locality), `AIRP` (airport, except the case below), `ADMD`
  (administrative division, 1 trip).
- **30.4%** have a canton, district or commune record. *Note:* trips to cities that share
  their name with their canton largely fall in the canton category (all trips written as Geneva, Lucerne or Bern,
  nearly all for St. Gallen, Neuchâtel or Fribourg, about 6 in 10 for Zurich excluding the airport; not Basel,
  which is recorded as a city). These observations cannot be dropped without biasing the sample.
- **1.2%** are Zurich airport trips written only "Zürich" or left empty; they are treated as a commune record
  (step 3).

**Steps**

1. Match each destination to the GeoNames dump by ID; add the meaning of the feature code; check that the
   survey coordinate agrees with the dump (98.5% within 100 m). The script stops if fewer than 95% of the IDs are found or fewer than 95% of the matched points lie within 100 m (`geonames` in `config.yml`): wrong dump.

2. Put every hotel in its commune, district and canton (polygons). Cantons without district polygons
   (GE, BS, NE, ZG, UR, NW, OW, AI, GL) use the whole canton as district.

3. **Remapping rule** for trips on an ADM record:
   - *Commune (ADM3)*: all trips go to the hotel with the most arrivals in the commune.
   - *Canton / district (ADM1, ADM2)*: the trips are spread over the communes of the unit in proportion to
     their arrivals (commune share = its hotel arrivals / arrivals of the unit); each commune passes its share
     to its biggest hotel. Communes below 1% are pooled onto the biggest hotel of the biggest of them.
   - *Commune without any hotel*: the closest hotel (straight line from the commune point).
   - *Airport record with an empty or city-only name* (156 trips, all Zurich): treated as a commune record of the
     city. If the name says airport or adds the airport's name, the trip stays at the airport.

4. **Random draw**: each trip gets one hotel, drawn with the shares as probabilities. Every place has its own seed
   (`seed` in `config.yml` + a number computed from the place), so the result is reproducible and does not
   change when other places change.

5. Add the commune of the new destination (`dest_commune_nr`, `dest_commune`, `dest_canton`).

**Columns added to the trips.** `dest_hotel_id`, `dest_hotel_name`, `dest_lat/dest_long` (new destination),
`dest_lat_orig/dest_long_orig` (original), `dest_snap` (what happened: random draw / closest hotel / city
hotel for an airport record / unchanged and why), `dest_commune_nr`, `dest_commune`, `dest_canton`. Trips that are not on an ADM record
(towns, villages, named airports) are unchanged.

## 04_origin_assignment.R: check and correct the origins
| | |
|---|---|
| **Input** | • `agqpv_clean_destinations.csv`<br>• `geonames_foreign_<date>/{DE,FR,IT,AT}.txt` (GeoNames dumps of the survey year, see `geonames_snapshots.yml`)<br>• `ourairports_20261207/airports.csv` (airport list) |
| **Output** | • `agqpv_clean_origins.csv` (same trips) |

**Why.** The survey took each origin coordinate from a GeoNames record (99% of origin points lie within 100 m of
it). Most records are communes or towns, but some do not say where the trip started: the point of a region or
province is just somewhere inside the area, and some town names are attached to an airfield or airport.

**Steps**

1. Match each origin to its GeoNames record by ID (`origin_gn_name`, `origin_gn_fcode`). The script stops if fewer than 95% of the IDs are found or fewer than 95% of the matched points lie within 100 m of the dump point (`origin_geonames` in `config.yml`): wrong dump.

2. **Airports** (433 trips):
   - *Move to the town* if the survey name is just the town name, or empty ("Annemasse", "Karlsruhe"): 312 trips.
   - *Stay at the airport* if the name says airport or adds the airport's name ("Bergamo / Orio al Serio",
     "Charles-de-Gaulle"): 121 trips.

3. **Regions, provinces, departments, districts** (130 trips): move to the capital or administrative seat.
   Cities recorded at these levels (e.g. Freiburg, Linz, Hamburg) are not moved.

4. Leave all other origins unchanged.

**Columns.** `origin_lat/origin_long` (corrected), `origin_lat_orig/origin_long_orig` (survey point),
`origin_fix` (`airport -> town`, `area -> main town`, `unchanged`). The town lists are in `config.yml`
(`generation.origin_airports`, `generation.origin_areas`). The data frames `origin_units`,
`origin_units_residence`, `origin_airports`, `origin_areas` stay in the R session (not saved).

**Known judgement calls.** "Hohenems-Dornbirn" (5 trips) is read as the airfield's name and stays. One trip named
"Beringen" (its destination) on the Dresden airport record is moved to Dresden.

**Source of the airport list.** Downloaded on 2026-12-07 from
`https://davidmegginson.github.io/ourairports-data/airports.csv` (https://ourairports.com; volunteer-maintained,
public domain; situation at the download date, not 2015). Only used to report scheduled flights, not by the rule.

## 05_commune_assignment.R: zones, origin commune, filters
| | |
|---|---|
| **Input** | • `agqpv_clean_origins.csv`<br>• `zones_communes.gpkg` (Swiss model zones)<br>• `LAU_RG_01M_2024_4326.gpkg` (foreign municipalities, downloaded if missing) |
| **Output** | • `agqpv.csv` (12,879 trips), input of `02_travel_time` |

**Steps**

1. Assign the destination point to a model zone (`destination_zone`, `dest_zone_topology`, `dest_zone_country`).
   The destination commune is not assigned here; it comes from script 03.

2. Drop destinations outside a Swiss zone.

3. Assign the origin point to a foreign commune (Eurostat LAU; IT, FR, AT, DE): `origin_commune`,
   `origin_commune_name`, `origin_commune_country`. Origins are town or place points (from script 04), not commune
   centroids. An origin outside every commune polygon takes the nearest commune if it is within
   `lau.snap_to_commune_m` (`config.yml`, default 1000 m; 0 = off), but never if the origin lies inside Switzerland
   (union of the Swiss zones); `origin_snap_m` is the snap distance (NA = point lay inside a polygon).

4. Drop origins outside a foreign commune.

5. Stop if anything remaining is unassigned or has a Swiss residence (Swiss residents are already removed in
   script 01).

## Notes
- Hotel weights: arrivals decide the biggest hotel and the commune share (`Logiernaechte` are only reported).
- Hotels on lake shores outside the commune polygons are assigned to the nearest commune within 150 m
  (`snap_to_commune_m`); one hotel (Villa Emden) is fixed by hand in script 03.
- The random draw ignores the trip weight, so the hotel shares hold on average (about 6% of trips and 11% of
  weight deviate from the expected values; printed at the end of script 03).
- Residence coordinates are missing for most residents of countries other than DE/AT/FR/IT; the residence
  country (`residence_country`) is always filled.
