# 01_generation: from the raw survey to `agqpv.csv`

Turns the raw border survey (AGQPV 2015) into the trip table used by the travel-time scripts.
Run in order, from the project root. Paths and parameters are in `Scripts/config.yml`
(`generation:` block). Input folders: `data/input/csv`, `data/input/gpkg`. Output folder: `data/output/csv`.

```
raw survey -> 01 -> agqpv_clean.csv -> 02 -> agqpv_clean_destinations.csv -> 03 -> agqpv.csv
```

## 01_agqpv_clean.R: clean the survey
| | |
|---|---|
| **Input** | `Finale_Auswertungsdatenbank_AGQPV2015_V2.csv` (raw survey) |
| **Output** | `agqpv_clean.csv` (23,278 trips) |

Keeps leisure trips (`FAHRTZWECK == 5`) with destination in Switzerland that did not start in Switzerland,
selects and renames the columns (origin, destination, residence country, nights, weight, GeoNames ID of the
destination), drops trips without origin or destination coordinates, adds the border mode label.

## 02_destination_assignment.R: fix and re-assign the destinations
| | |
|---|---|
| **Input** | `agqpv_clean.csv`; GeoNames dump `geonames_CH_20130506/CH.txt` (the snapshot the survey was geocoded with); `hesta_pasta_clean.csv` (hotels: LV95 coordinates, arrivals, nights); `communes.gpkg`; `districts_swissboundaries3d.gpkg` (swissBOUNDARIES3D 2026-01) |
| **Output** | `agqpv_clean_destinations.csv` (same trips as `agqpv_clean.csv`, new destination); `agqpv_geonames_places.csv` (one row per distinct destination place); `agqpv_geonames_hotel_alloc.csv` (place x hotel, with share); `figures/geonames_destinations_map.html` |

**Why.** Many survey destinations are not a real place: the survey geocoded them to a GeoNames record of
a canton (ADM1), district (ADM2) or commune (ADM3), whose point is arbitrary (e.g. the Neuchâtel point lies
in the lake).

**Steps.**
1. Match each destination to the GeoNames dump by ID; add the meaning of the feature code; check that the
   survey coordinate agrees with the dump (98.5% within 100 m); drop destinations outside CH.
2. Put every hotel in its commune, district and canton (polygons). Cantons without district polygons
   (GE, BS, NE, ZG, UR, NW, OW, AI, GL) use the whole canton as district.
3. **Remapping rule** for trips on an ADM record:
   - *Commune (ADM3)*: all trips go to the hotel with the most arrivals in the commune.
   - *Canton / district (ADM1, ADM2)*: the trips are spread over the communes of the unit in proportion to
     their arrivals (commune share = its hotel arrivals / arrivals of the unit); each commune passes its share
     to its biggest hotel. Communes below 1% are pooled onto the biggest hotel of the biggest of them.
   - *Commune without any hotel*: the closest hotel (straight line from the commune point).
4. **Random draw**: each trip gets one hotel, drawn with the shares as probabilities. Every place has its own seed
   (`seed` in `config.yml` + a number computed from the place), so the result is reproducible and does not
   change when other places change.
5. Add the commune of the new destination (`dest_commune_nr`, `dest_commune`, `dest_canton`).

**Columns added to the trips.** `dest_hotel_id`, `dest_hotel_name`, `dest_lat/dest_long` (new destination),
`dest_lat_orig/dest_long_orig` (original), `dest_snap` (what happened: random draw / closest hotel /
unchanged and why), `dest_commune_nr`, `dest_commune`, `dest_canton`. Trips that are not on an ADM record
(about 70%: towns, villages, airports) are unchanged.

## 03_commune_assignment.R: zones, origin commune, filters
| | |
|---|---|
| **Input** | `agqpv_clean_destinations.csv`; `zones_communes.gpkg` (Swiss model zones); `LAU_RG_01M_2024_4326.gpkg` (foreign municipalities, downloaded if missing) |
| **Output** | `agqpv.csv` (12,819 trips), input of `02_travel_time` |

- Destination point -> model zone (`destination_zone`, `dest_zone_topology`, `dest_zone_country`).
- Origin point -> foreign commune (Eurostat LAU; IT, FR, AT, DE): `origin_commune`, `origin_commune_name`,
  `origin_commune_country`. Origins are town/city centre points of the survey, not commune centroids.
- Drops destinations outside a Swiss zone, Swiss residents (`nationality == 1`) and origins outside a foreign
  commune; stops if anything remaining is unassigned.
- The destination commune is not assigned here; it comes from script 02.

## Notes
- Hotel weights: arrivals decide the biggest hotel and the commune share (`Logiernaechte` are only reported).
- Hotels on lake shores outside the commune polygons are assigned to the nearest commune within 150 m
  (`snap_to_commune_m`); one hotel (Villa Emden) is fixed by hand in script 02.
- The random draw ignores the trip weight, so the hotel shares hold on average (about 6% of trips and 11% of
  weight deviate from the expected values; printed at the end of script 02).
- Residence coordinates are missing for most residents of countries other than DE/AT/FR/IT; the residence
  country (`nationality`) is always filled.
