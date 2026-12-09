# r5r network build times

How long building the public transport network takes (`build_network` scripts in `OEV/`). Measured on the model
machine (32 threads, `java_max_mem` 150 GB). The network is only built again after changing the timetables, the trips
or the area.

| | France | Germany | Italy |
|---|---|---|---|
| Script | `FR_CH/03_…build_network.R` | `DE_CH/02_…build_network.R` | `IT_CH/01_…build_network.R` |
| Map in the network | 3.0 GB | 5.9 GB | about 3 GB (estimate) |
| Public transport stops | about 87,000 | about 103,000 | about 70,000 (estimate) |
| Area | not noted here | 712,000 km² | about 711,000 km² |
| Built on | 11 November 2026 | 8 December 2026 | not built yet |
| Build time | 1 h 12 min (from file times) | 3 h 14 min (r5r only; plus 3 min clipping) | **estimate 1–1.5 h** |
| Measured | yes | yes | **to be filled in** |

## Notes
- **France:** the time comes from the file dates, as it was not logged then.
- **Germany:** the first build, with all German bus stops (434,500), ran out of memory after 3 h 40 min and saved nothing.
  Buses are now kept only within 50 km of Switzerland (`BUS_KM` in `DE_CH/01_clean_de_gtfs.R`).
- **Italy:** only origins at or north of `oev_ch_it$min_origin_lat` (config.yml, 41.0) are in the area, because all of Italy
  is over R5's area limit (975,000 km²). The estimate is not measured. The cleaned timetable (Casalnuovo coordinates) is
  still to come.
