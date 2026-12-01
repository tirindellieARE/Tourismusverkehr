# ============================================================
# 02_destination_assignment.R
# Checks the survey destinations against GeoNames and moves canton / district / commune destinations to hotels.
#
# The survey geocoded each destination against a GeoNames dump (ID + lat/lon).
# Some destinations resolve to a canton-level record (ADM1) instead of the town,
# and the coordinate is then not where the tourist went. This script
#   1. matches every survey destination to the GeoNames dump by GeoNames ID,
#   2. adds the meaning of the GeoNames feature code (canton, commune, village, airport, ...),
#   3. checks how well the survey lat/lon agrees with the dump's lat/lon for that ID,
#   4. drops destinations outside Switzerland (GeoNames country != CH),
#   5. snaps canton, district and commune records (ADM1/2/3) to hotels (HESTA accommodation statistics),
#      always to the biggest hotel (most arrivals) of a commune:
#        ADM3 (commune)  : the biggest hotel of the commune gets all trips;
#        ADM1/ADM2       : the trips are spread over the communes of the canton / district in proportion
#                          to their arrivals, each commune passing its share to its biggest hotel.
#      Result: columns alloc_* and the long table agqpv_geonames_hotel_alloc.csv. Records whose unit has
#      no hotel stay unsnapped (alloc_rule = 'none: ...', counted in the log; their point is not moved),
#   6. draws, for every trip to a canton / district / commune record, one hotel at random with the hotel
#      shares as probabilities (fixed seed) and writes the survey with the new destinations,
#   7. writes the place table and draws a map of the destinations (mapview).
#
# Input  : <csv_out>/agqpv_clean.csv                (cleaned survey, incl. dest_geonameid)
#          <csv_in>/<geonames_dump>                   (GeoNames CH.txt, snapshot matching the survey)
#          <csv_out>/hesta_pasta_clean.csv            (hotels: coordinates LV95, arrivals, nights)
#          <gpkg_in>/communes.gpkg                    (one polygon per commune, LV95)
#          <gpkg_in>/districts_swissboundaries3d.gpkg (swissBOUNDARIES3D 2026-01, layer tlm_bezirksgebiet)
#          Parameters: cfg$generation$geonames (dump, thresholds, hotels block) in Scripts/config.yml
# Output : <csv_out>/agqpv_geonames_places.csv        (one row per distinct destination place)
#          <csv_out>/agqpv_geonames_hotel_alloc.csv   (one row per ADM record x hotel: share, alloc_n_obs, alloc_weight)
#          <csv_out>/agqpv_clean_destinations.csv     (agqpv_clean.csv, same rows, destination moved to a hotel;
#                                                      original in dest_lat_orig / dest_long_orig, see dest_snap;
#                                                      destination commune in dest_commune_nr / dest_commune / dest_canton)
#          <fig_out>/geonames_destinations_map.html   (map)
# Next script: 03_commune_assignment.R reads agqpv_clean_destinations.csv.
#
# Join key to agqpv_clean.csv / agqpv.csv: dest_place, dest_lat, dest_long.
#
# Run from the project root:  source("Scripts/01_generation/02_destination_assignment.R")
# ============================================================

# ------------------------------------------------------------
# How the script is organised (the object `pl` is the thread through it):
#   `pl`  = one row per distinct destination place of the survey; every step adds columns to it
#   A. read survey + GeoNames dump, match by ID, drop non-CH, describe the record type, check coordinates
#   B. commune polygons + helper functions (which polygon contains a point?)
#   C. hotels: place hotels in commune / district / canton, find the unit of each record,
#      pick the biggest hotel per commune, compute shares, write the results
#   D. console summaries, place table, map
# ------------------------------------------------------------
source("Scripts/00_setup.R")   # defines cfg, paths (CSV_DIR, CSV_IN_DIR, GPKG_IN_DIR, FIG_DIR), log_msg()
gen <- cfg$generation          # settings of the 01_generation stage (config.yml)
gn  <- gen$geonames            # settings of this script: dump file, thresholds, hotels block

# --- Meaning of GeoNames feature codes -----------------------------------------
# Only codes that matter for destinations; anything else falls back to "other feature".
# type_group: what the point represents. "region" points are not a town centre.
feature_lookup <- data.table(
  fcode = c("ADM1", "ADM2", "ADM3", "ADM4", "ADMD", "RGN",
            "PPLC", "PPLA", "PPLA2", "PPLA3", "PPLA4", "PPL", "PPLX", "PPLL", "PPLF", "PPLS", "PPLH",
            "AIRP", "AIRB", "RSTN", "STN"),
  feature_label = c("canton (ADM1)", "district (ADM2)", "commune (ADM3)", "sub-commune (ADM4)",
                    "administrative division", "region",
                    "capital", "seat of canton (PPLA)", "seat of district (PPLA2)",
                    "seat of commune (PPLA3)", "seat of sub-commune (PPLA4)", "populated place",
                    "section of populated place", "locality", "farm village", "populated places",
                    "historical populated place",
                    "airport", "air base", "railway station", "station"),
  type_group = c(rep("administrative region", 6), rep("populated place", 11), rep("other feature", 4))
)

# --- Read cleaned survey ----------------------------------------------------------
# agqpv_clean.csv (from 01_agqpv_clean.R) already has the survey filters and complete coordinates applied.
sv <- fread(file.path(CSV_DIR, gen$out$agqpv_clean), encoding = "UTF-8")
sv <- sv[, .(dest_place, geonameid = dest_geonameid, dest_lat, dest_long, weight)]   # geonameid = ID stored by the survey
log_msg(sprintf("Cleaned survey rows: %d", nrow(sv)))

# One row per distinct place (name, ID, coordinate). n_obs = number of survey rows (trips) going there,
# weight = their summed expansion weight. `pl` is the table all later steps add columns to.
pl <- sv[, .(n_obs = .N, weight = sum(weight, na.rm = TRUE)),
         by = .(dest_place, geonameid, dest_lat, dest_long)]

# --- Read GeoNames dump ---------------------------------------------------------
# The dump has 19 tab-separated columns without header; only the ones listed in `select` are read
# (1 id, 2 name, 5/6 lat/lon, 7 feature class, 8 feature code, 9 country, 11 admin1 = canton, 12 admin2 = district).
dump_file <- file.path(CSV_IN_DIR, gn$dump)
if (!file.exists(dump_file)) stop("GeoNames dump not found: ", dump_file)
gdump <- fread(dump_file, sep = "\t", quote = "", header = FALSE, encoding = "UTF-8",
               select = c(1, 2, 5, 6, 7, 8, 9, 11, 12),
               col.names = c("geonameid", "gn_name", "gn_lat", "gn_long", "gn_fclass", "gn_fcode",
                             "gn_country", "gn_adm1", "gn_adm2"),
               colClasses = list(character = 12))   # admin2 = district number, kept as text
log_msg(sprintf("GeoNames dump: %d records (%s)", nrow(gdump), gn$dump))

# --- Match by ID ----------------------------------------------------------------
# Left join: every survey place stays; those whose ID is not in the dump get NA in the gn_* columns.
pl <- merge(pl, gdump, by = "geonameid", all.x = TRUE, sort = FALSE)

# --- Drop destinations that are not in Switzerland ------------------------------
# Not in Switzerland = GeoNames ID missing / not found in the CH dump, or country code != CH.
# (Border points such as Euroairport Basel-Mulhouse or Saint-Gingolph FR resolve to other countries.)
not_ch <- is.na(pl$gn_name) | !(pl$gn_country %in% gn$country)
log_msg(sprintf("Dropping %d of %d places (%d of %d rows): GeoNames ID not found or country != %s",
                sum(not_ch), nrow(pl), sum(pl$n_obs[not_ch]), sum(pl$n_obs), gn$country))
if (any(not_ch)) print(pl[not_ch][order(-n_obs), .(dest_place, geonameid, gn_name, gn_country, n_obs)][1:min(15, sum(not_ch))])
pl <- pl[!not_ch]

# Add the readable meaning of the feature code (feature_label) and the coarse group (type_group).
# Codes that are not in feature_lookup are kept as they are and grouped as "other feature".
pl <- merge(pl, feature_lookup, by.x = "gn_fcode", by.y = "fcode", all.x = TRUE, sort = FALSE)
pl[, id_found := TRUE]   # all remaining places were found in the CH dump (the others were dropped above)
pl[is.na(type_group), `:=`(type_group = "other feature", feature_label = gn_fcode)]

# --- Check the coordinates ------------------------------------------------------
# Great-circle distance in metres between two lat/lon points (inputs in degrees, vectorised).
haversine_m <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  a <- sin((lat2 - lat1) * r / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin((lon2 - lon1) * r / 2)^2
  12742000 * asin(sqrt(a))
}
# Distance between the survey coordinate and the dump coordinate of the same GeoNames ID, then a class.
# fcase() takes the first condition that is TRUE, so the order below matters.
pl[, coord_diff_m := haversine_m(dest_lat, dest_long, gn_lat, gn_long)]
pl[, coord_match := fcase(
  is.na(dest_lat) | is.na(dest_long),   "survey has no coordinate",
  !id_found,                            "ID not in dump",
  coord_diff_m <= gn$match_m,           sprintf("match (<= %d m)", gn$match_m),
  coord_diff_m <= gn$near_m,            sprintf("near (%d m - %d km)", gn$match_m, gn$near_m / 1000),
  default =                             sprintf("differs (> %d km)", gn$near_m / 1000))]

# --- Commune polygons -------------------------------------------------------------
# communes.gpkg: one polygon per commune (LV95). Used to place ADM3 records and hotels in a commune.
# GDENR = BFS commune number, GDENAME = name, KTNR / KTKZ = canton number / abbreviation.
zones <-st_read(file.path(GPKG_IN_DIR, gn$communes_gpkg), quiet = TRUE)[, c("GDENR", "GDENAME", "KTNR", "KTKZ")]
# Row index of the first polygon containing each point (NA if none). Points: sf object, any CRS.
# max_dist (m): a point outside every polygon (e.g. a lake-shore hotel, the commune polygons stop at the
# shore) takes the nearest polygon if it is at most max_dist away.
first_hit_sf <- function(pts, polys, max_dist = 0) {
  pts <- st_transform(pts, st_crs(polys))
  hit <- vapply(st_intersects(pts, polys), function(i) if (length(i)) i[1] else NA_integer_, integer(1))
  miss <- which(is.na(hit))
  if (max_dist > 0 && length(miss)) {
    nn <- st_nearest_feature(pts[miss, ], polys)
    d  <- as.numeric(st_distance(pts[miss, ], polys[nn, ], by_element = TRUE))
    hit[miss[d <= max_dist]] <- nn[d <= max_dist]
  }
  hit
}
# Same, for plain WGS84 lon/lat vectors (builds the sf points first).
first_hit <- function(lon, lat, polys, max_dist = 0) {
  pts <- st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326)   # lon/lat table -> sf points (WGS84)
  first_hit_sf(pts, polys, max_dist)
}
# BFS commune number of the commune containing each lon/lat point (NA if none within snap_to_commune_m).
commune_of <- function(lon, lat) zones$GDENR[first_hit(lon, lat, zones, gn$snap_to_commune_m)]
# Commune (GDENR) of each ADM3 record: polygon containing the survey point
pl[, dest_gdenr := NA_integer_]
adm3_rows <- which(pl$gn_fcode == "ADM3" & !is.na(pl$dest_lat) & !is.na(pl$dest_long))
set(pl, adm3_rows, "dest_gdenr", commune_of(pl$dest_long[adm3_rows], pl$dest_lat[adm3_rows]))


# --- Spread canton / district / commune records over the hotels of that unit -----------
# A canton, district or commune record is not a place. Its trips are shared between the hotels (HESTA
# accommodation statistics) located in that unit.
#   ADM3 (commune): the biggest hotel (most arrivals) of the commune gets all trips.
#   ADM1 / ADM2 (canton, district): ONE hotel per commune of the unit, the one with the most arrivals.
#     The commune gets the share  arrivals of all its hotels / arrivals of all hotels of the unit.
#     Example: canton with 100 trips, commune A 60% of the arrivals, B 30%, C 10% -> 60 trips to the biggest
#     hotel of A, 30 to the biggest of B, 10 to the biggest of C. Communes with a share below 1% are pooled
#     onto the biggest hotel of the biggest of them. The other hotels get nothing.
# Unit of a record:  ADM1 -> canton (GeoNames admin1 code = canton abbreviation)
#                    ADM2 -> district (GeoNames admin2 code = district number in swissBOUNDARIES3D; if the
#                            code is not there, the district polygon that contains the GeoNames point;
#                            cantons without districts in the polygons (BS, GE, ZG, NE, ...) -> whole canton)
#                    ADM3 -> commune (polygon of communes.gpkg containing the survey point)
# Unit of a hotel: the commune polygon (communes.gpkg) and the district polygon (swissBOUNDARIES3D)
#                  that contain its LV95 coordinate; the canton is the one of its commune. A hotel outside
#                  all commune polygons (lake shore) takes the nearest commune within snap_to_commune_m,
#                  otherwise it is dropped (logged).
# Hotel weights: arrivals (Ankuenfte) decide the biggest hotel and the commune share; the file is summed
#                per hotel ID in case it holds one row per nationality.
# Pooling: communes below hotels$small_share (1%) of the unit's arrivals are pooled, see "Share of each hotel".
# Output: agqpv_geonames_hotel_alloc.csv, one row per record x hotel (share, alloc_n_obs, alloc_weight);
#         places.csv gets alloc_* columns. A record without hotel in its unit (mostly ADM3 communes) is
#         not moved and has alloc_rule = "none: no hotel in unit" (or "unit not resolved").

# ---- Step 1: read the hotels -----------------------------------------------------
hot <- gn$hotels
hotels <- fread(file.path(CSV_DIR, hot$file), encoding = "UTF-8")
hotels <- hotels[, .(hotel_name = Name[1], hotel_commune = Gemeinde[1], E = E[1], N = N[1],
                     arrivals = sum(get(hot$arrivals_col), na.rm = TRUE),    # summed if the file has one row per
                     nights   = sum(get(hot$nights_col),   na.rm = TRUE)),   # nationality
                 by = .(hotel_id = ID)]
n_h0 <- nrow(hotels)
hotels <- hotels[!is.na(E) & !is.na(N)]
log_msg(sprintf("Hotels: %d read, %d with coordinate and nights > 0 (%.0f nights)", n_h0, nrow(hotels), sum(hotels$nights)))

# ---- Step 2: put every hotel in a commune, district and canton -----------------------
# District polygons (swissBOUNDARIES3D); st_zm drops the Z coordinate so the layer is plain 2D.
dist <- st_zm(st_read(file.path(GPKG_IN_DIR, hot$districts_gpkg), layer = hot$districts_layer, quiet = TRUE))
# Some cantons have no district polygons at all (e.g. GE, BS, NE): for them "district" = the whole canton.
kt_tab <- unique(st_drop_geometry(zones)[, c("KTNR", "KTKZ")])
cantons_no_dist <- kt_tab$KTKZ[!(kt_tab$KTNR %in% dist$kantonsnummer)]   # these cantons: district = canton
log_msg(sprintf("Cantons without district polygons (district level = canton): %s", paste(sort(cantons_no_dist), collapse = " ")))

# Hotels as sf points (E/N are LV95 = EPSG:2056); also keep their lon/lat for the output table.
h_sf  <- st_as_sf(hotels, coords = c("E", "N"), crs = 2056, remove = FALSE)
h_ll  <- st_coordinates(st_transform(h_sf, 4326))
hotels[, `:=`(hotel_long = h_ll[, 1], hotel_lat = h_ll[, 2])]
# hz / hd = row of the commune / district polygon containing each hotel (NA if none).
# gdenr = commune number, ktkz = canton abbreviation (from the commune), district_id = district number,
# or "K_<canton>" for cantons without district polygons.
hz <- first_hit_sf(h_sf, zones, gn$snap_to_commune_m);  hd <- first_hit_sf(h_sf, dist)
hotels[, `:=`(gdenr = zones$GDENR[hz], ktkz = zones$KTKZ[hz])]
# Manual fix: this lake-shore hotel is ~1 km from the nearest polygon, too far for the automatic snap.
hotels[, `:=`(gdenr = ifelse(hotel_name=="Hotel Villa Emden", 5097, gdenr),
              ktkz = ifelse(hotel_name=="Hotel Villa Emden", "TI", ktkz))]
hotels[, district_id := fifelse(!is.na(hd), as.character(dist$bezirksnummer[hd]),
                                fifelse(ktkz %in% cantons_no_dist, paste0("K_", ktkz), NA_character_))]
log_msg(sprintf("Hotels outside the commune polygons (dropped): %d; without district unit: %d",
                sum(is.na(hotels$gdenr)), sum(is.na(hotels$district_id) & !is.na(hotels$gdenr))))

# ---- Step 3: find the unit (canton / district / commune) of each ADM record ----------
# pid = row id of the place in `pl`, used to join the pieces back. `pu` has one row per ADM1/2/3 place;
# unit_id is the key of its unit (canton abbreviation, district number or "K_<canton>", commune number)
# and unit_rule says how it was found.
pl[, pid := .I]
lvl_map <- c(ADM1 = "canton", ADM2 = "district", ADM3 = "commune")
pu <- pl[gn_fcode %in% names(lvl_map),
         .(pid, level = unname(lvl_map[gn_fcode]), gn_adm1, gn_adm2, dest_gdenr, gn_lat, gn_long,
           unit_id = NA_character_, unit_rule = NA_character_)]
pu[level == "canton",  `:=`(unit_id = gn_adm1, unit_rule = "admin1 code")]
pu[level == "commune" & !is.na(dest_gdenr), `:=`(unit_id = as.character(dest_gdenr), unit_rule = "commune polygon")]
# Districts, three attempts in this order: (1) the GeoNames district code is a current district number;
# (2) the district polygon containing the GeoNames point; (3) the canton has no districts -> whole canton.
d_rows <- which(pu$level == "district")
by_code <-d_rows[pu$gn_adm2[d_rows] %in% as.character(dist$bezirksnummer)]
set(pu, by_code, c("unit_id", "unit_rule"), list(pu$gn_adm2[by_code], "district code"))
rest <- setdiff(d_rows, by_code)
if (length(rest)) {
  k   <- first_hit(pu$gn_long[rest], pu$gn_lat[rest], dist)
  by_pt <- rest[!is.na(k)]
  set(pu, by_pt, c("unit_id", "unit_rule"), list(as.character(dist$bezirksnummer[k[!is.na(k)]]), "district polygon of GeoNames point"))
  rest <- setdiff(rest, by_pt)
  to_canton <- rest[pu$gn_adm1[rest] %in% cantons_no_dist]
  set(pu, to_canton, c("unit_id", "unit_rule"), list(paste0("K_", pu$gn_adm1[to_canton]), "canton has no districts"))
}

# Lookup unit_id -> readable name, used in the output tables.
kt <-unique(st_drop_geometry(zones)[, c("KTNR", "KTKZ")])
unit_names <- unique(rbind(
  data.table(level = "commune",  unit_id = as.character(zones$GDENR), unit_name = zones$GDENAME),
  data.table(level = "district", unit_id = as.character(dist$bezirksnummer), unit_name = dist$name),
  data.table(level = "district", unit_id = paste0("K_", kt$KTKZ), unit_name = kt$KTKZ),
  data.table(level = "canton",   unit_id = kt$KTKZ, unit_name = kt$KTKZ)), by = c("level", "unit_id"))

# ---- Step 4: candidate hotels of each record ------------------------------------------
# `hu` lists which unit a hotel belongs to at each level (a hotel appears three times: commune, district,
# canton). Joining it to `pu` on (level, unit_id) gives `al` = every record x every hotel in its unit.
hu <-rbind(hotels[!is.na(gdenr),       .(hotel_id, level = "commune",  unit_id = as.character(gdenr))],
            hotels[!is.na(district_id), .(hotel_id, level = "district", unit_id = district_id)],
            hotels[!is.na(ktkz),        .(hotel_id, level = "canton",   unit_id = ktkz)])
al <- merge(pu[!is.na(unit_id), .(pid, level, unit_id, unit_rule)], hu, by = c("level", "unit_id"),
            all.x = TRUE, allow.cartesian = TRUE)
al <- merge(al, hotels[, .(hotel_id, hotel_name, hotel_commune, hotel_lat, hotel_long, arrivals, nights, gdenr)],
            by = "hotel_id", all.x = TRUE)
al <- merge(al, unit_names, by = c("level", "unit_id"), all.x = TRUE)

# Per record: number of hotels, nights and arrivals in the unit (before reducing to one hotel per commune)
al_sum <- al[, .(alloc_n_hotels = sum(!is.na(hotel_id)), alloc_unit_nights = sum(nights, na.rm = TRUE),
                 alloc_n_communes = uniqueN(gdenr, na.rm = TRUE)), by = pid]

# ---- Step 5: one hotel per commune and the share of each -------------------------------
# Share of each hotel (one hotel per commune, the one with the most arrivals; ties: more nights):
#  - commune records (ADM3): the biggest hotel of the commune gets all trips.
#  - canton and district records (ADM1, ADM2): each commune of the unit gets the share
#    arrivals of all its hotels / arrivals of all hotels of the unit, and passes it to its biggest hotel.
#    Communes with a share below small_share (1%) are pooled: their summed share goes to the biggest
#    hotel of the biggest of these small communes (the other small communes receive nothing).
#    The other hotels of a commune never receive anything.
small_share <- hot$small_share
big <- al[!is.na(hotel_id)]   # records without any hotel in their unit are re-added further down
# arrivals of the whole commune and its number of hotels, computed before keeping only the biggest
big[, `:=`(commune_arrivals = sum(arrivals), commune_n_hotels = .N), by = .(pid, gdenr)]
# keep the first row per (record, commune) after sorting by arrivals = the biggest hotel of each commune
big <- big[order(pid, gdenr, -arrivals, -nights, hotel_id)][, .SD[1], by = .(pid, gdenr)]
# commune share of the unit's arrivals (for ADM3 there is one commune, so the share is 1)
big[, commune_share := commune_arrivals / sum(commune_arrivals), by = pid]
big[, `:=`(small = commune_share < small_share)]      # communes below the pooling threshold
big[, `:=`(n_pooled = sum(small), pooled_share = sum(commune_share[small])), by = pid]
# is_target = the biggest of the small communes of a record; it receives the pooled share of all of them
big[, is_target := seq_len(.N) %in% big[small == TRUE, .I[which.max(commune_share)], by = pid]$V1]
big <- big[!small | is_target]                        # the other small communes drop out
big[, share := fifelse(small, pooled_share, commune_share)]   # final share of each remaining hotel (sums to 1 per record)
big[, share_basis := fifelse(level == "commune", "biggest hotel of the commune, all trips",
                      fifelse(small, sprintf("pooled %d communes below %g%% -> biggest hotel of the biggest of them", n_pooled, 100 * small_share),
                              "biggest hotel of the commune, commune share of unit arrivals"))]
# Records whose commune has no hotel (ADM3 only): they get the hotel closest to the commune point
# (the survey coordinate of the record), whichever commune it lies in; share = 1.
#   snap_dist_point_m   = distance commune point -> hotel (straight line, LV95 metres)
#   snap_dist_commune_m = distance hotel -> commune polygon (how far outside the commune the hotel is)
no_hotel <- al[is.na(hotel_id), .(pid, level, unit_id, unit_rule, unit_name)]
nn_tab <- NULL
if (nrow(no_hotel)) {
  zcrs  <- st_crs(zones)
  pts   <- merge(no_hotel[, .(pid, unit_id)], pl[, .(pid, dest_long, dest_lat)], by = "pid", sort = FALSE)
  p_z   <- st_transform(st_as_sf(pts, coords = c("dest_long", "dest_lat"), crs = 4326), zcrs)   # commune points
  h_z   <- st_transform(h_sf, zcrs)                                                              # hotels, same CRS
  nn    <- st_nearest_feature(p_z, h_z)                                                          # closest hotel of each point
  polys <- zones[match(pts$unit_id, as.character(zones$GDENR)), ]                                # polygon of each commune
  nn_tab <- data.table(pid = pts$pid, hotel_id = hotels$hotel_id[nn],
                       snap_dist_point_m   = as.numeric(st_distance(p_z, h_z[nn, ], by_element = TRUE)),
                       snap_dist_commune_m = as.numeric(st_distance(h_z[nn, ], polys, by_element = TRUE)))
  nn_tab <- merge(no_hotel, nn_tab, by = "pid")
  nn_tab <- merge(nn_tab, hotels[, .(hotel_id, hotel_name, hotel_commune, hotel_lat, hotel_long,
                                     arrivals, nights, gdenr)], by = "hotel_id", all.x = TRUE)
  nn_tab[, `:=`(share = 1, share_basis = "closest hotel to the commune point (no hotel in the commune)")]
}
# Put the records back that have no hotel at all (none left if the nearest-hotel step ran for all of them).
al <- rbind(big[, !c("commune_share", "small", "n_pooled", "pooled_share", "is_target")],
            nn_tab, al[is.na(hotel_id) & !(pid %in% nn_tab$pid)], fill = TRUE)
# Name of the commune polygon the hotel lies in (may differ from the "Gemeinde" text of the hotel file)
al <- merge(al, unique(st_drop_geometry(zones)[, c("GDENR", "GDENAME")]), by.x = "gdenr", by.y = "GDENR",
            all.x = TRUE, sort = FALSE)
setnames(al, "GDENAME", "hotel_commune_polygon")
# ---- Step 6: describe the outcome per record and write the tables ---------------------
# alloc_rule says what happened to each record (none = no hotel found, the point is not moved).
pu <- merge(pu, al_sum, by = "pid", all.x = TRUE)
pu[, alloc_rule := fcase(is.na(unit_id),            "none: unit not resolved",
                         pid %in% nn_tab$pid,       "closest hotel (no hotel in commune)",
                         alloc_n_hotels == 0,       "none: no hotel in unit",
                         level == "commune",        paste0("biggest hotel of commune (", unit_rule, ")"),
                         default = paste0("biggest hotel per commune: share of arrivals (", unit_rule, ")"))]
# Add the alloc_* columns (level, unit, hotels in unit, rule) to the place table
pl <- merge(pl, merge(pu[, .(pid, alloc_level = level, alloc_unit_id = unit_id, alloc_n_hotels, alloc_unit_nights, alloc_rule)],
                      unit_names[, .(alloc_level = level, alloc_unit_id = unit_id, alloc_unit_name = unit_name)],
                      by = c("alloc_level", "alloc_unit_id"), all.x = TRUE),
            by = "pid", all.x = TRUE, sort = FALSE)

# Long table: record x hotel. alloc_n_obs / alloc_weight = the record's trips / weight times the hotel's share.
alloc_out <- merge(pl[, .(pid, dest_place, dest_lat, dest_long, geonameid, gn_fcode, n_obs, weight)],
                   al[, .(pid, alloc_level = level, unit_id, unit_name, hotel_id, hotel_name, hotel_commune,
                          hotel_commune_polygon, commune_n_hotels, commune_arrivals,
                          hotel_lat, hotel_long, hotel_arrivals = arrivals, hotel_nights = nights, share, share_basis,
                          snap_dist_point_m, snap_dist_commune_m)],
                   by = "pid")
alloc_out[, `:=`(alloc_n_obs = n_obs * share, alloc_weight = weight * share)]
alloc_out <- alloc_out[order(-n_obs, dest_place, -share)][, pid := NULL]
alloc_file <- file.path(CSV_DIR, gen$out$geonames_hotel_alloc)
fwrite(alloc_out, alloc_file)
log_msg(sprintf("Wrote %s (%d record x hotel rows)", alloc_file, nrow(alloc_out)))

# Console checks: allocation by level, unsnapped records, resolved districts, and a consistency check
# (the shares of every place must sum to 1 and the allocated trips must equal the original trips).
# Communes without hotel: how far is the closest hotel? (one row per place; trips = survey rows)
cat("\n--- Communes without hotel: distance to the closest hotel ---\n")
if (!is.null(nn_tab)) {
  nd <- merge(nn_tab[, .(pid, snap_dist_point_m, snap_dist_commune_m)], pl[, .(pid, n_obs)], by = "pid")
  nd[, bin := cut(snap_dist_commune_m / 1000, c(0, 1, 2, 5, 10, Inf), c("<1 km", "1-2 km", "2-5 km", "5-10 km", ">10 km"), right = FALSE)]
  print(nd[, .(places = .N, trips = sum(n_obs), pct_places = round(100 * .N / nrow(nd), 1)), by = bin][order(bin)])
  qs <- function(v) round(quantile(v, c(.1, .25, .5, .75, .9, 1)) / 1000, 2)
  print(rbind(`hotel to commune polygon (km)` = qs(nd$snap_dist_commune_m), `hotel to commune point (km)` = qs(nd$snap_dist_point_m)))
}
cat("\n--- Hotel allocation by record level ---\n")
print(pl[!is.na(alloc_level), .(places = .N, rows = sum(n_obs),
                                rows_with_hotels = sum(n_obs[!grepl("^none", alloc_rule)]),
                                pct_rows_with_hotels = round(100 * sum(n_obs[!grepl("^none", alloc_rule)]) / sum(n_obs), 1),
                                median_hotels_per_unit = as.numeric(median(alloc_n_hotels[!grepl("^none", alloc_rule)]))),
           by = alloc_level][order(alloc_level)])
uns <- pl[!is.na(alloc_level) & grepl("^none", alloc_rule)]
log_msg(sprintf("Unsnapped (no hotel in unit / unit not resolved): %d of %d ADM places (%d of %d rows); ADM3: %d of %d places (%d of %d rows)",
                nrow(uns), sum(!is.na(pl$alloc_level)), sum(uns$n_obs), sum(pl$n_obs[!is.na(pl$alloc_level)]),
                sum(uns$alloc_level == "commune"), sum(pl$alloc_level %in% "commune"),
                sum(uns$n_obs[uns$alloc_level == "commune"]), sum(pl$n_obs[pl$alloc_level %in% "commune"])))
cat("\n--- Allocation rule ---\n");  print(pl[!is.na(alloc_level), .(places = .N, rows = sum(n_obs)), by = alloc_rule][order(-rows)])
cat("\n--- Districts (ADM2 records): resolved unit ---\n")
print(pl[alloc_level == "district", .(dest_place, n_obs, alloc_unit_id, alloc_unit_name, alloc_n_hotels, alloc_rule)][order(-n_obs)], nrows = 60)
chk <- alloc_out[!is.na(share), .(s = sum(share), a = sum(alloc_n_obs), n = n_obs[1]), by = .(dest_place, dest_lat, dest_long)]
cat(sprintf("\nCheck: shares sum to 1 for all %d allocated places (max error %.2e); allocated rows %.0f = %.0f\n",
            nrow(chk), max(abs(chk$s - 1)), sum(chk$a), sum(chk$n)))

# ---- Step 7: draw a hotel for every trip -------------------------------------------------
# Rebuilds the cleaned survey with one row per trip (same rows and order as agqpv_clean.csv). Each trip
# to a canton / district / commune record is assigned to ONE hotel of its unit by a random draw whose
# probabilities are the hotel shares of that record (alloc_out$share). The draw ignores the survey weight
# of the trip, so the shares hold exactly only on average; the check below prints the realised shares.
# Reproducible AND stable: every place is drawn with its own seed = hotels$seed + a number computed from
# the place itself (name, coordinate, GeoNames ID). The draw of a place therefore does not depend on which
# other places are in the data, so changes elsewhere (new hotels, other filters) do not reshuffle it.
# The original destination is kept in *_orig; the new destination (hotel) replaces dest_lat / dest_long.
# Trips that are not snapped (non-ADM record, no hotel in the unit, destination not in CH) are unchanged.
key  <- c("dest_place", "dest_lat", "dest_long", "geonameid")      # identifies a place (same as in `pl`)
full <- fread(file.path(CSV_DIR, gen$out$agqpv_clean), encoding = "UTF-8")
full[, `:=`(row_id = .I, geonameid = dest_geonameid)]

# Per place: its trips (row ids) and its hotels with their shares, both as lists, one row per place
trips_by_place  <- full[, .(row_ids = list(row_id)), by = key]
hotels_by_place <- alloc_out[!is.na(share), .(hotel_ids = list(hotel_id), shares = list(share)), by = key]
dr <- merge(trips_by_place, hotels_by_place, by = key)             # only places that have hotels

# Number (< 2^31) computed from a text: the same text always gives the same number (simple string hash).
text_to_int <- function(s) {
  h <- 0
  for (ch in utf8ToInt(s)) h <- (h * 31 + ch) %% 2147483647
  h
}
# Draw the hotels of one place: n trips, hotels `ids` with probabilities `p`. A place with one hotel needs no draw.
draw_place <- function(n, ids, p, seed) {
  o <- order(ids); ids <- ids[o]; p <- p[o]                          # fixed hotel order inside the place
  if (length(ids) == 1) return(rep(ids, n))
  set.seed(seed)
  ids[sample.int(length(ids), n, replace = TRUE, prob = p)]
}
dr[, place_seed := (hot$seed + vapply(
  paste(dest_place, sprintf("%.6f", dest_lat), sprintf("%.6f", dest_long), geonameid, sep = "|"),
  text_to_int, numeric(1))) %% 2147483647]
drawn <- dr[, .(row_id = row_ids[[1]],
                hotel_id = draw_place(length(row_ids[[1]]), hotel_ids[[1]], shares[[1]], place_seed)),
            by = seq_len(nrow(dr))][, seq_len := NULL]               # one row per drawn trip

# Attach the hotel (name, WGS84 coordinate, commune number) to the drawn trips, then to the survey rows
drawn <- merge(drawn, hotels[, .(hotel_id, dest_hotel_name = hotel_name, hotel_lat, hotel_long, hotel_gdenr = gdenr)],
               by = "hotel_id", all.x = TRUE)
full <- merge(full, drawn, by = "row_id", all.x = TRUE, sort = FALSE)
# Why a trip was not moved (from the place's alloc_rule / feature code); NA for trips that were moved
full <- merge(full, pl[, c(key, "gn_fcode", "alloc_rule"), with = FALSE], by = key, all.x = TRUE, sort = FALSE)
setorder(full, row_id)                                              # back to the original row order

full[, `:=`(dest_lat_orig = dest_lat, dest_long_orig = dest_long)]
full[, dest_snap := fcase(!is.na(hotel_id) & grepl("^closest", alloc_rule), "closest hotel (no hotel in commune)",
                          !is.na(hotel_id),               "hotel (random draw by share)",
                          is.na(gn_fcode),                "unchanged: destination not in Switzerland",
                          is.na(alloc_rule),              "unchanged: not a canton/district/commune record",
                          default =                       paste0("unchanged: ", sub("^none: ", "", alloc_rule)))]
full[!is.na(hotel_id), `:=`(dest_lat = hotel_lat, dest_long = hotel_long)]   # the new destination

# Commune of the (new) destination, recorded here so that 03_commune_assignment.R only needs the origins:
#   dest_commune_nr = BFS commune number (GDENR), dest_commune = commune name, dest_canton = canton abbreviation.
# Trips moved to a hotel take the commune of the hotel; all other trips take the commune polygon that contains
# their destination point (points up to snap_to_commune_m outside a polygon take the nearest commune; NA if farther,
# e.g. destinations abroad).
full[, dest_commune_nr := as.numeric(hotel_gdenr)]
no_h <- which(is.na(full$hotel_id) & !is.na(full$dest_lat) & !is.na(full$dest_long))
set(full, no_h, "dest_commune_nr", as.numeric(commune_of(full$dest_long[no_h], full$dest_lat[no_h])))
cm <- unique(as.data.table(st_drop_geometry(zones))[, .(dest_commune_nr = as.numeric(GDENR), dest_commune = GDENAME, dest_canton = KTKZ)])
full <- merge(full, cm, by = "dest_commune_nr", all.x = TRUE, sort = FALSE)
setorder(full, row_id)                                              # merge does not keep the row order
log_msg(sprintf("Destination commune found for %d of %d trips", sum(!is.na(full$dest_commune_nr)), nrow(full)))

setnames(full, "hotel_id", "dest_hotel_id")
full[, c("row_id", "geonameid", "hotel_lat", "hotel_long", "hotel_gdenr", "gn_fcode", "alloc_rule") := NULL]

hotels_file <- file.path(CSV_DIR, gen$out$agqpv_clean_destinations)
fwrite(full, hotels_file)
log_msg(sprintf("Wrote %s (%d trips; %d moved to a hotel)", hotels_file, nrow(full), sum(!is.na(full$dest_hotel_id))))
cat("\n--- Destination snap of the survey trips ---\n")
print(full[, .(trips = .N, pct = round(100 * .N / nrow(full), 2)), by = dest_snap][order(-trips)])

# Check of the draw: per hotel, trips and survey weight drawn vs expected (expected = sum over places of
# trips x share, or weight x share). Only a random draw: small places deviate, the totals roughly agree.
exp_h <- alloc_out[!is.na(share), .(exp_trips = sum(alloc_n_obs), exp_weight = sum(alloc_weight)), by = hotel_id]
drw_h <- full[!is.na(dest_hotel_id), .(drawn_trips = .N, drawn_weight = sum(weight)), by = .(hotel_id = dest_hotel_id)]
cmp <- merge(exp_h, drw_h, by = "hotel_id", all = TRUE)
for (v in c("drawn_trips", "drawn_weight")) set(cmp, which(is.na(cmp[[v]])), v, 0)
cat(sprintf("
Draw check (seed %s): %d hotels expected, %d got at least one trip; deviation drawn vs expected = %.1f%% of trips, %.1f%% of weight
",
            hot$seed, nrow(cmp), sum(cmp$drawn_trips > 0),
            100 * sum(abs(cmp$drawn_trips - cmp$exp_trips)) / sum(cmp$drawn_trips),
            100 * sum(abs(cmp$drawn_weight - cmp$exp_weight)) / sum(cmp$drawn_weight)))

# --- Summaries --------------------------------------------------------------------
# Share of survey rows by GeoNames record type, feature code and coordinate agreement.
tot <- sum(pl$n_obs)
summ <- function(by) {   # places, rows and % of rows, grouped by the given column(s)
  s <- pl[, .(places = .N, rows = sum(n_obs), pct_rows = round(100 * sum(n_obs) / tot, 1)), by = by]
  s[order(-rows)]
}
cat("\n--- GeoNames type of the destination record ---\n");  print(summ("type_group"))
cat("\n--- Feature codes ---\n");                           print(summ(c("type_group", "gn_fcode", "feature_label")))
cat("\n--- Coordinate agreement survey vs GeoNames dump (matched by ID) ---\n"); print(summ("coord_match"))
cat("\n--- Canton-level (ADM1) destinations ---\n")
print(pl[gn_fcode == "ADM1", .(rows = sum(n_obs)), by = .(geonameid, gn_name, gn_lat, gn_long)][order(-rows)], nrows = 50)

# --- Write ----------------------------------------------------------------------
# Place table: one row per distinct destination place, GeoNames info, coordinate check and alloc_* columns.
# (The place x hotel table with the shares was written above.)
out <-pl[order(-n_obs), .(dest_place, dest_lat, dest_long, geonameid, n_obs, weight,
                           gn_name, gn_fcode, feature_label, type_group, gn_lat, gn_long,
                           coord_diff_m = round(coord_diff_m, 1), coord_match,
                           alloc_level, alloc_unit_id, alloc_unit_name, alloc_n_hotels, alloc_unit_nights, alloc_rule)]
out[, gn_name := enc2utf8(gn_name)]
out_file <- file.path(CSV_DIR, gen$out$geonames_places)
fwrite(out, out_file)
log_msg(sprintf("Wrote %s (%d places)", out_file, nrow(out)))

# --- Map -------------------------------------------------------------------------
# Destinations as points, coloured by the GeoNames type of their record; marker size ~ rows.
# Click a point for name, feature code, rows and the distance to the GeoNames coordinate.
# Canton-level (ADM1) points are the ones that can sit away from the town they name.
library(mapview)
mapviewOptions(fgb = FALSE)   # plain leaflet markers; FlatGeobuf mode can render blank in the viewer

map_dt <- out[!is.na(dest_lat) & !is.na(dest_long)]
map_dt[, `:=`(type_group = factor(type_group, levels = c("populated place", "administrative region",
                                                          "other feature", "ID not in dump")),
              point_size = pmax(3, pmin(15, 2 + sqrt(n_obs))))]
map_sf <- st_as_sf(map_dt, coords = c("dest_long", "dest_lat"), crs = 4326, remove = FALSE)

type_cols <- c("populated place" = "#2c7fb8", "administrative region" = "#d95f0e",
               "other feature" = "#7b3294", "ID not in dump" = "grey40")

# Light-weight popup (one short HTML string per point, no per-point tables)
map_sf$popup_txt <- sprintf("<b>%s</b><br>GeoNames: %s (%s)<br>rows: %d<br>diff to GeoNames: %s m<br>%s",
                            map_sf$dest_place, map_sf$gn_name, map_sf$gn_fcode, map_sf$n_obs,
                            map_sf$coord_diff_m, map_sf$coord_match)

# Esri basemaps: OSM blocks tile requests from a local .html (403), CartoDB now needs an API key
m <- mapview(map_sf, zcol = "type_group", layer.name = "GeoNames type",
             map.types = c("Esri.WorldGrayCanvas", "Esri.WorldStreetMap", "Esri.WorldImagery"),
             col.regions = type_cols, alpha.regions = 0.7, cex = map_sf$point_size,
             label = paste0(map_sf$dest_place, " (", map_sf$n_obs, " rows)"),
             popup = map_sf$popup_txt)
# Canton records (ADM1) on their own layer
adm1 <- map_sf[map_sf$gn_fcode %in% "ADM1", ]
m <- m + mapview(adm1, layer.name = "Canton records (ADM1)", col.regions = "red", color = "black",
                 cex = 7, label = adm1$dest_place, popup = adm1$popup_txt)
print(m)

map_file <- file.path(FIG_DIR, "geonames_destinations_map.html")
htmlwidgets::saveWidget(m@map, map_file, selfcontained = FALSE)
log_msg(sprintf("Wrote %s", map_file))
