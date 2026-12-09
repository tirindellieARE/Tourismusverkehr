# ============================================================
# 04_origin_assignment.R
# Corrects the ORIGIN points of the survey trips (03_destination_assignment.R does the same for destinations).
# The survey took its origin coordinate from a GeoNames record, and not every record is where the trip started.
#   1. matches every origin to the GeoNames dump of its country by GeoNames ID and adds what the record is,
#   2. summarises the records by unit (data frames in the R session, nothing saved),
#   3. AIRPORT RULE: a trip on an airport record is moved to the town of the same name only if the survey place name
#      is empty or just the town's name. A name that says airport or names the airport stays there (config.yml).
#   4. AREA RULE: a trip on a region / province / department / district record is moved to the main town of that
#      area (capital or administrative seat, listed in config.yml).
#
# Input  : <csv_out>/agqpv_clean_destinations.csv      (from 03_destination_assignment.R)
#          <csv_in>/geonames_foreign_<date>/{DE,FR,IT,AT}.txt   (GeoNames country dumps of the survey year, see geonames_snapshots.yml)
#          <csv_in>/<generation$origin_airports$file>      (OurAirports list)
# Output : <csv_out>/agqpv_clean_origins.csv           (same trips and rows as the input)
#   changed : origin_lat, origin_long (airport and area trips moved to a town)
#   new columns:
#     origin_gn_name    name of the GeoNames record of the origin ID (NA = ID not in the dumps)
#     origin_gn_fcode   its feature code (the ADM levels differ by country)
#     origin_lat_orig, origin_long_orig   the survey point
#     origin_fix        "airport -> town", "area -> main town" or "unchanged"
# Data frames left in the session:
#     origin_units            trips per unit x origin country      (records as in the survey, before the correction)
#     origin_units_residence  trips per unit x residence country   (same)
#     origin_airports         trips per airport record and survey name: scheduled flights, action, distance moved
#     origin_areas            trips per region / province record: main town and distance moved
# Next script: 05_commune_assignment.R reads agqpv_clean_origins.csv.
#
# Run from the project root:  source("Scripts/01_generation/04_origin_assignment.R")
# ============================================================

source("Scripts/00_setup.R")
gen <- cfg$generation
air <- gen$origin_airports

# distance in km between points (flat approximation, good enough for these short distances)
dist_km <- function(lat1, lon1, lat2, lon2) 111.2 * sqrt((lat2 - lat1)^2 + ((lon2 - lon1) * cos(lat1 * pi / 180))^2)

# ------------------------------------------------------------
# 1. Read the trips
# ------------------------------------------------------------
agqpv <- fread(file.path(CSV_DIR, gen$out$agqpv_clean_destinations), encoding = "UTF-8")
log_msg(sprintf("Read %d trips from %s", nrow(agqpv), gen$out$agqpv_clean_destinations))

# ------------------------------------------------------------
# 2. Match the origin ID to the GeoNames dumps
# ------------------------------------------------------------
# The dumps have 19 tab-separated columns without header; read: 1 id, 2 name, 3 ascii name, 4 alternate names,
# 5/6 lat/lon, 7 feature class, 8 feature code, 9 country, 15 population.
source("Scripts/01_generation/geonames_paths.R")   # geonames_paths(): dump files of cfg$generation$survey_year
dumps <- geonames_paths()$foreign
if (!all(file.exists(dumps))) stop("GeoNames dump(s) not found: ", paste(dumps[!file.exists(dumps)], collapse = ", "))
gn <- rbindlist(lapply(dumps, fread, sep = "\t", quote = "", header = FALSE, encoding = "UTF-8",
                       select = c(1:9, 15),
                       col.names = c("id", "name", "ascii", "alt", "lat", "lon", "class", "fcode", "country", "pop")))

hit <- match(agqpv$origin_geonameid, gn$id)
agqpv[, `:=`(origin_gn_name = gn$name[hit], origin_gn_fcode = gn$fcode[hit])]
log_msg(sprintf("Origin ID found in the dumps for %d of %d trips", sum(!is.na(hit)), nrow(agqpv)))

# Check that these are the dumps the survey was geocoded with: almost every trip must find its ID in them.
# A much lower share means dumps of another date: see geonames_snapshots.yml and 02_find_geonames_dump.R.
matched <- mean(!is.na(hit))
if (matched < gen$origin_geonames$min_match_share) {
  stop(sprintf("Only %.1f%% of the origin IDs are found in the GeoNames dumps (minimum %.0f%%): wrong dumps?",
               100 * matched, 100 * gen$origin_geonames$min_match_share))
}
# Also the coordinates must agree: the survey point of a matched trip lies within coord_tol_m of the dump point.
found <- !is.na(hit) & !is.na(agqpv$origin_lat) & !is.na(agqpv$origin_long)
off_m <- 1000 * dist_km(gn$lat[hit], gn$lon[hit], agqpv$origin_lat, agqpv$origin_long)
agree <- mean(off_m[found] <= gen$origin_geonames$coord_tol_m)
log_msg(sprintf("Survey coordinate within %d m of the dump coordinate for %.1f%% of the matched trips",
                gen$origin_geonames$coord_tol_m, 100 * agree))
if (agree < gen$origin_geonames$min_coord_share) {
  stop(sprintf("Only %.1f%% of the matched origins lie within %d m of the GeoNames dumps (minimum %.0f%%): wrong dumps?",
               100 * agree, gen$origin_geonames$coord_tol_m, 100 * gen$origin_geonames$min_coord_share))
}

# ------------------------------------------------------------
# 3. Trips per unit
# ------------------------------------------------------------
# Survey country codes: 2 = DE, 3 = AT, 4 = FR, 5 = IT
country_label <- function(code) {
  x <- c("2" = "DE", "3" = "AT", "4" = "FR", "5" = "IT")[as.character(code)]
  factor(fifelse(is.na(x), "other", x), levels = c("AT", "DE", "FR", "IT", "other"))
}
# Cities recorded at a higher administrative level (German city districts and Hamburg, Austrian statutory cities)
# count as city, not as area.
code    <- agqpv$origin_gn_fcode
name    <- agqpv$origin_gn_name
country <- gn$country[hit]
is_city <- code %in% c("ADM4", "ADM5", "ADMD") |
  (code %in% "ADM3" & country %in% c("IT", "AT")) |
  (code %in% "ADM3" & grepl("^(Stadtkreis|Kreisfreie Stadt)", name)) |
  (code %in% "ADM2" & country %in% "AT" & grepl("Stadt$", name)) |
  (code %in% "ADM1" & grepl("Hamburg", name))
units <- c("Commune, city or city district", "Populated place", "Airport", "Region or state",
           "Province, department or district", "No GeoNames match")
unit <- factor(fcase(is.na(code), units[6],
                     is_city, units[1],
                     startsWith(code, "PPL"), units[2],
                     code == "AIRP", units[3],
                     code == "ADM1", units[4],
                     code %in% c("ADM2", "ADM3"), units[5]), levels = units)
if (anyNA(unit)) stop("Origin feature code(s) without a unit: ", paste(unique(code[is.na(unit)]), collapse = ", "))

unit_table <- function(ctry) {
  m <- addmargins(table(unit, ctry), FUN = list(Total = sum), quiet = TRUE)
  data.frame(unit = rownames(m), as.data.frame.matrix(m), row.names = NULL, check.names = FALSE)
}
origin_units           <- unit_table(country_label(agqpv$origin_country))
origin_units_residence <- unit_table(country_label(agqpv$residence_country))
cat("\n--- Trips per origin unit and origin country ---\n");    print(origin_units, row.names = FALSE)
cat("\n--- Trips per origin unit and residence country ---\n"); print(origin_units_residence, row.names = FALSE)

# ------------------------------------------------------------
# 4. Airports: match to the airport list and decide
# ------------------------------------------------------------
ap_file <- file.path(CSV_IN_DIR, air$file)
if (!file.exists(ap_file)) stop("Airport list not found: ", ap_file)
ap <- fread(ap_file, encoding = "UTF-8")[iso_country %in% c("DE", "FR", "IT", "AT", "CH") & type != "heliport"]

is_air <- agqpv$origin_gn_fcode %in% "AIRP"
place <- plain_place(agqpv$origin_place)
town_name <- vapply(as.character(agqpv$origin_geonameid), function(i) if (is.null(air$towns[[i]])) NA_character_ else air$towns[[i]], "")
city_only <- place == "" | place == plain_place(town_name) | place %in% plain_place(unlist(air$also_city_only))
move <- is_air & !is.na(town_name) & city_only

# Town of a record: the populated place of the same country that has this name (main, ascii or alternate name; the
# largest one if several, so that e.g. "Firenze" finds Florence and not a hamlet).
town_of <- function(rid, list_of_towns) {   # rid = GeoNames ID of the airport / area record
  town <- list_of_towns[[as.character(rid)]]
  if (is.null(town)) stop("No town in config.yml for origin record ", rid, ": ", gn$name[match(rid, gn$id)])
  ctry <- gn$country[match(rid, gn$id)]
  cand <- gn[class == "P" & country == ctry]
  h <- cand[name == town | ascii == town | grepl(paste0("(^|,)", town, "(,|$)"), alt)]
  if (!nrow(h)) stop("Town '", town, "' not found in the GeoNames dump")
  h[which.max(pop), .(record_id = rid, town = town, gn_town = name, town_pop = pop, town_lat = lat, town_lon = lon)]
}
towns <- rbindlist(lapply(unique(agqpv$origin_geonameid[move]), town_of, list_of_towns = air$towns))

agqpv[, `:=`(origin_lat_orig = origin_lat, origin_long_orig = origin_long, origin_fix = "unchanged")]
j <- match(agqpv$origin_geonameid[move], towns$record_id)
agqpv[move, `:=`(origin_lat = towns$town_lat[j], origin_long = towns$town_lon[j], origin_fix = "airport -> town")]
if (anyNA(agqpv$origin_lat) || anyNA(agqpv$origin_long)) stop("Airport trips without a town coordinate after the move")
log_msg(sprintf("Airport trips: %d, of which %d moved to a town and %d left at the airport",
                sum(is_air), sum(move), sum(is_air & !move)))

# Summary per airport record and survey name
origin_airports <- agqpv[is_air, .(trips = .N,
                                   moved_km = round(dist_km(origin_lat_orig[1], origin_long_orig[1], origin_lat[1], origin_long[1]), 1)),
                         by = .(id = origin_geonameid, record = origin_gn_name, survey_name = origin_place,
                                lat = origin_lat_orig, lon = origin_long_orig, action = origin_fix)]
info <- rbindlist(lapply(seq_len(nrow(origin_airports)), function(i) {
  d <- dist_km(origin_airports$lat[i], origin_airports$lon[i], ap$latitude_deg, ap$longitude_deg)
  near <- which(d <= air$match_km)
  if (!length(near)) return(data.table(list_name = NA_character_, iata = NA_character_, scheduled = "no"))
  k <- near[order(ap$scheduled_service[near] != "yes", d[near])][1]
  data.table(list_name = ap$name[k], iata = ap$iata_code[k], scheduled = ap$scheduled_service[k])
}))
origin_airports <- cbind(origin_airports, info)
origin_airports[id %in% unlist(air$not_scheduled), scheduled := "no"]
origin_airports[towns, on = c(id = "record_id"), town := fifelse(action == "unchanged", NA_character_, i.town)]
setorder(origin_airports, -trips)
origin_airports <- as.data.frame(origin_airports[, .(record, survey_name, trips, scheduled, iata, list_name, action, town, moved_km)])

# ------------------------------------------------------------
# 5. Regions and provinces: move to the main town
# ------------------------------------------------------------
is_area <- unit %in% units[4:5]
area_towns <- rbindlist(lapply(unique(agqpv$origin_geonameid[is_area]), town_of, list_of_towns = gen$origin_areas$towns))
j <- match(agqpv$origin_geonameid[is_area], area_towns$record_id)
agqpv[is_area, `:=`(origin_lat = area_towns$town_lat[j], origin_long = area_towns$town_lon[j], origin_fix = "area -> main town")]
if (anyNA(agqpv$origin_lat) || anyNA(agqpv$origin_long)) stop("Area trips without a town coordinate after the move")
log_msg(sprintf("Region / province trips moved to the main town: %d (%d records)", sum(is_area), nrow(area_towns)))

origin_areas <- agqpv[is_area, .(trips = .N,
                                 moved_km = round(dist_km(origin_lat_orig[1], origin_long_orig[1], origin_lat[1], origin_long[1]), 1)),
                      by = .(record_id = origin_geonameid, record = origin_gn_name, country = origin_country)]
origin_areas <- merge(origin_areas, area_towns[, .(record_id, town, gn_town, town_pop)], by = "record_id")
origin_areas <- as.data.frame(origin_areas[order(-trips), .(record, country, trips, town, gn_town, town_pop, moved_km)])

# ------------------------------------------------------------
# 6. Write
# ------------------------------------------------------------
out_file <- file.path(CSV_DIR, gen$out$agqpv_clean_origins)
fwrite(agqpv, out_file)
log_msg(sprintf("Wrote %s (%d rows, %d columns)", out_file, nrow(agqpv), ncol(agqpv)))
