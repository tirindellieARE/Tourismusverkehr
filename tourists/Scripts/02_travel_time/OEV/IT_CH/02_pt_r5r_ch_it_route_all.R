# ============================================================
# 02_pt_r5r_ch_it_route_all.R
# Public transport (PT) travel times for the survey trips starting in Italy (north of config.yml: oev_ch_it$min_origin_lat),
# routed with r5r on the network built by 01_pt_r5r_ch_it_build_network.R.
# Same method as for France (../FR_CH/04_pt_r5r_ch_fr_route_all.R): a change of method belongs in both.
#
# INPUT   data/output/csv/agqpv.csv      survey trips
#         data/r5_rail_ch_it/            network and the GTFS timetables in it
#
# OUTPUT  data/output/csv/pt_ch_it_times.csv   one row per routed survey trip:
#           orig_row_index        row of agqpv.csv, counted from 0 (same key as the car routing, MIV/02_car_osrm.R)
#           trip_group            "day" (n_nights == 0) or "overnight"
#           origin_lat/long       trip origin (as in agqpv.csv)
#           dest_lat/long         trip destination (as in agqpv.csv)
#           pt_time_min           median travel time over the departure window, minutes
#           pt_time_fastest_min   fastest travel time over the departure window, minutes
#           dep_station(_lat/lon) station where the PT trip starts
#           arr_station(_lat/lon) station where the PT trip ends; empty = the time runs to the destination itself
#
#         The times do NOT include getting from the origin to dep_station (always), nor, only if arr_station is
#         filled, from arr_station to the destination: route these parts separately.
#         Trips without a reliable time are not in the file (see "Left out" below).
#
#         data/output/csv/pt_ch_it_itineraries.csv   to inspect step 4: the legs of the itinerary of every flagged pair
#           one row per leg: pair, trip_group, origin/dest coordinates, dep_station (before steps 5-6), segment,
#           mode, minutes (of the leg), total_minutes (of the itinerary), start/end of the leg, matrix_minutes
#           (step 1 median), matrix_departure (departure minute of the itinerary), agrees_with_matrix (used)
#
# HOW A TRIP IS ROUTED
#   Start: the rail station nearest to the origin (a Swiss station only within CH_STATION_MAX_KM of it). Trips with the same origin, destination and group are routed once.
#   Day and overnight trips have their own departure window (config.yml: oev_ch_it$route_all).
#
#   STEP 1  Travel time matrix, station -> destination: median and fastest time.
#   STEP 2  The fastest time again, with each walk limited to WALK_CAP_MIN.
#   STEP 3  Flag the pairs that depend on a long walk: with the limit they are more than FLAG_EXTRA_MIN slower,
#           or have no route.
#   STEP 4  Itinerary (the legs) of each flagged pair, for its fastest departure. It is used only if its total time
#           agrees with the matrix within MATCH_TOL_MIN.
#   STEP 5  First leg is a long walk to another stop -> that stop becomes the departure station, if it is in Italy (or in Switzerland, within CH_STATION_MAX_KM of the origin).
#   STEP 6  Last leg is a long walk -> the stop where this walk begins becomes the arrival station.
#   STEP 7  Pairs with a new station only: steps 1-3 again.
#   Left out: pairs still flagged, and pairs without a median or a fastest time.
#
# CHECKPOINTS  The routing takes hours, so partial results are saved in CHECKPOINT_DIR (R files, not csv). If the
#   run is stopped or crashes, start the script again: it continues where it stopped. The checkpoints are only valid
#   for the same trips, settings and network (otherwise they are discarded) and are deleted when the output is written.
#
# Run in a FRESH R session from the project root (several hours):
#   source("Scripts/02_travel_time/OEV/IT_CH/02_pt_r5r_ch_it_route_all.R")
# ============================================================

# Java memory has to be set before r5r is loaded
options(java.parameters = paste0("-Xmx", yaml::read_yaml("Scripts/config.yml")$java_max_mem))
source("Scripts/00_setup.R")   # cfg, log_msg, first_hit_sf, CSV_DIR; loads sf and data.table
library(r5r)

# ---- Settings ---------------------------------------------------------------
NET_DIR    <- "data/r5_rail_ch_it"
OUT_CSV    <- file.path(CSV_DIR, "pt_ch_it_times.csv")
ITIN_CSV   <- file.path(CSV_DIR, "pt_ch_it_itineraries.csv")      # itineraries of the flagged pairs, for inspection
LAU_GPKG   <- "data/input/gpkg/LAU_RG_01M_2024_4326.gpkg"          # commune borders (Italy / Switzerland)
RAIL_FEEDS <- c("data/output/gtfs/ch.freqfixed.gtfs.zip", "data/input/gtfs/it.gtfs.zip")   # for the station list
RAIL_TYPES <- as.character(c(2, 100:117))                          # GTFS route_type codes for rail

# Method
WALK_CAP_MIN    <- 15     # a walk longer than this is "long" (steps 2, 5, 6)
FLAG_EXTRA_MIN  <- 10     # step 3
SCAN_STEP_MIN   <- 5      # step 4: departures tried to find the fastest one
ITIN_LEAD_MIN   <- 1      # step 4: the itinerary leaves this much earlier, as it first has to walk to the platform
MATCH_TOL_MIN   <- 5      # step 4
STATION_SAME_M  <- 30     # step 5: a walk ending this close to the station did not go to another stop
CH_STATION_MAX_KM <- 10   # departure station: a Swiss station is only allowed within this distance of the origin
IT_BORDER_TOL_M <- 500    # step 5: a stop just outside the commune borders (lake pier) still counts as Italian
STOP_NAME_M     <- 150    # steps 5, 6: a walk end takes the name of a stop within this distance
SNAP_MIN_M      <- 200    # destinations further than this from any street are moved onto the nearest one
SNAP_RADIUS_M   <- 20000

# r5r
MODES          <- c("WALK", "TRANSIT")
MEDIAN_PCT     <- cfg$pt$percentile   # 50
FASTEST_PCT    <- 1                   # lowest percentile r5r accepts, used as the minimum
MAX_RIDES      <- 8
MAX_WALK_MIN   <- 240
MAX_TRIP_MIN   <- 1000
CHUNK_ORIGINS  <- 200                 # stations per matrix call
MATRIX_THREADS <- 12                  # more threads run out of Java memory
CHECKPOINT_DIR <- "data/output/pt_ch_it_checkpoint"   # partial results, deleted at the end

# ---- Helpers: timetables, stops, places --------------------------------------
# One table of a GTFS zip, all columns as text
read_gtfs <- function(zip, file) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE))
  unzip(zip, files = file, exdir = dir, junkpaths = TRUE)
  fread(file.path(dir, file), colClasses = "character", encoding = "UTF-8")
}

# First and last day covered by a feed
feed_period <- function(zip) {
  files <- unzip(zip, list = TRUE)$Name
  if ("feed_info.txt" %in% files) {
    info <- read_gtfs(zip, "feed_info.txt")
    days <- c(info$feed_start_date[1], info$feed_end_date[1])
    if (length(days) == 2 && all(nzchar(days))) return(as.Date(days, "%Y%m%d"))
  }
  days <- character()
  if ("calendar.txt" %in% files) days <- unlist(read_gtfs(zip, "calendar.txt")[, .(start_date, end_date)])
  if ("calendar_dates.txt" %in% files) days <- c(days, read_gtfs(zip, "calendar_dates.txt")$date)
  range(as.Date(days, "%Y%m%d"))
}

# Stops served by a train
rail_stops_of <- function(zip) {
  routes <- read_gtfs(zip, "routes.txt")[route_type %in% RAIL_TYPES, route_id]
  trips  <- read_gtfs(zip, "trips.txt")[route_id %in% routes, trip_id]
  served <- read_gtfs(zip, "stop_times.txt")[trip_id %in% trips, unique(stop_id)]
  read_gtfs(zip, "stops.txt")[stop_id %in% served,
                              .(name = stop_name, lat = as.numeric(stop_lat), lon = as.numeric(stop_lon))]
}

as_points <- function(lon, lat) sf::st_as_sf(data.frame(lon, lat), coords = c("lon", "lat"), crs = 4326)

distance_m <- function(lon1, lat1, lon2, lat2) {
  as.numeric(sf::st_distance(as_points(lon1, lat1), as_points(lon2, lat2), by_element = TRUE))
}

# ---- Check the timetables and the network ------------------------------------
feeds   <- list.files(NET_DIR, pattern = "\\.zip$", full.names = TRUE)
periods <- lapply(feeds, feed_period)
valid_from <- max(do.call(c, lapply(periods, `[`, 1)))
valid_to   <- min(do.call(c, lapply(periods, `[`, 2)))
day <- as.Date(cfg$pt$departure_date)
if (day < valid_from || day > valid_to) {
  stop("pt$departure_date ", day, " (config.yml) is outside the period covered by all feeds: ", valid_from, " to ", valid_to)
}
if (!file.exists(file.path(NET_DIR, "network.dat"))) stop("No network in ", NET_DIR, ": run 01_pt_r5r_ch_it_build_network.R")

# ---- Trips and unique origin-destination pairs ------------------------------
survey <- as.data.table(readr::read_csv(cfg$input_csv, locale = readr::locale(encoding = cfg$input_encoding),
                                        show_col_types = FALSE))
survey[, orig_row_index := .I - 1L]

# only origins inside the network area (see 01_pt_r5r_ch_it_build_network.R)
trips <- survey[substr(origin_commune, 1, 2) %in% "IT" & origin_lat >= cfg$oev_ch_it$min_origin_lat,
                .(orig_row_index, trip_group = fifelse(n_nights == 0, "day", "overnight"),
                  origin_lat, origin_long, dest_lat, dest_long)]
stopifnot(!anyNA(trips$trip_group))
# generate unique id for pairs and then keep only unique pairs for routing 
trips[, pair := .GRP, by = .(trip_group, sprintf("%.6f|%.6f|%.6f|%.6f", origin_lat, origin_long, dest_lat, dest_long))]
pairs <- unique(trips, by = "pair")[, orig_row_index := NULL]
log_msg(sprintf("Trips from Italy: %d (%d unique pairs)", nrow(trips), nrow(pairs)))

# Departure station: the rail station nearest to the origin.
# In the pairs table, from_lat/lon and to_lat/lon are the two points that get routed.
stations <- rbindlist(lapply(RAIL_FEEDS, rail_stops_of))
nearest  <- sf::st_nearest_feature(as_points(pairs$origin_long, pairs$origin_lat), as_points(stations$lon, stations$lat))
# A station in Switzerland is only allowed within CH_STATION_MAX_KM of the origin (border towns); further away,
# the nearest station outside Switzerland is used instead.
ch_area <- sf::st_union(sf::st_transform(sf::st_read(LAU_GPKG, quiet = TRUE, query = sprintf(
  "SELECT geom FROM \"%s\" WHERE CNTR_CODE = 'CH'", sf::st_layers(LAU_GPKG)$name[1])), 3035))
in_switzerland <- function(lon, lat) lengths(sf::st_intersects(sf::st_transform(as_points(lon, lat), 3035), ch_area)) > 0
station_in_ch <- in_switzerland(stations$lon, stations$lat)
swiss_too_far <- station_in_ch[nearest] &
  distance_m(pairs$origin_long, pairs$origin_lat, stations$lon[nearest], stations$lat[nearest]) > CH_STATION_MAX_KM * 1000
if (any(swiss_too_far)) {
  not_ch <- which(!station_in_ch)
  nearest[swiss_too_far] <- not_ch[sf::st_nearest_feature(as_points(pairs$origin_long[swiss_too_far], pairs$origin_lat[swiss_too_far]),
                                                           as_points(stations$lon[not_ch], stations$lat[not_ch]))]
}
log_msg(sprintf("Swiss departure station more than %d km away replaced by the nearest station outside Switzerland: %d pairs",
                CH_STATION_MAX_KM, sum(swiss_too_far)))
pairs[, `:=`(dep_station = stations$name[nearest], from_lat = stations$lat[nearest], from_lon = stations$lon[nearest],
             to_lat = dest_lat, to_lon = dest_long,
             arr_station = NA_character_, arr_station_lat = NA_real_, arr_station_lon = NA_real_)]

# ---- Checkpoints ---------------------------------------------------------------
# The checkpoints are valid only for these trips, settings and this network
settings <- mget(c("WALK_CAP_MIN", "FLAG_EXTRA_MIN", "SCAN_STEP_MIN", "ITIN_LEAD_MIN", "MATCH_TOL_MIN", "STATION_SAME_M",
                   "IT_BORDER_TOL_M", "STOP_NAME_M", "SNAP_MIN_M", "SNAP_RADIUS_M", "MAX_RIDES", "MAX_WALK_MIN", "MAX_TRIP_MIN"))
state_file <- tempfile()
saveRDS(list(as.data.frame(pairs), settings, cfg$pt, cfg$oev_ch_it, file.mtime(file.path(NET_DIR, "network.dat"))), state_file)
fingerprint <- unname(tools::md5sum(state_file))
dir.create(CHECKPOINT_DIR, showWarnings = FALSE, recursive = TRUE)
fingerprint_file <- file.path(CHECKPOINT_DIR, "fingerprint.txt")
if (!file.exists(fingerprint_file) || !identical(readLines(fingerprint_file), fingerprint)) {
  unlink(list.files(CHECKPOINT_DIR, full.names = TRUE))   # other trips, settings or network: start from scratch
  writeLines(fingerprint, fingerprint_file)
}
log_msg(sprintf("Checkpoints in %s: %d saved", CHECKPOINT_DIR, length(list.files(CHECKPOINT_DIR, pattern = "\\.rds$"))))

# Runs `compute` only if there is no saved result under this name; otherwise reads the saved one.
# (`compute` is evaluated only when needed.)
checkpoint <- function(name, compute) {
  file <- file.path(CHECKPOINT_DIR, paste0(name, ".rds"))
  if (file.exists(file)) return(readRDS(file))
  result <- compute
  saveRDS(result, file)
  result
}

# ---- Network ------------------------------------------------------------------
r5r_core <- r5r::build_network(data_path = NET_DIR, verbose = FALSE)   # loads the built network

# A destination away from any street (e.g. a point in a lake) would be timed differently by the matrix and by the
# itinerary, so it is moved to the nearest street for the routing.
snap <- as.data.table(r5r::find_snap(r5r_core, radius = SNAP_RADIUS_M, mode = "WALK",
                                     points = data.frame(id = pairs$pair, lat = pairs$to_lat, lon = pairs$to_lon)))
snap <- snap[found == TRUE & distance > SNAP_MIN_M]
pairs[snap[, .(pair = as.integer(point_id), snap_lat, snap_lon)], on = "pair", `:=`(to_lat = i.snap_lat, to_lon = i.snap_lon)]
log_msg(sprintf("Destinations moved onto a street: %d pairs", nrow(snap)))

# ---- Helpers: routing ---------------------------------------------------------
# Travel times from_lat/lon -> to_lat/lon of every row of p. Returns one column per percentile, in the order of p.
# r5r computes all destinations of an origin at once, so the calls are grouped by origin station.
travel_times <- function(p, percentiles, departure, window, max_walk = MAX_WALK_MIN, threads = MATRIX_THREADS) {
  if (!nrow(p)) return(setnames(as.data.table(rep(list(numeric(0)), length(percentiles))), paste0("p", percentiles)))
  od <- p[, .(from_id = sprintf("%.6f|%.6f", from_lat, from_lon), to_id = sprintf("%.6f|%.6f", to_lat, to_lon),
              from_lat, from_lon, to_lat, to_lon)]
  from <- unique(od[, .(id = from_id, lat = from_lat, lon = from_lon)], by = "id")
  to   <- unique(od[, .(id = to_id, lat = to_lat, lon = to_lon)], by = "id")
  chunks <- split(from$id, ceiling(seq_len(nrow(from)) / CHUNK_ORIGINS))

  matrix <- rbindlist(lapply(chunks, function(ids) {
    suppressWarnings(suppressMessages(r5r::travel_time_matrix(
      r5r_core,
      origins      = as.data.frame(from[id %in% ids]),
      destinations = as.data.frame(to[id %in% od[from_id %in% ids, to_id]]),
      mode = MODES, departure_datetime = departure, time_window = window, percentiles = percentiles,
      walk_speed = cfg$pt$walk_speed_kmh, max_walk_time = max_walk, max_rides = MAX_RIDES,
      max_trip_duration = MAX_TRIP_MIN, n_threads = threads, verbose = FALSE, progress = FALSE)))
  }))

  row <- match(paste(od$from_id, od$to_id), paste(matrix$from_id, matrix$to_id))   # NA = no route
  columns <- grep("travel_time", names(matrix), value = TRUE)                      # same order as percentiles
  setnames(as.data.table(lapply(columns, function(x) matrix[[x]][row])), paste0("p", percentiles))
}

# Steps 1-3: median and fastest time, fastest time with short walks only, flag
route_and_flag <- function(p, departure, window) {
  p <- copy(p)
  times <- travel_times(p, c(FASTEST_PCT, MEDIAN_PCT), departure, window)
  p[, `:=`(pt_time_fastest_min = times[[1]], pt_time_min = times[[2]])]

  routed <- !is.na(p$pt_time_fastest_min)
  capped <- rep(NA_real_, nrow(p))
  capped[routed] <- travel_times(p[routed], FASTEST_PCT, departure, window, max_walk = WALK_CAP_MIN)[[1]]
  p[, flag := routed & (is.na(capped) | capped - pt_time_fastest_min > FLAG_EXTRA_MIN)]
  p
}

# Steps 1-3 for all pairs of a group, in blocks of CHUNK_ORIGINS departure stations. Each block is saved when done.
route_and_flag_in_blocks <- function(p, departure, window, group) {
  station <- paste(p$from_lat, p$from_lon)
  block   <- ceiling(match(station, unique(station)) / CHUNK_ORIGINS)
  rbindlist(lapply(unique(block), function(b) {
    result <- checkpoint(sprintf("%s_steps1-3_block%d", group, b), route_and_flag(p[which(block == b)], departure, window))
    log_msg(sprintf("Steps 1-3: block %d of %d done", b, max(block)))
    result
  }))
}

# Step 4a: departure minute with the shortest trip, per pair (ties: the earliest)
fastest_departure <- function(p, departure, window) {
  scan <- rbindlist(lapply(departure + seq(0, window - 1, by = SCAN_STEP_MIN) * 60, function(dep) {
    data.table(pair = p$pair, dep = dep, minutes = travel_times(p, MEDIAN_PCT, dep, window = 1, threads = Inf)[[1]])
  }))
  scan <- scan[!is.na(minutes)]
  setorder(scan, pair, minutes, dep)
  unique(scan, by = "pair")
}

# Step 4b: legs of one trip per pair, with the start and end point of each leg
itineraries <- function(p, departures) {
  rbindlist(lapply(seq_len(nrow(p)), function(i) {
    it <- suppressWarnings(suppressMessages(r5r::detailed_itineraries(
      r5r_core,
      origins      = data.frame(id = p$pair[i], lat = p$from_lat[i], lon = p$from_lon[i]),
      destinations = data.frame(id = p$pair[i], lat = p$to_lat[i], lon = p$to_lon[i]),
      mode = MODES, departure_datetime = departures[i], time_window = 1, walk_speed = cfg$pt$walk_speed_kmh,
      max_walk_time = MAX_WALK_MIN, max_rides = MAX_RIDES, max_trip_duration = MAX_TRIP_MIN,
      shortest_path = TRUE, drop_geometry = FALSE, verbose = FALSE, progress = FALSE)))
    if (nrow(it) == 0) return(NULL)
    xy  <- sf::st_coordinates(it)          # points of the leg lines; the last column is the leg number
    leg <- xy[, ncol(xy)]
    start <- xy[!duplicated(leg), , drop = FALSE]
    end   <- xy[!duplicated(leg, fromLast = TRUE), , drop = FALSE]
    data.table(pair = p$pair[i], segment = it$segment, mode = it$mode, minutes = it$segment_duration,
               total_minutes = it$total_duration,
               start_lat = start[, "Y"], start_lon = start[, "X"], end_lat = end[, "Y"], end_lon = end[, "X"])
  }))
}

# Step 5: is a point in Italy? (a point outside all communes counts if close to Italy and not in Switzerland)
communes <- sf::st_read(LAU_GPKG, quiet = TRUE, query = sprintf(
  "SELECT CNTR_CODE, geom FROM \"%s\" WHERE CNTR_CODE IN ('IT', 'CH')", sf::st_layers(LAU_GPKG)$name[1]))
in_italy <- function(lon, lat) {
  !is.na(suppressMessages(first_hit_sf(as_points(lon, lat), communes[communes$CNTR_CODE == "IT", ],
                                       max_dist = IT_BORDER_TOL_M, no_snap = communes[communes$CNTR_CODE == "CH", ])))
}

# Steps 5, 6: name of the stop at a point
all_stops <- rbindlist(lapply(feeds, function(zip) {
  s <- read_gtfs(zip, "stops.txt")
  if ("location_type" %in% names(s)) s <- s[location_type %in% c("", "0")]   # platforms / stops, not parent stations
  s[, .(name = stop_name, lat = as.numeric(stop_lat), lon = as.numeric(stop_lon))]
}))[!is.na(lat) & !is.na(lon)]
all_stops_points <- as_points(all_stops$lon, all_stops$lat)
stop_name_at <- function(lon, lat) {
  nearest <- sf::st_nearest_feature(as_points(lon, lat), all_stops_points)
  close   <- distance_m(lon, lat, all_stops$lon[nearest], all_stops$lat[nearest]) <= STOP_NAME_M
  fifelse(close, all_stops$name[nearest], "(unnamed stop)")
}

# ---- Routing, per group --------------------------------------------------------
route_group <- function(group) {
  setting   <- cfg$oev_ch_it$route_all[[group]]
  departure <- as.POSIXct(paste(cfg$pt$departure_date, setting$departure_time), tz = "Europe/Zurich")
  window    <- setting$time_window_minutes
  log_msg(sprintf("=== %s: departures from %s during %d minutes", group, format(departure, "%H:%M"), window))

  # Steps 1-3
  p <- route_and_flag_in_blocks(pairs[trip_group == group], departure, window, group)
  flagged <- p[flag == TRUE]
  log_msg(sprintf("Steps 1-3: %d pairs, %d flagged", nrow(p), nrow(flagged)))

  if (!nrow(flagged)) return(p[!is.na(pt_time_min) & !is.na(pt_time_fastest_min)])   # nothing to look at

  # Step 4: itineraries, kept if they agree with the matrix time
  best <- fastest_departure(flagged, departure, window)
  legs <- itineraries(flagged[match(best$pair, pair)], best$dep - ITIN_LEAD_MIN * 60)
  check <- legs[, .(itinerary = max(total_minutes), rides = sum(mode != "WALK")), by = pair][best, on = "pair"]
  usable <- check[rides > 0 & abs(round(itinerary - minutes, 1)) <= MATCH_TOL_MIN, pair]
  # The legs with the pair's data, kept to be saved (attribute "legs" of the result)
  legs_out <- merge(flagged[, .(pair, trip_group, origin_lat, origin_long, dest_lat, dest_long, dep_station)],
                    merge(legs, check[, .(pair, matrix_minutes = minutes, matrix_departure = dep,
                                          agrees_with_matrix = pair %in% usable)], by = "pair"), by = "pair")
  log_msg(sprintf("Step 4: %d itineraries agree with the matrix", length(usable)))

  # Step 5: new departure station = end of a long first walk, if elsewhere and in Italy (or in nearby Switzerland)
  walk_in <- legs[pair %in% usable, .SD[1], by = pair][mode == "WALK" & minutes > WALK_CAP_MIN]
  walk_in <- walk_in[p, on = "pair", nomatch = NULL]   # adds the current station (from_lat/lon)
  walk_in <- walk_in[distance_m(end_lon, end_lat, from_lon, from_lat) > STATION_SAME_M]
  # in Italy, or at a Swiss station within CH_STATION_MAX_KM of the origin (as for the first station choice)
  walk_in <- walk_in[in_italy(end_lon, end_lat) | (in_switzerland(end_lon, end_lat) &
                       distance_m(end_lon, end_lat, origin_long, origin_lat) <= CH_STATION_MAX_KM * 1000)]
  walk_in[, station := stop_name_at(end_lon, end_lat)]
  p[walk_in, on = "pair", `:=`(dep_station = i.station, from_lat = i.end_lat, from_lon = i.end_lon)]

  # Step 6: new arrival station = start of a long last walk
  walk_out <- legs[pair %in% usable, .SD[.N], by = pair][mode == "WALK" & minutes > WALK_CAP_MIN]
  walk_out[, station := stop_name_at(start_lon, start_lat)]
  p[walk_out, on = "pair", `:=`(arr_station = i.station, arr_station_lat = i.start_lat, arr_station_lon = i.start_lon,
                                to_lat = i.start_lat, to_lon = i.start_lon)]

  # Step 7: route the changed pairs again
  changed <- union(walk_in$pair, walk_out$pair)
  p <- rbind(p[!pair %in% changed], route_and_flag(p[pair %in% changed], departure, window))
  log_msg(sprintf("Steps 5-7: new departure station %d, new arrival station %d; still flagged %d",
                  nrow(walk_in), nrow(walk_out), sum(p$flag)))

  # Keep the pairs with a reliable time
  kept <- p[flag == FALSE & !is.na(pt_time_min) & !is.na(pt_time_fastest_min)]
  attr(kept, "legs") <- legs_out
  kept
}

by_group <- lapply(c("day", "overnight"), function(group) checkpoint(paste0(group, "_done"), route_group(group)))
results  <- rbindlist(by_group)
itineraries_out <- rbindlist(lapply(by_group, attr, "legs"))   # legs of the flagged pairs (step 4)

# ---- Output: one row per survey trip -----------------------------------------
out <- merge(trips, results[, .(pair, pt_time_min, pt_time_fastest_min, dep_station, dep_station_lat = from_lat,
                                dep_station_lon = from_lon, arr_station, arr_station_lat, arr_station_lon)], by = "pair")
out[, pair := NULL]
setorder(out, orig_row_index)
fwrite(out, OUT_CSV)
fwrite(itineraries_out, ITIN_CSV)
log_msg(sprintf("Wrote %s: %d legs of %d flagged pairs", basename(ITIN_CSV), nrow(itineraries_out), uniqueN(itineraries_out$pair)))
unlink(CHECKPOINT_DIR, recursive = TRUE)   # the output is complete: the checkpoints are not needed any more
log_msg(sprintf("Wrote %s: %d trips (%d left out: no reliable time)", basename(OUT_CSV), nrow(out), nrow(trips) - nrow(out)))
