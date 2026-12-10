#!/usr/bin/env Rscript
# =============================================================================
# Trenitalia NeTEx (Italian profile) -> GTFS, plus optional merge with Trenord GTFS
#
# Makes the Italian GTFS feed used by the routing (01_pt_r5r_ch_it_build_network.R) from the Trenitalia NeTEx file
# and the Trenord GTFS feed:
#   Step 1  netex_to_gtfs()       NeTEx -> GTFS tables (agency prefix "TI_")
#   Step 2  merge_with_trenord()  optional: merge with the Trenord GTFS feed.
#                                  Shared stations are matched inside the script
#                                  (build_stop_crosswalk); no external file needed.
#
# Packages: xml2, data.table   (zip is optional, for writing the .zip file)
#   install.packages(c("xml2", "data.table", "zip"))
#
# Memory: the whole XML is loaded into memory. The 442 MB Trenitalia file
# needs about 4 GB of free RAM and takes about 5 minutes.
#
# INPUT   data/input/gtfs/IT-IT-TRENITALIA_L1.xml.gz   Trenitalia NeTEx
#         data/input/gtfs/it.trenord.gtfs.zip         Trenord GTFS
# OUTPUT  data/input/gtfs/it.gtfs.zip                 the merged feed (the work files are deleted)
#
# Usage, from the project root, with these files (several minutes):
#   Rscript Scripts/02_travel_time/OEV/IT_CH/00_netex_to_gtfs.R
# With other files (folders, not zips, for the work in between):
#   Rscript 00_netex_to_gtfs.R IT-IT-TRENITALIA_L1.xml.gz out_trenitalia
#   Rscript 00_netex_to_gtfs.R IT-IT-TRENITALIA_L1.xml.gz out_trenitalia \
#           trenord_gtfs_dir out_merged [overrides.csv]
# Or source() the file in RStudio and call the functions yourself.
# =============================================================================

suppressPackageStartupMessages({
  library(xml2)
  library(data.table)
})

# ---- small helpers -----------------------------------------------------------

# NeTEx elements live in this namespace. XPath expressions below are written
# without prefixes ("./Centroid/Location/Latitude") and nx() adds "n:" to each
# element name. (Stripping the namespace with xml_ns_strip() instead is far too
# slow on a file of this size.)
NETEX_NS <- c(n = "http://www.netex.org.uk/netex")
nx <- function(xpath) {
  xpath <- gsub("(^|/)([A-Z][A-Za-z]*)", "\\1n:\\2", xpath)
  gsub("::([A-Z])", "::n:\\1", xpath)
}
find_all   <- function(x, xpath) xml_find_all(x, nx(xpath), NETEX_NS)
find_first <- function(x, xpath) xml_find_first(x, nx(xpath), NETEX_NS)

# Text of the first child matching `xpath` for each node in `nodes` (NA if absent)
child_text <- function(nodes, xpath) {
  x <- xml_text(find_first(nodes, xpath))
  x <- trimws(x)
  x[x == ""] <- NA_character_
  x
}

# Attribute "ref" of the first child matching `xpath` for each node
child_ref <- function(nodes, xpath) xml_attr(find_first(nodes, xpath), "ref")

# "HH:MM:SS" + day offset -> GTFS time ("25:10:00" for 01:10 next day)
gtfs_time <- function(t, offset) {
  offset[is.na(offset)] <- 0L
  h <- as.integer(substr(t, 1, 2)) + 24L * as.integer(offset)
  sprintf("%02d%s", h, substr(t, 3, 8))
}

write_gtfs_table <- function(dt, dir, name) {
  dt <- copy(dt)
  for (col in names(dt)) if (is.character(dt[[col]])) set(dt, which(dt[[col]] == ""), col, NA_character_)
  fwrite(dt, file.path(dir, name), quote = "auto", na = "", eol = "\n")   # empty fields left blank
}

# Station names that are broken in Trenitalia's source file (lost accent).
# Matched by the name without its broken last character, so the fix works
# whatever the locale / encoding of the R session.
FIX_NAMES <- data.table(
  prefix = c("CIRI", "Ciri", "ANN", "Ann", "Macerata Universit", "Palermo Libert"),
  fixed  = c("CIRI\u00C8", "CIRI\u00C8", "ANN\u00C0", "ANN\u00C0",
             "MACERATA UNIVERSIT\u00C0", "PALERMO LIBERT\u00C0")
)
fix_station_names <- function(x) {
  bad <- rawToChar(as.raw(c(0xEF, 0xBF, 0xBD)))      # UTF-8 bytes of U+FFFD
  broken <- grepl(bad, x, fixed = TRUE, useBytes = TRUE)
  if (!any(broken)) return(x)
  stem <- vapply(strsplit(x[broken], bad, fixed = TRUE, useBytes = TRUE), `[`, "", 1)
  repl <- FIX_NAMES$fixed[match(stem, FIX_NAMES$prefix)]
  x[broken] <- ifelse(is.na(repl), x[broken], repl)
  x
}

# Stations whose coordinates are wrong in Trenitalia's source file.
# 830009043 "Casalnuovo(new)" is at 40.544, 14.194 (in the Gulf of Naples) in the source; it is the new RFI station
# of Casalnuovo between "Traccia" and "Napoli Afragola" (position from OpenStreetMap, Wikidata Q139928982).
FIX_COORDS <- data.table(stop_id = "830009043", stop_lat = 40.912150, stop_lon = 14.328072)

# Route colours used for the Trenitalia train categories
ROUTE_COLORS <- c(FR = "D7262E", FA = "7F8C99", FB = "C48A12", IC = "2A5DB0",
                  ICN = "4B3A9E", EC = "0E8B8F", EN = "8A3F9C", EXP = "6B6B2E",
                  RV = "E2731B", REG = "3C8C3A", DIR = "8C6239", MET = "C23C86",
                  SFM = "3F93C9", BUS = "9A8670")

# =============================================================================
# Step 1: NeTEx -> GTFS
# =============================================================================
netex_to_gtfs <- function(netex_file, out_dir, write_zip = TRUE) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  
  message("Reading XML (this takes a while and several GB of RAM) ...")
  doc <- read_xml(netex_file, options = c("HUGE", "NOBLANKS"))  # .gz is read directly
  
  # ---- stations ---------------------------------------------------------------
  message("Stations ...")
  sp <- find_all(doc, "//StopPlace")
  stops <- data.table(
    stopplace_id = xml_attr(sp, "id"),
    stop_id      = child_text(sp, "./PrivateCode"),
    stop_name    = child_text(sp, "./Name"),
    stop_lat     = as.numeric(child_text(sp, "./Centroid/Location/Latitude")),
    stop_lon     = as.numeric(child_text(sp, "./Centroid/Location/Longitude"))
  )
  stops[, stop_name := fix_station_names(stop_name)]
  stops[FIX_COORDS, on = "stop_id", `:=`(stop_lat = i.stop_lat, stop_lon = i.stop_lon)]  
  # ScheduledStopPoint -> StopPlace
  psa <- find_all(doc, "//PassengerStopAssignment")
  ssp2sp <- data.table(ssp_id       = child_ref(psa, "./ScheduledStopPointRef"),
                       stopplace_id = child_ref(psa, "./StopPlaceRef"))
  
  # ---- lines (= train categories) -> routes -----------------------------------
  message("Lines and journey patterns ...")
  ln <- find_all(doc, "//Line")
  lines <- data.table(
    line_id     = xml_attr(ln, "id"),
    line_name   = child_text(ln, "./Name"),
    public_code = child_text(ln, "./PublicCode"),
    mode        = child_text(ln, "./TransportMode")
  )
  # PublicCode looks like "0083_FR": keep the part after the first "_"
  lines[, short := ifelse(!is.na(public_code) & grepl("_", public_code),
                          sub("^[^_]*_", "", public_code),
                          fifelse(is.na(public_code), line_name, public_code))]
  lines[, route_id := paste0("TI_", short)]
  
  # Stop points inside journey patterns (with boarding / alighting flags)
  spj <- find_all(doc, "//StopPointInJourneyPattern")
  spjp <- data.table(
    spjp_id   = xml_attr(spj, "id"),
    ssp_id    = child_ref(spj, "./ScheduledStopPointRef"),
    boarding  = child_text(spj, "./ForBoarding"),
    alighting = child_text(spj, "./ForAlighting")
  )
  spjp[, pickup_type   := fifelse(!is.na(boarding)  & boarding  == "false", 1L, 0L)]
  spjp[, drop_off_type := fifelse(!is.na(alighting) & alighting == "false", 1L, 0L)]
  
  # Journey pattern -> line
  sjp <- find_all(doc, "//ServiceJourneyPattern")
  pat_line <- data.table(pattern_id = xml_attr(sjp, "id"),
                         line_id    = child_ref(sjp, "./RouteView/LineRef"))
  
  # ---- calendars ----------------------------------------------------------------
  message("Calendars ...")
  uo <- find_all(doc, "//UicOperatingPeriod")
  uop <- data.table(op_id     = xml_attr(uo, "id"),
                    from_date = as.Date(substr(child_text(uo, "./FromDate"), 1, 10)),
                    bits      = child_text(uo, "./ValidDayBits"))
  # One row per operating date: bit i = 1 means the service runs on from_date + i - 1
  op_dates <- uop[, {
    b <- which(strsplit(bits, "", fixed = TRUE)[[1]] == "1")
    list(date = from_date + b - 1L)
  }, by = op_id]
  
  dta <- find_all(doc, "//DayTypeAssignment")
  dt_op <- data.table(daytype_id = child_ref(dta, "./DayTypeRef"),
                      op_id      = child_ref(dta, "./OperatingPeriodRef"))
  dt_op <- dt_op[!is.na(op_id)]
  daytype_dates <- unique(merge(dt_op, op_dates, by = "op_id",
                                allow.cartesian = TRUE)[, .(daytype_id, date)])
  
  # ---- service journeys -> trips ------------------------------------------------
  message("Service journeys ...")
  sj <- find_all(doc, "//ServiceJourney")
  journeys <- data.table(
    journey_id = xml_attr(sj, "id"),
    train_no   = child_text(sj, "./Name"),
    pattern_id = child_ref(sj, "./ServiceJourneyPatternRef"),
    ord        = seq_along(sj)
  )
  # A journey can reference several day types: collect all of them
  sj_dt <- find_all(doc, "//ServiceJourney//DayTypeRef")
  journey_daytypes <- data.table(
    journey_id = xml_attr(find_first(sj_dt, "ancestor::ServiceJourney"), "id"),
    daytype_id = xml_attr(sj_dt, "ref")
  )
  
  # Operating dates per journey, then one service_id per distinct set of dates
  jd <- unique(merge(journey_daytypes, daytype_dates, by = "daytype_id",
                     allow.cartesian = TRUE)[, .(journey_id, date)])
  setorder(jd, journey_id, date)
  jkey <- jd[, .(date_key = paste(format(date, "%Y%m%d"), collapse = " ")), by = journey_id]
  journeys <- merge(journeys, jkey, by = "journey_id", all.x = TRUE)
  setorder(journeys, ord)
  n_nodates <- sum(is.na(journeys$date_key))
  journeys <- journeys[!is.na(date_key)]
  keys <- unique(journeys$date_key)                               # first-appearance order
  services <- data.table(date_key = keys, service_id = paste0("TI_S", seq_along(keys)))
  journeys <- merge(journeys, services, by = "date_key")
  setorder(journeys, ord)
  
  # Route and trip_id = TI_<category>_<train number>_<n>
  journeys <- merge(journeys, pat_line, by = "pattern_id")
  journeys <- merge(journeys, lines[, .(line_id, short, route_id)], by = "line_id")
  setorder(journeys, ord)
  journeys[, n := seq_len(.N), by = train_no]
  journeys[, trip_id := paste0("TI_", short, "_", train_no, "_", n)]
  
  # ---- passing times -> stop_times ----------------------------------------------
  message("Passing times ...")
  tpt <- find_all(doc, "//ServiceJourney//TimetabledPassingTime")
  pt <- data.table(
    journey_id = xml_attr(find_first(tpt, "ancestor::ServiceJourney"), "id"),
    spjp_id    = child_ref(tpt, "./StopPointInJourneyPatternRef"),
    arr        = child_text(tpt, "./ArrivalTime"),
    dep        = child_text(tpt, "./DepartureTime"),
    arr_off    = as.integer(child_text(tpt, "./ArrivalDayOffset")),
    dep_off    = as.integer(child_text(tpt, "./DepartureDayOffset")),
    pos        = seq_along(tpt)
  )
  rm(doc); invisible(gc())
  
  # First stop has only a departure, last stop only an arrival: fill from each other
  pt[is.na(arr), `:=`(arr = dep, arr_off = dep_off)]
  pt[is.na(dep), `:=`(dep = arr, dep_off = arr_off)]
  pt[is.na(arr_off), arr_off := dep_off]
  pt[is.na(dep_off), dep_off := arr_off]
  pt[, `:=`(arrival_time   = gtfs_time(arr, arr_off),
            departure_time = gtfs_time(dep, dep_off))]
  setorder(pt, pos)
  pt[, stop_sequence := seq_len(.N), by = journey_id]
  
  # Drop journeys with fewer than 2 stops
  nstops <- pt[, .N, by = journey_id]
  n_short <- sum(journeys$journey_id %in% nstops[N < 2, journey_id])
  journeys <- journeys[journey_id %in% nstops[N >= 2, journey_id]]
  
  # Resolve stop point -> scheduled stop point -> station code
  pt <- merge(pt, spjp[, .(spjp_id, ssp_id, pickup_type, drop_off_type)], by = "spjp_id")
  pt <- merge(pt, ssp2sp, by = "ssp_id")
  pt <- merge(pt, stops[, .(stopplace_id, stop_id)], by = "stopplace_id")
  pt <- merge(pt, journeys[, .(journey_id, trip_id, ord)], by = "journey_id")
  setorder(pt, ord, stop_sequence)
  
  # ---- write GTFS ---------------------------------------------------------------
  message("Writing GTFS ...")
  agency <- data.table(agency_id = "TI", agency_name = "Trenitalia",
                       agency_url = "https://www.trenitalia.com",
                       agency_timezone = "Europe/Rome", agency_lang = "it")
  
  routes <- lines[, .(route_id, agency_id = "TI", route_short_name = short,
                      route_long_name = line_name,
                      route_type = fifelse(!is.na(mode) & mode == "bus", 3L, 2L),
                      route_color = fifelse(short %in% names(ROUTE_COLORS),
                                            ROUTE_COLORS[short], "006633"),
                      route_text_color = "FFFFFF")]
  
  trips <- journeys[, .(route_id, service_id, trip_id, trip_short_name = train_no,
                        netex_journey_id = journey_id)]
  
  stop_times <- pt[, .(trip_id, arrival_time, departure_time, stop_id,
                       stop_sequence, pickup_type, drop_off_type)]
  
  cal <- merge(jd, journeys[, .(journey_id, service_id)], by = "journey_id")
  cal <- unique(cal[, .(service_id, date)])
  cal[, sid_num := as.integer(sub("TI_S", "", service_id))]
  setorder(cal, sid_num, date)
  calendar_dates <- cal[, .(service_id, date = format(date, "%Y%m%d"), exception_type = 1L)]
  
  write_gtfs_table(agency, out_dir, "agency.txt")
  write_gtfs_table(stops[, .(stop_id, stop_name,
                             stop_lat = sprintf("%.6f", stop_lat),
                             stop_lon = sprintf("%.6f", stop_lon))], out_dir, "stops.txt")
  write_gtfs_table(routes, out_dir, "routes.txt")
  write_gtfs_table(trips, out_dir, "trips.txt")
  write_gtfs_table(stop_times, out_dir, "stop_times.txt")
  write_gtfs_table(calendar_dates, out_dir, "calendar_dates.txt")
  
  rng <- range(cal$date)
  message(sprintf(paste("Done: %d stops, %d routes, %d trips, %d stop_times, %d services,",
                        "dates %s to %s. Skipped: %d without dates, %d with < 2 stops."),
                  nrow(stops), nrow(routes), nrow(trips), nrow(stop_times),
                  length(keys), rng[1], rng[2], n_nodates, n_short))
  
  if (write_zip) zip_gtfs(out_dir)
  invisible(list(stops = stops, routes = routes, trips = trips,
                 stop_times = stop_times, calendar_dates = calendar_dates))
}

# Zip all .txt files of a folder (files at the zip root). Default file: <folder>.zip next to the folder.
zip_gtfs <- function(dir, zipfile = NULL) {
  files <- list.files(dir, pattern = "\\.txt$", full.names = TRUE)
  dir <- normalizePath(dir)
  if (is.null(zipfile)) zipfile <- file.path(dirname(dir), paste0(basename(dir), ".zip"))
  dir.create(dirname(zipfile), showWarnings = FALSE, recursive = TRUE)
  zipfile <- file.path(normalizePath(dirname(zipfile)), basename(zipfile))
  if (file.exists(zipfile)) file.remove(zipfile)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zip(zipfile, files = basename(files), root = dir)
  } else {
    utils::zip(zipfile, files = files, flags = "-jq")   # needs a zip program on PATH
  }
  message("Wrote ", zipfile)
}

# =============================================================================
# Step 2a: station crosswalk Trenord -> Trenitalia, built from the two feeds
#
# Trenord stop ids are RFI station codes ("S01700"); Trenitalia's NeTEx uses the
# same 5 digits behind a country code ("830001700" Italy, "850005300" Switzerland).
# Rules, applied to each Trenord stop in this order:
#   1. override   an entry in `overrides` (optional manual corrections)
#   2. code       S + 5 digits -> 8300 + digits, if that Trenitalia station exists
#                 AND is within max_code_km OR has a compatible name
#   3. code_ch    same with the Swiss prefix 8500 (Lugano, Bellinzona, ...); a failed attempt is not reported,
#                 as most Italian stops have no Swiss station with that code
#   4. name_location  no code match: a Trenitalia station within max_name_m metres
#                 whose name is identical after normalisation (e.g. Trenord's own
#                 code S09999 "Brescia" -> BRESCIA)
#   5. none       kept as a separate Trenord-only stop
# A code match that fails the distance/name test is rejected and reported:
# some Swiss stops share digits with unrelated Italian stations
# (Lugano Paradiso S05301 vs BUTTAPIETRA 830005301).
# =============================================================================

# Upper case, accents removed, only letters and digits ("Sant'Angelo L." -> "SANTANGELOL")
normalise_name <- function(x) {
  x <- enc2utf8(x)
  x <- chartr("\u00C0\u00C1\u00C8\u00C9\u00CC\u00CD\u00D2\u00D3\u00D9\u00DA\u00E0\u00E1\u00E8\u00E9\u00EC\u00ED\u00F2\u00F3\u00F9\u00FA",
              "AAEEIIOOUUaaeeiioouu", x)
  x <- iconv(x, "UTF-8", "ASCII", sub = "")
  gsub("[^A-Z0-9]", "", toupper(x))
}

# Names compatible: equal, or one contained in the other
# ("DESENZANO" / "Desenzano Del Garda-Sirmione", "BOLOGNA" / "BOLOGNA C.LE")
names_compatible <- function(a, b) {
  a <- normalise_name(a); b <- normalise_name(b)
  a == b | mapply(grepl, a, b, fixed = TRUE) | mapply(grepl, b, a, fixed = TRUE)
}

# Distance in km between points (vectorised)
dist_km <- function(lat1, lon1, lat2, lon2) {
  r <- pi / 180
  x <- (lon2 - lon1) * r * cos((lat1 + lat2) / 2 * r)
  y <- (lat2 - lat1) * r
  6371 * sqrt(x^2 + y^2)
}

build_stop_crosswalk <- function(ti_stops, tn_stops, overrides = NULL,
                                 max_code_km = 2, max_name_m = 300) {
  ti <- ti_stops[, .(ti_id = stop_id, ti_name = stop_name,
                     ti_lat = as.numeric(stop_lat), ti_lon = as.numeric(stop_lon))]
  xw <- tn_stops[, .(gtfs_stop_id = stop_id, gtfs_stop_name = stop_name,
                     lat = as.numeric(stop_lat), lon = as.numeric(stop_lon))]
  xw[, `:=`(trenitalia_stop_id = NA_character_, trenitalia_stop_name = NA_character_,
            distance_km = NA_real_, match_type = "none", note = "")]
  
  # --- rules 2 and 3: station code, Italian then Swiss prefix
  digits <- sub("^S(\\d{5})$", "\\1", xw$gtfs_stop_id)
  has_code <- grepl("^S\\d{5}$", xw$gtfs_stop_id)
  for (pref in c(code = "8300", code_ch = "8500")) {
    type <- names(which(c(code = "8300", code_ch = "8500") == pref))
    i <- which(has_code & xw$match_type == "none")
    if (!length(i)) next
    cand <- paste0(pref, digits[i])
    j <- match(cand, ti$ti_id)
    ok <- !is.na(j)
    i <- i[ok]; j <- j[ok]
    d <- dist_km(xw$lat[i], xw$lon[i], ti$ti_lat[j], ti$ti_lon[j])
    good <- d <= max_code_km | names_compatible(xw$gtfs_stop_name[i], ti$ti_name[j])
    xw[i[good], `:=`(trenitalia_stop_id = ti$ti_id[j[good]], trenitalia_stop_name = ti$ti_name[j[good]],
                     distance_km = round(d[good], 3), match_type = type)]
    far <- good & d > max_code_km
    if (any(far)) xw[i[far], note := sprintf("names agree; coordinates %.1f km apart", d[far])]
    bad <- !good
    if (type == "code" && any(bad)) xw[i[bad], note := paste0(note, sprintf(
      "code %s is %s, %.0f km away: rejected. ", ti$ti_id[j[bad]], ti$ti_name[j[bad]], d[bad]))]
  }
  
  # --- rule 4: same name, very close, no code match
  i <- which(xw$match_type == "none")
  if (length(i)) {
    ti_norm <- normalise_name(ti$ti_name)
    for (k in i) {
      d <- dist_km(xw$lat[k], xw$lon[k], ti$ti_lat, ti$ti_lon)
      j <- which(d <= max_name_m / 1000 & ti_norm == normalise_name(xw$gtfs_stop_name[k]))
      if (length(j)) {
        j <- j[which.min(d[j])]
        xw[k, `:=`(trenitalia_stop_id = ti$ti_id[j], trenitalia_stop_name = ti$ti_name[j],
                   distance_km = round(d[j], 3), match_type = "name_location",
                   note = paste0(note, "Trenord-only code; same name and location"))]
      }
    }
  }
  
  # --- rule 1: manual overrides win (empty trenitalia_stop_id = force no match)
  if (!is.null(overrides) && nrow(overrides)) {
    ov <- as.data.table(overrides)[, .(trenord_stop_id = as.character(trenord_stop_id),
                                       trenitalia_stop_id = as.character(trenitalia_stop_id))]
    ov[is.na(trenitalia_stop_id), trenitalia_stop_id := ""]
    for (r in seq_len(nrow(ov))) {
      k <- which(xw$gtfs_stop_id == ov$trenord_stop_id[r])
      if (!length(k)) { warning("override for unknown Trenord stop ", ov$trenord_stop_id[r]); next }
      t_id <- ov$trenitalia_stop_id[r]
      if (t_id == "") {
        xw[k, `:=`(trenitalia_stop_id = NA_character_, trenitalia_stop_name = NA_character_,
                   distance_km = NA_real_, match_type = "override", note = "forced: no match")]
      } else {
        j <- match(t_id, ti$ti_id)
        if (is.na(j)) { warning("override target not in Trenitalia stops: ", t_id); next }
        xw[k, `:=`(trenitalia_stop_id = t_id, trenitalia_stop_name = ti$ti_name[j],
                   distance_km = round(dist_km(lat, lon, ti$ti_lat[j], ti$ti_lon[j]), 3),
                   match_type = "override", note = "manual override")]
      }
    }
  }
  xw[, note := trimws(note)]
  xw[, c("lat", "lon") := NULL]
  xw[]
}

# =============================================================================
# Step 2b (optional): merge with the Trenord GTFS feed
#
# trenord_dir:  folder with Trenord's GTFS .txt files
# overrides:    optional manual corrections to the station matching: a CSV path
#               or data.frame with columns trenord_stop_id, trenitalia_stop_id
#               (leave trenitalia_stop_id empty to force "no match")
# Shared stations get the Trenitalia stop_id and keep Trenitalia's coordinates.
# All Trenord route, trip and service ids are prefixed with "TN_".
# The crosswalk used is written to <out_dir>/trenord_trenitalia_stop_crosswalk.csv
# (it is not part of the GTFS zip).
# =============================================================================
merge_with_trenord <- function(ti_dir, trenord_dir, out_dir, overrides = NULL, write_zip = TRUE, zipfile = NULL) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  rd <- function(d, f) fread(file.path(d, f), colClasses = "character",
                             encoding = "UTF-8", na.strings = NULL)
  
  ti_stops <- rd(ti_dir, "stops.txt")
  tn_stops <- rd(trenord_dir, "stops.txt")
  
  if (is.character(overrides)) overrides <- fread(overrides, colClasses = "character", na.strings = "")
  xw <- build_stop_crosswalk(ti_stops, tn_stops, overrides)
  fwrite(xw, file.path(out_dir, "trenord_trenitalia_stop_crosswalk.csv"), na = "")
  cnt <- xw[, .N, by = match_type]
  message("Station crosswalk: ", paste(sprintf("%s %d", cnt$match_type, cnt$N), collapse = ", "))
  rej <- xw[grepl("rejected", note)]
  if (nrow(rej)) message("  Italian station code belongs to another station, so no match (kept as Trenord stops): ",
                         paste(sprintf("%s %s", rej$gtfs_stop_id, rej$gtfs_stop_name), collapse = "; "))
  
  tn_stop <- function(s) {
    m <- xw$trenitalia_stop_id[match(s, xw$gtfs_stop_id)]
    fifelse(is.na(m), s, m)
  }
  
  # stops: all Trenitalia stops + Trenord stops not mapped to a Trenitalia one
  tn_stops[, stop_id := tn_stop(stop_id)]
  tn_stops <- tn_stops[!stop_id %in% ti_stops$stop_id, .(stop_id, stop_name, stop_lat, stop_lon)]
  stops <- rbind(ti_stops, tn_stops)
  stopifnot(!anyDuplicated(stops$stop_id))
  
  ti_agency <- rd(ti_dir, "agency.txt")
  tn_agency <- rd(trenord_dir, "agency.txt")
  agency <- rbind(ti_agency,
                  data.table(agency_id = "TN", agency_name = tn_agency$agency_name,
                             agency_url = "https://www.trenord.it",
                             agency_timezone = tn_agency$agency_timezone, agency_lang = "it"))
  
  tn_routes <- rd(trenord_dir, "routes.txt")
  tn_routes[, `:=`(route_id = paste0("TN_", route_id), agency_id = "TN")]
  routes <- rbind(rd(ti_dir, "routes.txt"), tn_routes, fill = TRUE)
  setcolorder(routes, c("route_id", "agency_id", "route_short_name", "route_long_name",
                        "route_type", "route_color", "route_text_color", "route_url"))
  
  tn_trips <- rd(trenord_dir, "trips.txt")
  trips <- rbind(rd(ti_dir, "trips.txt")[, .(route_id, service_id, trip_id, trip_short_name)],
                 tn_trips[, .(route_id = paste0("TN_", route_id),
                              service_id = paste0("TN_", service_id),
                              trip_id = paste0("TN_", trip_id), trip_short_name)])
  
  tn_st <- rd(trenord_dir, "stop_times.txt")
  stop_times <- rbind(rd(ti_dir, "stop_times.txt"),
                      tn_st[, .(trip_id = paste0("TN_", trip_id), arrival_time, departure_time,
                                stop_id = tn_stop(stop_id), stop_sequence,
                                pickup_type = "", drop_off_type = "")])
  
  tn_cd <- rd(trenord_dir, "calendar_dates.txt")
  calendar_dates <- rbind(rd(ti_dir, "calendar_dates.txt"),
                          tn_cd[, .(service_id = paste0("TN_", service_id), date, exception_type)])
  
  rng <- range(calendar_dates$date)
  feed_info <- data.table(feed_publisher_name = "Merged Trenitalia (NeTEx) + Trenord (GTFS)",
                          feed_publisher_url = "https://www.trenitalia.com", feed_lang = "it",
                          feed_start_date = rng[1], feed_end_date = rng[2],
                          feed_version = format(Sys.Date(), "%Y-%m-%d"))
  
  write_gtfs_table(agency, out_dir, "agency.txt")
  write_gtfs_table(stops, out_dir, "stops.txt")
  write_gtfs_table(routes, out_dir, "routes.txt")
  write_gtfs_table(trips, out_dir, "trips.txt")
  write_gtfs_table(stop_times, out_dir, "stop_times.txt")
  write_gtfs_table(calendar_dates, out_dir, "calendar_dates.txt")
  write_gtfs_table(feed_info, out_dir, "feed_info.txt")
  message(sprintf("Merged: %d agencies, %d stops, %d routes, %d trips, %d stop_times, dates %s to %s",
                  nrow(agency), nrow(stops), nrow(routes), nrow(trips), nrow(stop_times),
                  rng[1], rng[2]))
  if (write_zip) zip_gtfs(out_dir, zipfile)
  invisible(TRUE)
}

# =============================================================================
# Command line entry point
# =============================================================================
if (!interactive() && sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) == 0) {   # the project's files, work files in a temporary folder
    gtfs_dir <- "data/input/gtfs"
    work <- tempfile("it_gtfs_")
    unzip(file.path(gtfs_dir, "it.trenord.gtfs.zip"), exdir = file.path(work, "trenord"))
    netex_to_gtfs(file.path(gtfs_dir, "IT-IT-TRENITALIA_L1.xml.gz"), file.path(work, "trenitalia"), write_zip = FALSE)
    merge_with_trenord(file.path(work, "trenitalia"), file.path(work, "trenord"), file.path(work, "merged"),
                       zipfile = file.path(gtfs_dir, "it.gtfs.zip"))
    unlink(work, recursive = TRUE)
  } else if (length(args) %in% c(2, 4, 5)) {
    netex_to_gtfs(args[1], args[2], write_zip = length(args) == 2)
    if (length(args) >= 4)
      merge_with_trenord(args[2], args[3], args[4],
                         overrides = if (length(args) == 5) args[5] else NULL)
  } else {
    cat("Usage:\n",
        "  Rscript 00_netex_to_gtfs.R     (project files in data/input/gtfs, writes it.gtfs.zip)\n",
        "  Rscript 00_netex_to_gtfs.R <netex.xml[.gz]> <out_dir>\n",
        "  Rscript 00_netex_to_gtfs.R <netex.xml[.gz]> <out_dir> <trenord_gtfs_dir> <merged_out_dir> [overrides.csv]\n")
    quit(status = 1)
  }
}
