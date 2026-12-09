# ============================================================
# 01_clean_de_gtfs.R
# Makes the German GTFS feed small enough for r5r to build the network:
#   1. only the trips running on the routing date (config.yml: pt$departure_date) or on the day after are kept (the
#      day after because afternoon trips can arrive after midnight). Travel times are not affected.
#   2. buses are kept only within BUS_KM of Switzerland. With all German bus stops (about 400,000) r5r runs out of
#      memory. Trains, trams, metros and boats are kept everywhere.
#
# INPUT   data/input/gtfs/de.gtfs.zip           all of Germany, all modes (https://download.gtfs.de/germany/free/latest.zip)
# OUTPUT  data/output/gtfs/de.gtfs.clean.zip    used by 02_pt_r5r_ch_de_build_network.R
#
# Run again after changing the feed or pt$departure_date (then rebuild the network).
# Run from the project root, after ../00_clean_CH_gtfs.R:
#   source("Scripts/02_travel_time/OEV/DE_CH/01_clean_de_gtfs.R")
# ============================================================

source("Scripts/00_setup.R")   # sets the project root; provides cfg, log_msg, ensure_dir; loads data.table

# ---- Settings -----------------------------------------------------------
IN_ZIP   <- "data/input/gtfs/de.gtfs.zip"
OUT_ZIP  <- "data/output/gtfs/de.gtfs.clean.zip"
WORK_DIR <- file.path(tempdir(), "de_clean")   # unzip location (~3 GB free space needed)
DAYS     <- as.Date(cfg$pt$departure_date) + 0:1
BUS_KM   <- 50                                  # buses are kept within this distance of Switzerland
BUS_TYPES <- as.character(c(3, 700:716))        # GTFS route_type codes for buses
LAU_GPKG <- "data/input/gpkg/LAU_RG_01M_2024_4326.gpkg"   # commune borders, for the Swiss border
ensure_dir(dirname(OUT_ZIP))

# ---- Unzip ----------------------------------------------------------------
stopifnot(file.exists(IN_ZIP))
unlink(WORK_DIR, recursive = TRUE); dir.create(WORK_DIR, recursive = TRUE)
unzip(IN_ZIP, exdir = WORK_DIR, junkpaths = TRUE)
unlink(file.path(WORK_DIR, "attributions.txt"))   # not used by r5r

# Everything as text, so ids, times and dates are written back unchanged
read_file  <- function(name) fread(file.path(WORK_DIR, name), colClasses = "character", na.strings = "", encoding = "UTF-8")
write_file <- function(table, name) fwrite(table, file.path(WORK_DIR, name), na = "", quote = "auto")

# ---- Services running on the two days ------------------------------------------
calendar   <- read_file("calendar.txt")
exceptions <- read_file("calendar_dates.txt")

running_on <- function(day) {
  d8      <- format(day, "%Y%m%d")
  weekday <- c("sunday", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday")[as.POSIXlt(day)$wday + 1]
  regular <- calendar[start_date <= d8 & end_date >= d8 & get(weekday) == "1", service_id]
  added   <- exceptions[date == d8 & exception_type == "1", service_id]
  removed <- exceptions[date == d8 & exception_type == "2", service_id]
  setdiff(union(regular, added), removed)
}
services <- unique(unlist(lapply(DAYS, running_on)))
if (!length(running_on(DAYS[1]))) stop("The German feed has no service on ", DAYS[1], ": update the feed or pt$departure_date.")

# ---- Keep only what those services use ----------------------------------------
trips <- read_file("trips.txt")
n_all <- nrow(trips)
trips <- trips[service_id %in% services]
log_msg(sprintf("Trips running on %s or %s: %d of %d", DAYS[1], DAYS[2], nrow(trips), n_all))

stop_times <- read_file("stop_times.txt")[trip_id %in% trips$trip_id]
stops      <- read_file("stops.txt")
routes     <- read_file("routes.txt")

# ---- Buses: only the part near Switzerland --------------------------------------
bus_trips <- trips[route_id %in% routes[route_type %in% BUS_TYPES, route_id], trip_id]
swiss <- sf::st_read(LAU_GPKG, quiet = TRUE, query = sprintf(
  "SELECT geom FROM \"%s\" WHERE CNTR_CODE = 'CH'", sf::st_layers(LAU_GPKG)$name[1]))
swiss <- sf::st_union(sf::st_transform(swiss, 3035))   # 3035: European grid in metres
bus_stops <- stops[stop_id %in% stop_times[trip_id %in% bus_trips, stop_id]]
points <- sf::st_transform(sf::st_as_sf(data.frame(lon = as.numeric(bus_stops$stop_lon), lat = as.numeric(bus_stops$stop_lat)),
                                        coords = c("lon", "lat"), crs = 4326), 3035)
near <- bus_stops$stop_id[lengths(sf::st_is_within_distance(points, swiss, BUS_KM * 1000)) > 0]
stop_times <- stop_times[!trip_id %in% bus_trips | stop_id %in% near]

kept <- stop_times[, .N, by = trip_id][N >= 2, trip_id]   # a trip needs at least two stops
stop_times <- stop_times[trip_id %in% kept]
trips      <- trips[trip_id %in% kept]
log_msg(sprintf("After keeping buses only within %d km of Switzerland: %d trips, %d stops",
                BUS_KM, nrow(trips), uniqueN(stop_times$stop_id)))

used       <- unique(stop_times$stop_id)
stops      <- stops[stop_id %in% c(used, stops[stop_id %in% used, parent_station])]   # with their parent stations

routes <- routes[route_id %in% trips$route_id]
agency <- read_file("agency.txt")[agency_id %in% routes$agency_id]

write_file(trips, "trips.txt")
write_file(stop_times, "stop_times.txt")
write_file(stops, "stops.txt")
write_file(routes, "routes.txt")
write_file(agency, "agency.txt")
write_file(calendar[service_id %in% trips$service_id], "calendar.txt")
write_file(exceptions[service_id %in% trips$service_id], "calendar_dates.txt")

# ---- Write ----------------------------------------------------------------
if (file.exists(OUT_ZIP)) file.remove(OUT_ZIP)
zip::zip(normalizePath(OUT_ZIP, winslash = "/", mustWork = FALSE), files = list.files(WORK_DIR), root = WORK_DIR)
log_msg(sprintf("Done: %s (%.0f MB, %d stop times)", OUT_ZIP, file.size(OUT_ZIP) / 1e6, nrow(stop_times)))
unlink(WORK_DIR, recursive = TRUE)
