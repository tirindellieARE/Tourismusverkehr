# ============================================================
# 01_clean_at_gtfs.R
# Makes the Austrian GTFS feed ready for r5r:
#   1. the zip keeps its files in a subfolder (GTFS_Fahrplan_2026/), which r5r cannot read: they are written to the
#      top level of the new zip.
#   2. only the trips running on the routing date (config.yml: pt$departure_date) or on the day after are kept (the
#      day after because afternoon trips can arrive after midnight). Travel times are not affected.
#   3. shapes.txt (670 MB), pathways.txt and levels.txt are left out: r5r does not use them.
# The feed has about 270 routes, almost all trains of the OeBB (14 bus routes). There are no regional buses or city
# transport in it.
#
# INPUT   data/input/gtfs/at.gtfs.zip           Austria (timetable 2026, valid 14 Dec 2025 - 12 Dec 2026)
# OUTPUT  data/output/gtfs/at.gtfs.clean.zip    used by 02_pt_r5r_ch_at_build_network.R
#
# Run again after changing the feed or pt$departure_date (then rebuild the network).
# Run from the project root, after ../00_clean_CH_gtfs.R:
#   source("Scripts/02_travel_time/OEV/AT_CH/01_clean_at_gtfs.R")
# ============================================================

source("Scripts/00_setup.R")   # sets the project root; provides cfg, log_msg, ensure_dir; loads data.table

# ---- Settings -----------------------------------------------------------
IN_ZIP   <- "data/input/gtfs/at.gtfs.zip"
OUT_ZIP  <- "data/output/gtfs/at.gtfs.clean.zip"
WORK_DIR <- file.path(tempdir(), "at_clean")   # unzip location
DAYS     <- as.Date(cfg$pt$departure_date) + 0:1
KEEP_FILES <- c("agency.txt", "calendar.txt", "calendar_dates.txt", "routes.txt", "stops.txt", "stop_times.txt", "trips.txt")
ensure_dir(dirname(OUT_ZIP))

# ---- Unzip (only the tables r5r needs, without their subfolder) ----------------
stopifnot(file.exists(IN_ZIP))
unlink(WORK_DIR, recursive = TRUE); dir.create(WORK_DIR, recursive = TRUE)
listed <- unzip(IN_ZIP, list = TRUE)$Name
wanted <- listed[basename(listed) %in% KEEP_FILES]
if (!all(KEEP_FILES %in% basename(wanted))) stop("Missing table(s) in ", IN_ZIP, ": ", paste(setdiff(KEEP_FILES, basename(wanted)), collapse = ", "))
unzip(IN_ZIP, files = wanted, exdir = WORK_DIR, junkpaths = TRUE)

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
if (!length(running_on(DAYS[1]))) stop("The Austrian feed has no service on ", DAYS[1], ": update the feed or pt$departure_date.")

# ---- Keep only what those services use ----------------------------------------
trips <- read_file("trips.txt")
n_all <- nrow(trips)
trips <- trips[service_id %in% services]
log_msg(sprintf("Trips running on %s or %s: %d of %d", DAYS[1], DAYS[2], nrow(trips), n_all))

stop_times <- read_file("stop_times.txt")[trip_id %in% trips$trip_id]
stops      <- read_file("stops.txt")
routes     <- read_file("routes.txt")

kept <- stop_times[, .N, by = trip_id][N >= 2, trip_id]   # a trip needs at least two stops
stop_times <- stop_times[trip_id %in% kept]
trips      <- trips[trip_id %in% kept]

used  <- unique(stop_times$stop_id)
stops <- stops[stop_id %in% c(used, stops[stop_id %in% used, parent_station])]   # with their parent stations
if ("level_id" %in% names(stops)) stops[, level_id := NULL]                       # levels.txt is not written

routes <- routes[route_id %in% trips$route_id]
agency <- read_file("agency.txt")[agency_id %in% routes$agency_id]
if ("shape_id" %in% names(trips)) trips[, shape_id := NULL]                       # shapes.txt is not written
log_msg(sprintf("Kept: %d trips, %d routes, %d stops", nrow(trips), nrow(routes), nrow(stops)))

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
