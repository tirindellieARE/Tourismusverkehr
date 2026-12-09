# ============================================================
# 01_pt_r5r_ch_it_build_network.R
# Builds the r5r network used to route the Italian-origin trips: streets of Italy, Switzerland and Austria,
# and the Swiss and Italian timetables. No routing here.
#
# GEOGRAPHIC SCOPE
#   The Italian origins and their destinations, plus a margin (config.yml: bbox_pad_deg). All of Italy together would
#   be about 1,235,000 km^2, over R5's limit of 975,000 km^2. So only the origins at or north of
#   config.yml: oev_ch_it$min_origin_lat are used (the same filter is in 02_pt_r5r_ch_it_route_all.R); trips from
#   further south (Sicily, Calabria, ...) are not routed. A smaller value gives a larger, slower network.
#   Austria's streets are included so that destinations at the eastern end of Graubuenden (Samnaun, ...) are not
#   cut off from the road network.
#
# INPUT   data/input/osm/italy-latest.osm.pbf, switzerland-latest.osm.pbf, austria-latest.osm.pbf  (Geofabrik)
#         data/output/gtfs/ch.freqfixed.gtfs.zip   from ../00_clean_CH_gtfs.R
#         data/input/gtfs/it.gtfs.zip              Italian timetable (Trenitalia + Trenord), used as it is
# OUTPUT  data/r5_rail_ch_it/                      the network (network.dat) and the feeds in it
#
# The network is built if it does not exist yet. Set BUILD_NETWORK <- TRUE to build it again (after changing
# the feeds or the trips). Building takes a long time and a lot of memory (config.yml: java_max_mem).
#
# Run in a FRESH R session from the project root:
#   source("Scripts/02_travel_time/OEV/IT_CH/01_pt_r5r_ch_it_build_network.R")
# ============================================================

# Java memory has to be set before r5r is loaded
options(java.parameters = paste0("-Xmx", yaml::read_yaml("Scripts/config.yml")$java_max_mem))
source("Scripts/00_setup.R")   # sets the project root; provides cfg, log_msg, ensure_dir; loads data.table
library(r5r)

# ---- Settings ---------------------------------------------------------------
NET_DIR     <- "data/r5_rail_ch_it"           # network folder (shared with the routing script)
STAGING_DIR <- "data/r5_rail_ch_it_staging"   # merged, unclipped map -- must NOT be in NET_DIR
OSM_FILES   <- file.path("data/input/osm", c("italy-latest.osm.pbf", "switzerland-latest.osm.pbf", "austria-latest.osm.pbf"))
GTFS_FEEDS  <- c("data/output/gtfs/ch.freqfixed.gtfs.zip", "data/input/gtfs/it.gtfs.zip")
OSMIUM_DIR  <- "C:/Users/Modellrechner.ARE/miniforge3/envs/r5/Library/bin"
BUILD_NETWORK   <- FALSE
R5_MAX_AREA_KM2 <- 975000

ensure_dir(NET_DIR); ensure_dir(STAGING_DIR)
missing <- c(OSM_FILES, GTFS_FEEDS)[!file.exists(c(OSM_FILES, GTFS_FEEDS))]
if (length(missing)) stop("Missing input(s): ", paste(missing, collapse = ", "))

# ---- Do all feeds have service on the routing date? --------------------------
trips_on <- function(zip, date) {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE))
  unzip(zip, files = intersect(c("trips.txt", "calendar.txt", "calendar_dates.txt"), unzip(zip, list = TRUE)$Name),
        exdir = dir, junkpaths = TRUE)
  read_file <- function(name) {
    f <- file.path(dir, name)
    if (file.exists(f)) fread(f, colClasses = "character", encoding = "UTF-8") else NULL
  }
  d8      <- format(date, "%Y%m%d")
  weekday <- c("sunday", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday")[as.POSIXlt(date)$wday + 1]
  calendar <- read_file("calendar.txt"); exceptions <- read_file("calendar_dates.txt")
  running <- if (is.null(calendar)) character() else calendar[start_date <= d8 & end_date >= d8 & get(weekday) == "1", service_id]
  if (!is.null(exceptions)) {
    running <- setdiff(union(running, exceptions[date == d8 & exception_type == "1", service_id]),
                       exceptions[date == d8 & exception_type == "2", service_id])
  }
  read_file("trips.txt")[service_id %in% running, .N]
}
day <- as.Date(cfg$pt$departure_date)
for (feed in GTFS_FEEDS) {
  n <- trips_on(feed, day)
  log_msg(sprintf("%s: %d trips on %s", basename(feed), n, day))
  if (n == 0) stop("No service on ", day, " in ", basename(feed), ": change pt$departure_date or update the feed.")
}

# ---- Area: Italian origins and their destinations -----------------------------
survey <- readr::read_csv(cfg$input_csv, locale = readr::locale(encoding = cfg$input_encoding), show_col_types = FALSE)
it <- survey[substr(survey$origin_commune, 1, 2) %in% "IT" & survey$origin_lat >= cfg$oev_ch_it$min_origin_lat, ]
log_msg(sprintf("Italian-origin trips north of %.2f N: %d", cfg$oev_ch_it$min_origin_lat, nrow(it)))

pad  <- cfg$bbox_pad_deg
xmin <- min(it$origin_long, it$dest_long) - pad
xmax <- max(it$origin_long, it$dest_long) + pad
ymin <- min(it$origin_lat,  it$dest_lat)  - pad
ymax <- max(it$origin_lat,  it$dest_lat)  + pad
area <- (xmax - xmin) * 111.32 * cos((ymin + ymax) / 2 * pi / 180) * (ymax - ymin) * 111.32
bbox <- sprintf("%f,%f,%f,%f", xmin, ymin, xmax, ymax)
log_msg(sprintf("Network area: [%s], %.0f km^2", bbox, area))
if (area >= R5_MAX_AREA_KM2) stop(sprintf("The area (%.0f km^2) is over R5's limit of %d km^2.", area, R5_MAX_AREA_KM2))

# ---- Build the network -------------------------------------------------------
bbox_record <- file.path(NET_DIR, "network_bbox.txt")   # area of the existing network

if (BUILD_NETWORK || !file.exists(file.path(NET_DIR, "network.dat"))) {
  Sys.setenv(PATH = paste(OSMIUM_DIR, Sys.getenv("PATH"), sep = ";"))
  if (!nzchar(Sys.which("osmium"))) stop("osmium not found: check OSMIUM_DIR.")

  merged <- file.path(STAGING_DIR, "ch_it_at_merged.osm.pbf")
  if (!file.exists(merged)) {
    log_msg("Merging the Italian, Swiss and Austrian maps (slow, done once)...")
    system2("osmium", c("merge", shQuote(OSM_FILES), "-o", shQuote(merged), "--overwrite"))
  }

  # Remove the old network and any other feed, so nothing stale is loaded
  old <- list.files(NET_DIR, pattern = "^network|\\.mapdb|\\.zip$", full.names = TRUE)
  if (length(old)) file.remove(old)

  log_msg("Clipping the map to the network area...")
  clipped <- file.path(NET_DIR, "network.osm.pbf")
  system2("osmium", c("extract", "-b", bbox, shQuote(merged), "-o", shQuote(clipped), "--overwrite"))
  if (!file.exists(clipped)) stop("osmium extract failed: no ", clipped)
  file.copy(GTFS_FEEDS, NET_DIR, overwrite = TRUE)

  log_msg("Building the r5r network (takes a while)...")
  t0 <- Sys.time()
  r5r_core <- r5r::build_network(data_path = NET_DIR, verbose = FALSE, overwrite = TRUE)
  log_msg(sprintf("Network built in %.1f min.", as.numeric(Sys.time() - t0, units = "mins")))
  # r5r can run out of Java memory without an R error: check that the network was really saved
  if (!file.exists(file.path(NET_DIR, "network.dat"))) stop("The build failed: no network.dat (see the Java messages above).")
  r5r::stop_r5(r5r_core)
  writeLines(bbox, bbox_record)
} else {
  log_msg("The network exists: not built again (BUILD_NETWORK <- TRUE to rebuild).")
  # An older network built with other timetables must not be used by mistake
  if (!setequal(list.files(NET_DIR, pattern = "\\.zip$"), basename(GTFS_FEEDS))) {
    stop("The existing network in ", NET_DIR, " was built with other timetables: set BUILD_NETWORK <- TRUE.")
  }
  if (file.exists(bbox_record) && !identical(readLines(bbox_record), bbox)) {
    warning("The trips now cover another area than the existing network: set BUILD_NETWORK <- TRUE.")
  }
}

log_msg("01_pt_r5r_ch_it_build_network.R done -- next: 02_pt_r5r_ch_it_route_all.R")
