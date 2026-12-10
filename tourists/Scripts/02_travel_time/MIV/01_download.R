# ============================================================
# 01_download.R
# Makes the OSM file for the OSRM car server (02_car_osrm.R):
#   1. downloads the Geofabrik extracts listed in config.yml (osm_countries),
#   2. merges them,
#   3. clips the result to a bounding box around all survey origins and destinations.
# Every step is skipped if its file exists already. It is NOT redone when agqpv.csv changes: delete
# merged.osm.pbf / network.osm.pbf (and the OSRM files network.osrm.*) to make them again.
#
# INPUT   data/output/csv/agqpv.csv   (only the coordinates, for the bounding box)
# OUTPUT  data/input/osm/<country>-latest.osm.pbf, merged.osm.pbf, network.osm.pbf
#
# Requires the osmium command-line tool on PATH, e.g. in the conda env r5:
#   conda install -c conda-forge osmium-tool
#
# Run:  source("Scripts/02_travel_time/MIV/01_download.R")
# ============================================================
source("Scripts/00_setup.R")   # sets the project root; provides cfg, log_msg

OSM_DIR <- "data/input/osm"

# --- Check osmium is available ----------------------------------------------
if (!nzchar(Sys.which("osmium"))) {
  stop("osmium not found on PATH. Install with:\n",
       "  conda install -c conda-forge osmium-tool\n",
       "and make sure you launched R from the activated conda env.")
}
dir.create(OSM_DIR, showWarnings = FALSE, recursive = TRUE)

# --- Download country extracts (skip if present) -----------------------------
# Large extracts (Germany ~4.8 GB) need a generous timeout -- R's default (60 s) fails long before they finish.
options(timeout = max(1800, getOption("timeout")))

country_files <- character(0)
for (c in cfg$osm_countries) {
  dest <- file.path(OSM_DIR, paste0(c$name, "-latest.osm.pbf"))
  if (!file.exists(dest)) {
    log_msg(sprintf("Downloading OSM extract: %s", c$name))
    tryCatch(
      utils::download.file(c$url, dest, mode = "wb", quiet = TRUE),
      error = function(e) {
        if (file.exists(dest)) file.remove(dest)  # don't leave a corrupt partial file behind
        stop(sprintf("Failed to download %s: %s", c$name, conditionMessage(e)))
      }
    )
  } else {
    log_msg(sprintf("OSM extract already present: %s", c$name))
  }
  country_files <- c(country_files, dest)
}

# --- Bounding box around all survey origins and destinations -----------------
trips <- data.table::fread(cfg$input_csv, select = c("origin_lat", "origin_long", "dest_lat", "dest_long"), encoding = "UTF-8")
pad  <- cfg$bbox_pad_deg
xmin <- min(trips$origin_long, trips$dest_long) - pad
xmax <- max(trips$origin_long, trips$dest_long) + pad
ymin <- min(trips$origin_lat,  trips$dest_lat)  - pad
ymax <- max(trips$origin_lat,  trips$dest_lat)  + pad
log_msg(sprintf("Clip bbox: %.4f,%.4f,%.4f,%.4f (W,S,E,N)", xmin, ymin, xmax, ymax))

# --- Merge country extracts --------------------------------------------------
merged <- file.path(OSM_DIR, "merged.osm.pbf")
if (!file.exists(merged)) {
  log_msg("Merging country extracts (this can take several minutes) ...")
  system2("osmium", c("merge", shQuote(country_files), "-o", shQuote(merged), "--overwrite"))
}

# --- Clip to bbox ------------------------------------------------------------
clipped <- file.path(OSM_DIR, "network.osm.pbf")
if (!file.exists(clipped)) {
  log_msg("Clipping merged extract to bbox ...")
  system2("osmium", c("extract", "-b", sprintf("%f,%f,%f,%f", xmin, ymin, xmax, ymax),
                      shQuote(merged), "-o", shQuote(clipped), "--overwrite"))
  if (!file.exists(clipped)) stop("osmium extract failed: no ", clipped)
}
log_msg(sprintf("Network OSM ready: %s", clipped))
log_msg("01_download.R done. Next: start the OSRM server (header of 02_car_osrm.R), then 02_car_osrm.R.")
