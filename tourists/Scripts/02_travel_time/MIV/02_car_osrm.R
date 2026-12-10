# ============================================================
# 02_car_osrm.R
# Car travel time for the survey trips, via a LOCAL OSRM server.
#
# INPUT   data/output/csv/agqpv.csv   survey trips (output of 01_generation), the same file the public transport
#                                     routing (OEV/) uses; origin and destination are the corrected ones.
# OUTPUT  data/output/csv/car_times.csv   one row per trip:
#           orig_row_index   row of agqpv.csv, counted from 0 (same key as the PT files pt_ch_xx_times.csv)
#           origin_lat/long, dest_lat/long
#           car_time_min, car_dist_km     (empty if OSRM found no route)
#
# Trips with the same origin and destination are routed once (a pair). There is no separate pair file any more.
#
# -------- Starting a local OSRM server (one-time, outside this script) ------
# Docker is not available on this machine: use the R package **osrm.backend**, which downloads OSRM binaries and
# runs extract/partition/customize/serve:
#
#   install.packages("osrm.backend",
#     repos = c("https://e-kotov.r-universe.dev", "https://cloud.r-project.org"))
#   library(osrm.backend)
#   osrm_install()                                   # one-time binary download
#   osrm_start("data/input/osm/network.osm.pbf", algorithm = "mld")  # extract+partition+customize+serve
#
# IMPORTANT: osrm_start() launches osrm-routed.exe as a CHILD of the R process that called it -- on Windows that
# child dies when the parent R session exits. Run it in a session you leave open (or a detached background process).
# Starting again after the graph is built skips the extraction. The server is queried at osrm$server (config.yml).
#
# Run:  source("Scripts/02_travel_time/MIV/02_car_osrm.R")
# ============================================================

source("Scripts/00_setup.R")   # sets the project root; provides cfg, log_msg; loads osrm
library(data.table)

options(osrm.server = paste0(cfg$osrm$server, "/"),
        osrm.profile = cfg$osrm$profile)

CAR_CSV <- cfg$out$car_times

# ---- Trips and unique pairs --------------------------------------------------
survey <- fread(cfg$input_csv, encoding = "UTF-8")
survey[, orig_row_index := .I - 1L]
trips <- survey[, .(orig_row_index, origin_lat, origin_long, dest_lat, dest_long)]
stopifnot(!anyNA(trips))
trips[, pair := .GRP, by = sprintf("%.6f|%.6f|%.6f|%.6f", origin_lat, origin_long, dest_lat, dest_long)]
pairs <- unique(trips, by = "pair")[, orig_row_index := NULL]
log_msg(sprintf("Trips: %d (%d unique pairs), routed by car via OSRM at %s", nrow(trips), nrow(pairs), cfg$osrm$server))

# ---- route each pair ---------------------------------------------
# Quick connectivity check
tryCatch(
  osrmRoute(src = c(pairs$origin_long[1], pairs$origin_lat[1]), dst = c(pairs$dest_long[1], pairs$dest_lat[1]), overview = FALSE),
  error = function(e) stop("Could not reach the OSRM server at ", cfg$osrm$server,
                           ".\nStart the server (see header of this script) and retry.\nOriginal error: ", conditionMessage(e))
)

route_one <- function(i) {
  r <- tryCatch(osrmRoute(src = c(pairs$origin_long[i], pairs$origin_lat[i]),
                          dst = c(pairs$dest_long[i],   pairs$dest_lat[i]), overview = FALSE),
                error = function(e) NULL)
  # osrm >= 5.0.0: osrmRoute(overview = FALSE) returns a named numeric vector c(duration = <min>, distance = <km>)
  if (is.null(r)) c(NA_real_, NA_real_) else c(as.numeric(r["duration"]), as.numeric(r["distance"]))
}

n <- nrow(pairs)
pairs[, `:=`(car_time_min = NA_real_, car_dist_km = NA_real_)]
for (attempt in 1:2) {                       # the second round retries the pairs that failed (server hiccups)
  todo <- which(is.na(pairs$car_time_min))
  if (!length(todo)) break
  if (attempt == 2) log_msg(sprintf("Retrying %d pairs without a route", length(todo)))
  for (k in seq_along(todo)) {
    res <- route_one(todo[k])
    set(pairs, todo[k], c("car_time_min", "car_dist_km"), as.list(res))
    if (k %% 500 == 0) log_msg(sprintf("  car routed %d / %d (round %d)", k, length(todo), attempt))
  }
}

out <- merge(trips, pairs[, .(pair, car_time_min, car_dist_km)], by = "pair")
out[, pair := NULL]
setorder(out, orig_row_index)
fwrite(out, CAR_CSV)
log_msg(sprintf("Wrote %s: %d trips | pairs without a route: %d of %d (%d trips)", basename(CAR_CSV), nrow(out),
                sum(is.na(pairs$car_time_min)), n, sum(is.na(out$car_time_min))))

log_msg("02_car_osrm.R done.")
