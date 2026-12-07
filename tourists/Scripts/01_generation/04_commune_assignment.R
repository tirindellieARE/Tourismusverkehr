# ============================================================
# 04_commune_assignment.R
# Assigns every trip (point-in-polygon; ORIGIN falls back to the nearest foreign commune within
# lau$snap_to_commune_m unless the origin lies inside Switzerland; DESTINATION zone has no fallback)
#   - DESTINATION -> Swiss zone/commune     (zones_communes.gpkg)
#   - ORIGIN      -> foreign municipality   (Eurostat GISCO LAU, IT/FR/AT/DE)
# and filters:
#   - drops trips whose destination is not inside a Swiss zone
#   - drops trips whose origin is not inside a foreign commune
# A final check stops the script if any remaining origin/destination is unassigned.
#
# Input  : <csv_out>/agqpv_clean_origins.csv         (from 03_origin_assignment.R: the trips with the destination
#                                                     drawn to a hotel where possible and the origin checked)
#          <gpkg_in>/zones_communes.gpkg
#          <gpkg_in>/LAU_RG_01M_<year>_4326.gpkg    (downloaded if missing)
# Output : <csv_out>/agqpv.csv
#   new columns:
#     destination_zone, dest_zone_topology, dest_zone_country   (zone of the destination point)
#     origin_commune, origin_commune_name, origin_commune_country
#   The destination COMMUNE (dest_commune_nr, dest_commune, dest_canton) is NOT assigned here: it comes from
#   02_destination_assignment.R with the input file. This script finds the origin commune (and the destination zone).
#
# Run from the project root:  source("Scripts/01_generation/04_commune_assignment.R")
# ============================================================

source("Scripts/00_setup.R")
gen <- cfg$generation

# Log how many rows a filter removes (count and share of survey weight)
log_drop <- function(dt, drop, reason) {
  w <- 100 * sum(dt$weight[drop], na.rm = TRUE) / sum(dt$weight, na.rm = TRUE)
  log_msg(sprintf("Dropping %d trips (%.2f%% of weight): %s", sum(drop), w, reason))
}

# ------------------------------------------------------------
# 1. Read cleaned survey with the new destinations and origins
# ------------------------------------------------------------
agqpv <- fread(file.path(CSV_DIR, gen$out$agqpv_clean_origins), encoding = "UTF-8")
log_msg(sprintf("Read %d trips from %s", nrow(agqpv), gen$out$agqpv_clean_origins))

# ------------------------------------------------------------
# 2. Swiss zones: DESTINATION -> zone/commune, RESIDENCE -> country
# ------------------------------------------------------------
zones_sf <- st_read(file.path(GPKG_IN_DIR, gen$zones_gpkg), quiet = TRUE)

# One zone (NO 910000000) has an empty geometry and no attributes -- drop it.
n_before <- nrow(zones_sf)
zones_sf <- zones_sf[!is.na(zones_sf$MAKROBEZ_STAAT), ]
if (nrow(zones_sf) < n_before) {
  log_msg(sprintf("Dropped %d zone(s) with missing MAKROBEZ_STAAT", n_before - nrow(zones_sf)))
}
zone_attr <- unique(as.data.table(st_drop_geometry(zones_sf)[, c("NO", "GDENAME", "STALAN2020", "MAKROBEZ_STAAT")]),
                    by = "NO")
zone_attr[, NO := as.character(NO)]   # assign_points() returns ids as character

# Destination: only the model ZONE is assigned here (needed by the travel-time scripts). The destination COMMUNE
# (dest_commune_nr, dest_commune, dest_canton) is already in the input file, assigned by 02_destination_assignment.R.
agqpv[, destination_zone := as.vector(assign_points(dest_long, dest_lat, zones_sf, "NO"))]
agqpv[zone_attr, on = c(destination_zone = "NO"),
      `:=`(dest_zone_topology = i.STALAN2020, dest_zone_country = i.MAKROBEZ_STAAT)]


# The survey has a few records with placeholder destination coordinates (e.g.
# Basel-Weil, Milan, Besancon; dest_commune is NA) although ZIELORTLAND == 1.
bad_dest <- is.na(agqpv$destination_zone) | agqpv$dest_zone_country != "CH"
log_drop(agqpv, bad_dest, "destination not inside a Swiss zone")
print(agqpv[bad_dest, .N, by = grenz][order(-N)])
agqpv <- agqpv[!bad_dest]

# Residence country (`residence_country` = survey WOHNORTLAND): 1 = CH, 2 = DE, 3 = AT, 4 = FR, 5 = IT, ...
# (see Beschreibung_Finale_Auswertungsdatenbank_AGQPV2015_V2.xls, "Werte & Labels").
# Swiss residents are already removed in 01_agqpv_clean.R; the final check below stops if any are left.

# ------------------------------------------------------------
# 3. ORIGIN -> foreign municipality (LAU)
# ------------------------------------------------------------
lau_file <- file.path(GPKG_IN_DIR, sprintf(gen$lau$file_template, gen$lau$year))

if (!file.exists(lau_file)) {
  lau_url <- sprintf(gen$lau$url_template, gen$lau$year)
  log_msg("LAU file not found, downloading: ", lau_url)
  old_timeout <- options(timeout = 3600)
  download.file(lau_url, lau_file, mode = "wb", quiet = FALSE)   # mode="wb": binary on Windows
  options(old_timeout)
}
if (!file.exists(lau_file) || file.info(lau_file)$size < 10000) {
  stop("LAU file missing or too small. Download it manually from:\n",
       sprintf(gen$lau$url_template, gen$lau$year), "\nand save it as:\n", lau_file)
}

# Read only the target countries (SQL filter); fall back to a full read if the
# layer has no CNTR_CODE column.
lau_layer <- st_layers(lau_file)$name[1]
cntr_list <- paste(sprintf("'%s'", gen$lau$countries), collapse = ", ")
lau <- tryCatch(
  st_read(lau_file, quiet = TRUE,
          query = sprintf('SELECT * FROM "%s" WHERE CNTR_CODE IN (%s)', lau_layer, cntr_list)),
  error = function(e) st_read(lau_file, quiet = TRUE)
)

need <- c("GISCO_ID", "LAU_NAME", "CNTR_CODE")
if (!all(need %in% names(lau))) {
  stop("Unexpected fields in LAU file. Need: ", paste(need, collapse = ", "),
       "\nAvailable: ", paste(names(lau), collapse = ", "))
}
communes_ausland <- lau |>
  dplyr::filter(CNTR_CODE %in% gen$lau$countries) |>
  st_transform(4326) |>
  st_make_valid() |>
  dplyr::transmute(zone_id = as.character(GISCO_ID),
                   name    = as.character(LAU_NAME),
                   country = as.character(CNTR_CODE))
rm(lau)
log_msg(sprintf("Foreign communes loaded: %d (%s)", nrow(communes_ausland),
                paste(sort(unique(communes_ausland$country)), collapse = ", ")))

# Swiss + Liechtenstein territory = union of their zones: an origin inside it is never snapped to a foreign commune
# (LI is not in the LAU layer, so its origins are dropped below; LI observations are excluded for now).
ch_area <- st_union(st_make_valid(st_geometry(zones_sf[zones_sf$MAKROBEZ_STAAT %in% c("CH", "LI"), ])))
origin_hit <- assign_points(agqpv$origin_long, agqpv$origin_lat, communes_ausland, "zone_id",
                            max_dist = gen$lau$snap_to_commune_m, no_snap = ch_area)
agqpv[, `:=`(origin_commune = as.vector(origin_hit), origin_snap_m = attr(origin_hit, "snap_m"))]
n_snap <- sum(!is.na(agqpv$origin_snap_m))
if (n_snap) {
  log_msg(sprintf("Origins snapped to the nearest foreign commune (outside every polygon, <= %g m): %d trips (%.2f%% of weight); distance m: median %.0f, max %.0f",
                  gen$lau$snap_to_commune_m, n_snap,
                  100 * sum(agqpv$weight[!is.na(agqpv$origin_snap_m)], na.rm = TRUE) / sum(agqpv$weight, na.rm = TRUE),
                  median(agqpv$origin_snap_m, na.rm = TRUE), max(agqpv$origin_snap_m, na.rm = TRUE)))
}

bad_origin <- is.na(agqpv$origin_commune)
log_drop(agqpv, bad_origin, "origin not inside a foreign commune (IT/FR/AT/DE)")
agqpv <- agqpv[!bad_origin]

commune_attr <- unique(as.data.table(st_drop_geometry(communes_ausland)), by = "zone_id")
agqpv[commune_attr, on = c(origin_commune = "zone_id"),
      `:=`(origin_commune_name = i.name, origin_commune_country = i.country)]

# ------------------------------------------------------------
# 4. FINAL CHECK
#    - every origin has a foreign commune
#    - every destination has a zone, and that zone is in Switzerland
# ------------------------------------------------------------
problems <- c(
  if (anyNA(agqpv$origin_commune))
    sprintf("%d origin(s) not matched to a foreign commune", sum(is.na(agqpv$origin_commune))),
  if (anyNA(agqpv$destination_zone))
    sprintf("%d destination(s) not matched to a zone", sum(is.na(agqpv$destination_zone))),
  if (any(agqpv$dest_zone_country != "CH", na.rm = TRUE))
    sprintf("%d destination(s) in a zone outside Switzerland", sum(agqpv$dest_zone_country != "CH", na.rm = TRUE)),
  if (any(agqpv$residence_country %in% 1))
    sprintf("%d trip(s) with Swiss residence", sum(agqpv$residence_country %in% 1))
)
if (length(problems)) stop("Assignment check failed:\n  - ", paste(problems, collapse = "\n  - "))
log_msg(sprintf("Assignment check passed: %d trips, all origins in a foreign commune, all destinations in a Swiss zone, no Swiss residents.",
                nrow(agqpv)))

# ------------------------------------------------------------
# 5. Write
# ------------------------------------------------------------
out_file <- file.path(CSV_DIR, gen$out$agqpv)
fwrite(agqpv, out_file)
log_msg(sprintf("Wrote %s (%d rows, %d columns)", out_file, nrow(agqpv), ncol(agqpv)))
