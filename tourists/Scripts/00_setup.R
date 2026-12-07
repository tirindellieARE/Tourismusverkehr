# ============================================================
# 00_setup.R
# Single entry point for every script: sets the project root,
# loads packages, reads config.yml, defines shared helpers.
#
# Usage (first line of every script, working directory = project root):
#   source("Scripts/00_setup.R")
# ============================================================

# --- Project root ------------------------------------------------------------
# Set your user here. Add a line for a new machine/user.
user <- "CP"

project_roots <- c(
  MR = "E:/ARE/ProjekteTIE/Turismusverkehr/RScript/tourists",
  CP = "P:/Verkehrsmodellierung/06_Jobs/188_touristische_Verkehr/Model_trafic_touristique/GitRepo/tourists"
)
if (!user %in% names(project_roots)) {
  stop("Unknown user '", user, "'. Add it to project_roots in Scripts/00_setup.R.")
}
setwd(project_roots[[user]])

# --- Package management ------------------------------------------------------
# Install any missing CRAN packages, then load.
# Script-specific packages (ggplot2, viridis, mapview, r5r, ...) are loaded
# in the scripts that need them.
.pkgs <- c(
  "yaml",       # read config.yml
  "sf",         # spatial: zone assignment, points, polygons
  "data.table", # fast tables (used by 01_generation)
  "dplyr",      # data wrangling
  "readr",      # fast/robust CSV IO
  "stringr",    # string helpers
  "osrm"        # car routing against a local OSRM server
  # r5r is loaded separately in 04_pt_r5r.R AFTER setting JVM memory
)

.missing <- .pkgs[!vapply(.pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.missing)) {
  install.packages(.missing, repos = "https://cloud.r-project.org")
}
invisible(lapply(.pkgs, library, character.only = TRUE))

# --- Config ------------------------------------------------------------------
cfg <- yaml::read_yaml("Scripts/config.yml")

# --- Project folders (from config) -------------------------------------------
# Shared constants so scripts don't redefine them.
CSV_IN_DIR   <- cfg$paths$csv_in
GPKG_IN_DIR  <- cfg$paths$gpkg_in
CSV_DIR      <- cfg$paths$csv_out
GPKG_DIR     <- cfg$paths$gpkg_out
FIG_DIR      <- cfg$paths$fig_out

# --- Helper: ensure a directory exists --------------------------------------
ensure_dir <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}
for (.d in c(CSV_IN_DIR, GPKG_IN_DIR, CSV_DIR, GPKG_DIR, FIG_DIR)) {
  ensure_dir(.d)
}
rm(.d)

# --- Helper: timestamped logging --------------------------------------------
log_msg <- function(...) {
  cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), paste0(...)))
}

# --- Helper: build a stable pair key ----------------------------------------
# Rounds coordinates to 6 dp so identical points collapse consistently.
make_pair_key <- function(olat, olon, glat, glon) {
  sprintf("%.6f_%.6f_%.6f_%.6f",
          round(olat, 6), round(olon, 6),
          round(glat, 6), round(glon, 6))
}

# --- Helpers: point in polygon, with an optional nearest-polygon fallback ------
# first_hit_sf(): row index of the first polygon of `polys` (sf) containing each point of `pts` (sf, any CRS);
#   NA if none. The result carries the attribute "snap_m".
# max_dist (m, default 0 = off): a point outside every polygon (e.g. a lake-shore hotel, the commune polygons stop
#   at the shore) takes the NEAREST polygon if it is at most max_dist away; "snap_m" is that distance (NA = the point
#   lay inside a polygon, or was not assigned).
# no_snap (sf/sfc polygon, optional): points inside it are never snapped (keeps origins that are in Switzerland
#   from being pulled onto a foreign commune).
first_hit_sf <- function(pts, polys, max_dist = 0, no_snap = NULL) {
  pts    <- st_transform(pts, st_crs(polys))
  hit    <- vapply(st_intersects(pts, polys), function(i) if (length(i)) i[1] else NA_integer_, integer(1))
  snap_m <- rep(NA_real_, length(hit))
  miss   <- which(is.na(hit))
  if (max_dist > 0 && length(miss) && !is.null(no_snap)) {
    inside <- lengths(st_intersects(st_transform(pts[miss, ], st_crs(no_snap)), no_snap)) > 0
    miss <- miss[!inside]
  }
  if (max_dist > 0 && length(miss)) {
    nn <- st_nearest_feature(pts[miss, ], polys)
    d  <- as.numeric(st_distance(pts[miss, ], polys[nn, ], by_element = TRUE))   # metres (s2 for lon/lat)
    ok <- !is.na(d) & d <= max_dist
    hit[miss[ok]]    <- nn[ok]
    snap_m[miss[ok]] <- d[ok]
  }
  structure(hit, snap_m = snap_m)
}
# Same for WGS84 lon/lat vectors; points with a missing coordinate get NA.
first_hit <- function(lon, lat, polys, max_dist = 0, no_snap = NULL) {
  ok     <- !is.na(lon) & !is.na(lat)
  hit    <- rep(NA_integer_, length(lon))
  snap_m <- rep(NA_real_, length(lon))
  if (any(ok)) {
    h <- first_hit_sf(st_as_sf(data.frame(lon = lon[ok], lat = lat[ok]), coords = c("lon", "lat"), crs = 4326),
                      polys, max_dist, no_snap)
    hit[ok] <- h;  snap_m[ok] <- attr(h, "snap_m")
  }
  structure(hit, snap_m = snap_m)
}
# Same, returning column `id_col` of the polygon as character (NA if none).
assign_points <- function(lon, lat, polys, id_col, max_dist = 0, no_snap = NULL) {
  h <- first_hit(lon, lat, polys, max_dist, no_snap)
  structure(as.character(polys[[id_col]][h]), snap_m = attr(h, "snap_m"))
}

# --- Helper: survey place name in a comparable form -----------------------------
# Name without the region after the comma, in capitals, umlauts written out, no blanks / hyphens / slashes.
plain_place <- function(s) {
  s <- toupper(sub(",.*", "", s))
  for (u in list(c("\u00c4", "AE"), c("\u00d6", "OE"), c("\u00dc", "UE"))) s <- gsub(u[1], u[2], s, fixed = TRUE)
  gsub("[ /-]", "", s)
}

log_msg("Setup complete. User: ", user, " | root: ", getwd(), " | config: Scripts/config.yml")
