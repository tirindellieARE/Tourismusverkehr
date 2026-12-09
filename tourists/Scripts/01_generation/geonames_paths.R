# ============================================================
# geonames_paths.R
# Which GeoNames dump files belong to the survey? Sourced by 02_find_geonames_dump.R,
# 03_destination_assignment.R and 04_origin_assignment.R (after 00_setup.R).
#
# The survey year is in config.yml (generation$survey_year). geonames_snapshots.yml says which snapshot (date) of the
# GeoNames dumps the survey of that year was geocoded with. A year that is not in the file yet is added by
# 02_find_geonames_dump.R.
#
# Files on disk (in paths$csv_in):  geonames_CH_<date>/CH.txt          the Swiss dump (destinations)
#                                   geonames_foreign_<date>/DE.txt ... the dumps of the origin countries
# ============================================================

SNAPSHOT_FILE <- "Scripts/01_generation/geonames_snapshots.yml"

# All known snapshots: a list named by survey year
read_snapshots <- function() if (file.exists(SNAPSHOT_FILE)) yaml::read_yaml(SNAPSHOT_FILE) else list()

# Paths of the dump files of a snapshot date ("20130506"); default: the date of the survey year
geonames_paths <- function(date = read_snapshots()[[as.character(cfg$generation$survey_year)]]$date) {
  if (is.null(date)) {
    stop("The GeoNames snapshot of survey year ", cfg$generation$survey_year, " is not known yet: ",
         "run Scripts/01_generation/02_find_geonames_dump.R")
  }
  list(date    = date,
       ch      = file.path(CSV_IN_DIR, paste0("geonames_CH_", date), "CH.txt"),
       foreign = file.path(CSV_IN_DIR, paste0("geonames_foreign_", date),
                           paste0(unlist(cfg$generation$origin_geonames$countries), ".txt")))
}
