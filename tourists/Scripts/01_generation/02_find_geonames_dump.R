# ============================================================
# 02_find_geonames_dump.R
# Finds the GeoNames dump the survey was geocoded with. Start it by hand, once per new survey.
#
# WHY   The survey stored a GeoNames ID and a coordinate for every origin and destination. Scripts 03 and 04 look these
#       IDs up in the GeoNames dumps. GeoNames changes all the time and only publishes the current dump, so the
#       dump of the survey's date has to be found in the web archive (Wayback Machine).
#
# WHAT  1. Reads the survey year (config.yml: generation$survey_year).
#       2. If the year is already in geonames_snapshots.yml: says which dump is used, and stops. Nothing else is done.
#       3. Otherwise: asks the Wayback Machine for saved copies of the Swiss and the foreign dumps (CH, DE, FR, IT, AT),
#          from the survey year back to geonames_search$years_back years earlier. A candidate date needs all five files
#          (the foreign ones within geonames_search$tolerance_days of the Swiss one).
#       4. Downloads each candidate and tests it on the survey with the checks of scripts 03 and 04:
#            - share of survey IDs found in the dump                     (at least min_match_share)
#            - share of matched survey points within coord_tol_m of the dump point   (at least min_coord_share)
#          for the destinations (Swiss dump) and for the origins (foreign dumps).
#       5. The candidate that passes all four tests with the best coordinate agreement wins (a tie: the later date).
#          Its files are moved to geonames_CH_<date>/ and geonames_foreign_<date>/ in data/input/csv, the year is added to
#          geonames_snapshots.yml, and all other downloads are deleted. If no candidate passes, nothing is changed.
#
# INPUT   <csv_out>/agqpv_clean.csv        from 01_agqpv_clean.R (survey IDs and coordinates)
#         internet connection (web.archive.org)
# OUTPUT  geonames_snapshots.yml           one more year
#         <csv_in>/geonames_CH_<date>/, geonames_foreign_<date>/   the dump files of that year
#
# Run from the project root:  source("Scripts/01_generation/02_find_geonames_dump.R")
# ============================================================

source("Scripts/00_setup.R")
source("Scripts/01_generation/geonames_paths.R")
gen    <- cfg$generation
search <- gen$geonames_search
year   <- gen$survey_year

WAYBACK_CDX  <- "https://web.archive.org/cdx/search/cdx"
GEONAMES_URL <- "https://download.geonames.org/export/dump/"
COUNTRIES    <- c("CH", unlist(gen$origin_geonames$countries))   # CH first: its dates are the candidate dates

# ---- Functions ---------------------------------------------------------------
# Days on which the web archive saved <country>.zip, between two years (as Date, newest first)
saved_days <- function(country, from_year, to_year) {
  query <- sprintf("%s?url=%s%s.zip&from=%d&to=%d&filter=statuscode:200&fl=timestamp&collapse=timestamp:8",
                   WAYBACK_CDX, GEONAMES_URL, country, from_year, to_year)
  days <- tryCatch(readLines(url(query), warn = FALSE), error = function(e) stop("The web archive does not answer: ", conditionMessage(e)))
  sort(as.Date(substr(days[nzchar(days)], 1, 8), "%Y%m%d"), decreasing = TRUE)
}

# Candidate dates: a Swiss copy plus, for each foreign country, the nearest copy within the tolerance
find_candidates <- function() {
  copies <- lapply(setNames(COUNTRIES, COUNTRIES), saved_days, from_year = year - search$years_back, to_year = year)
  log_msg(sprintf("Saved copies found: %s", paste(names(copies), lengths(copies), sep = " = ", collapse = ", ")))
  rows <- lapply(copies$CH, function(ch_day) {
    nearest <- sapply(copies[-1], function(d) if (length(d)) d[which.min(abs(as.numeric(d - ch_day)))] else NA)
    days    <- as.Date(c(CH = ch_day, nearest), origin = "1970-01-01")
    if (anyNA(days) || any(abs(as.numeric(days - ch_day)) > search$tolerance_days)) return(NULL)
    days
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) > search$max_candidates) {   # keep a spread over the whole period
    rows <- rows[unique(round(seq(1, length(rows), length.out = search$max_candidates)))]
  }
  rows
}

# Downloads one dump file of a day into a folder and unzips it (<country>.txt)
download_dump <- function(country, day, folder) {
  zip <- file.path(folder, paste0(country, ".zip"))
  link <- sprintf("https://web.archive.org/web/%sid_/%s%s.zip", format(day, "%Y%m%d"), GEONAMES_URL, country)
  ok <- tryCatch(download.file(link, zip, mode = "wb", quiet = TRUE) == 0, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) return(FALSE)
  unzip(zip, files = paste0(country, ".txt"), exdir = folder)
  unlink(zip)
  file.exists(file.path(folder, paste0(country, ".txt")))
}

# The four tests of one candidate, as percentages. Files: the Swiss dump and the foreign dumps.
read_dump <- function(f) fread(f, sep = "\t", quote = "", header = FALSE, encoding = "UTF-8",
                               select = c(1, 5, 6), col.names = c("id", "lat", "lon"))
agreement <- function(survey_id, survey_lat, survey_lon, dump) {
  hit   <- match(survey_id, dump$id)
  found <- !is.na(hit) & !is.na(survey_lat) & !is.na(survey_lon)
  off_m <- 111200 * sqrt((survey_lat - dump$lat[hit])^2 + ((survey_lon - dump$lon[hit]) * cos(dump$lat[hit] * pi / 180))^2)
  c(ids = 100 * mean(!is.na(hit)), coords = 100 * mean(off_m[found] <= cfg$generation$geonames$coord_tol_m))
}
test_candidate <- function(ch_file, foreign_files, survey) {
  dest   <- agreement(survey$dest_geonameid,   survey$dest_lat,   survey$dest_long,   read_dump(ch_file))
  origin <- agreement(survey$origin_geonameid, survey$origin_lat, survey$origin_long, rbindlist(lapply(foreign_files, read_dump)))
  c(dest_ids = dest[["ids"]], dest_coords = dest[["coords"]], origin_ids = origin[["ids"]], origin_coords = origin[["coords"]])
}
passes <- function(score) {
  score[["dest_ids"]]   >= 100 * gen$geonames$min_match_share        && score[["dest_coords"]]   >= 100 * gen$geonames$min_coord_share &&
  score[["origin_ids"]] >= 100 * gen$origin_geonames$min_match_share && score[["origin_coords"]] >= 100 * gen$origin_geonames$min_coord_share
}

# ---- Run ---------------------------------------------------------------------
known <- read_snapshots()[[as.character(year)]]
if (!is.null(known)) {
  log_msg(sprintf("Survey year %s is already known: GeoNames snapshot %s. Nothing to do.", year, known$date))
} else {
  log_msg(sprintf("Survey year %s is not in %s: searching the web archive.", year, basename(SNAPSHOT_FILE)))
  survey <- fread(file.path(CSV_DIR, gen$out$agqpv_clean), encoding = "UTF-8",
                  select = c("dest_geonameid", "dest_lat", "dest_long", "origin_geonameid", "origin_lat", "origin_long"))

  candidates <- find_candidates()
  if (!length(candidates)) stop("No date found with copies of all five dump files in ", year - search$years_back, "-", year, ".")
  log_msg(sprintf("%d candidate dates, newest %s, oldest %s", length(candidates),
                  format(candidates[[1]][["CH"]]), format(candidates[[length(candidates)]][["CH"]])))

  staging <- file.path(CSV_IN_DIR, "geonames_candidates")   # deleted at the end
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  results <- list()
  for (days in candidates) {
    date   <- format(days[["CH"]], "%Y%m%d")
    folder <- file.path(staging, date); dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    got <- sapply(COUNTRIES, function(cn) download_dump(cn, days[[cn]], folder))
    if (!all(got)) { log_msg(sprintf("%s: download failed (%s), skipped", date, paste(COUNTRIES[!got], collapse = ", "))); next }
    score <- test_candidate(file.path(folder, "CH.txt"), file.path(folder, paste0(COUNTRIES[-1], ".txt")), survey)
    results[[date]] <- score
    log_msg(sprintf("%s: destinations IDs %.1f%% coords %.1f%% | origins IDs %.1f%% coords %.1f%% -> %s", date,
                    score[["dest_ids"]], score[["dest_coords"]], score[["origin_ids"]], score[["origin_coords"]],
                    if (passes(score)) "passes" else "fails"))
  }

  ok <- Filter(passes, results)
  if (!length(ok)) stop("No candidate passes the tests (see the table above): the dump has to be added by hand.")
  quality <- sapply(ok, function(s) (s[["dest_coords"]] + s[["origin_coords"]]) / 2)
  best    <- names(ok)[order(-quality, -as.numeric(names(ok)))][1]   # best agreement; tie: later date
  log_msg(sprintf("Chosen: %s (coordinate agreement %.1f%%)", best, quality[[best]]))

  # Move the files of the winner to their place, record the year
  paths <- geonames_paths(best)
  for (d in c(dirname(paths$ch), unique(dirname(paths$foreign)))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(staging, best, "CH.txt"), paths$ch, overwrite = TRUE)
  file.copy(file.path(staging, best, basename(paths$foreign)), paths$foreign, overwrite = TRUE)

  snapshots <- read_snapshots()
  snapshots[[as.character(year)]] <- list(
    date = best, found_on = format(Sys.Date()), source = "web.archive.org",
    dest_ids_pct = round(ok[[best]][["dest_ids"]], 1), dest_coords_pct = round(ok[[best]][["dest_coords"]], 1),
    origin_ids_pct = round(ok[[best]][["origin_ids"]], 1), origin_coords_pct = round(ok[[best]][["origin_coords"]], 1))
  snapshots <- snapshots[order(names(snapshots))]
  header <- readLines(SNAPSHOT_FILE)
  header <- header[startsWith(header, "#")]
  writeLines(c(header, strsplit(yaml::as.yaml(snapshots), "\n")[[1]]), SNAPSHOT_FILE)
  log_msg(sprintf("Added year %s -> %s to %s", year, best, basename(SNAPSHOT_FILE)))
}
