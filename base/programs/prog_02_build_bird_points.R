#..............................................................................
#        NCI BIODIVERSITY — eBIRD RECORDS FOR THE POLYGON ENGINE
#                    prog_02_build_bird_points.R
#..............................................................................
#
# WHY: the cleaned eBird file (17.5 GB) is far too big to search every time
#   someone asks "which birds were recorded in this polygon?". Most of its
#   rows are the same species seen again at the same spot (a birding
#   hotspot can have tens of thousands of checklists). This script squeezes
#   it ONCE into a small file with one row per species x location:
#        species (BirdLife name), eBird name, lon, lat, n (number of
#        records), year_first, year_last
#   -> Data/RDS/assess/points_birds.parquet
#   The engine reads only the rows inside the polygon's bounding box (arrow),
#   so the dashboard never loads the whole file into memory.
#
# NAMES: eBird uses Clements/AviList names; ranges and the bird report use
#   BirdLife (HBW) names. The crosswalk occ_mcepb_3445_Master_v2.csv
#   (scientific_name = eBird -> sci_name = BirdLife) translates them. The
#   log lists every eBird name that could not be translated.
#
# LOCATION PRECISION: coordinates are rounded to 4 decimals (~11 m). This
#   only matters for a record lying within 11 m of a polygon border.
#
# HOW TO RUN: RStudio on your own computer, click Source. Reads the big file
#   in chunks of 10 million rows so memory stays moderate. Expect 30-90 min.
#   Set DIAGNOSE <- TRUE first if you want to see the columns it found
#   (takes seconds) without processing anything.
# PACKAGES: data.table, arrow
#..............................................................................

library(data.table)

#### 0. SETTINGS ####
if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)
EBIRD_FILE <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv"   # the file Report No. 02 counted
CROSSWALK  <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_v2.csv"      # eBird -> BirdLife names
OUT_FILE   <- "Data/RDS/assess/points_birds.parquet"
LOG_FILE   <- "Data/RDS/assess/points_birds_log.txt"
CHUNK_ROWS <- 10e6
DIGITS     <- 4
DIAGNOSE   <- FALSE

if (!requireNamespace("arrow", quietly = TRUE)) stop("Please install.packages('arrow') first.")
dir.create(dirname(OUT_FILE), recursive = TRUE, showWarnings = FALSE)
t0 <- Sys.time(); el <- function() as.numeric(difftime(Sys.time(), t0, units = "mins"))
log_lines <- character(0)
say <- function(...) { m <- sprintf(...); message(m); log_lines <<- c(log_lines, m) }

#### 1. FIND THE COLUMNS ####
hdr <- names(fread(EBIRD_FILE, nrows = 1))
low <- tolower(hdr)
pick <- function(cands) { i <- which(low %in% cands); if (length(i)) i[1] else NA_integer_ }
i_name <- pick("scientific_name")                                  # FIRST one = eBird name (as in build_master_data_v2.R)
i_bl   <- pick("sci_name")                                         # BirdLife name, if the file already carries it
i_lon  <- pick(c("longitude", "decimallongitude", "lon", "x"))
i_lat  <- pick(c("latitude", "decimallatitude", "lat", "y"))
i_year <- pick("year")
i_date <- pick(c("observation_date", "eventdate", "date"))
say("File: %s (%d columns)", EBIRD_FILE, length(hdr))
say("  eBird name column: %s | BirdLife name column: %s | lon: %s | lat: %s | year: %s | date: %s",
    hdr[i_name], if (is.na(i_bl)) "(none - crosswalk used)" else hdr[i_bl], hdr[i_lon], hdr[i_lat],
    if (is.na(i_year)) "-" else hdr[i_year], if (is.na(i_date)) "-" else hdr[i_date])
if (anyNA(c(i_name, i_lon, i_lat))) stop("Could not find the name / longitude / latitude columns. Columns are: ",
                                         paste(hdr, collapse = ", "))
if (is.na(i_year) && is.na(i_date)) say("  WARNING: no year or date column: year_first/year_last will be empty.")
sel <- unique(na.omit(c(i_name, i_bl, i_lon, i_lat, i_year, i_date)))
if (DIAGNOSE) { print(fread(EBIRD_FILE, nrows = 5, select = sel)); stop("DIAGNOSE mode: nothing processed. Set DIAGNOSE <- FALSE.") }

#### 2. eBird -> BirdLife names ####
xw <- NULL
if (is.na(i_bl)) {
  x <- fread(CROSSWALK, encoding = "Latin-1")
  xn <- names(x); e_col <- xn[tolower(xn) == "scientific_name"][1]; b_col <- if ("sci_name" %in% xn) "sci_name" else NA
  if (is.na(b_col)) stop("The crosswalk has no 'sci_name' column.")
  xw <- unique(x[, .(ebird = trimws(get(e_col)), birdlife = trimws(get(b_col)))])[!is.na(ebird) & ebird != ""]
  dup <- xw[, .N, by = ebird][N > 1]
  if (nrow(dup)) say("  NOTE: %d eBird names map to >1 BirdLife name (first kept): %s", nrow(dup), paste(head(dup$ebird, 10), collapse = "; "))
  xw <- xw[!duplicated(ebird)]
  say("  crosswalk: %d eBird names", nrow(xw))
}

#### 3. READ IN CHUNKS AND SQUEEZE ####
agg <- list(); skip <- 1L; k <- 0L; n_read <- 0
repeat {
  ch <- tryCatch(fread(EBIRD_FILE, skip = skip, nrows = CHUNK_ROWS, header = FALSE, select = sel, showProgress = FALSE),
                 error = function(e) if (grepl("skip", conditionMessage(e))) NULL else stop(e))
  if (is.null(ch) || !nrow(ch)) break
  k <- k + 1L; n_read <- n_read + nrow(ch)
  setnames(ch, paste0("c", sel))
  nm  <- trimws(as.character(ch[[paste0("c", i_name)]]))
  bl  <- if (!is.na(i_bl)) trimws(as.character(ch[[paste0("c", i_bl)]])) else xw$birdlife[match(nm, xw$ebird)]
  yr  <- if (!is.na(i_year)) as.integer(ch[[paste0("c", i_year)]]) else as.integer(substr(as.character(ch[[paste0("c", i_date)]]), 1, 4))
  d <- data.table(sci_name = bl, ebird_name = nm,
                  lon = round(as.numeric(ch[[paste0("c", i_lon)]]), DIGITS),
                  lat = round(as.numeric(ch[[paste0("c", i_lat)]]), DIGITS), year = yr)
  rm(ch); gc(verbose = FALSE)
  unm <- d[is.na(sci_name) | sci_name == "", .N, by = ebird_name]
  agg[[k]] <- list(
    pts = d[!is.na(sci_name) & sci_name != "" & !is.na(lon) & !is.na(lat),
            .(n = .N, year_first = suppressWarnings(min(year, na.rm = TRUE)), year_last = suppressWarnings(max(year, na.rm = TRUE))),
            by = .(sci_name, ebird_name, lon, lat)],
    unmatched = unm)
  say("  chunk %d: %s rows read (total %s) -> %s species x location rows  [%.1f min]", k,
      format(nrow(d), big.mark = ","), format(n_read, big.mark = ","), format(nrow(agg[[k]]$pts), big.mark = ","), el())
  rm(d); gc(verbose = FALSE)
  if (nrow(agg[[k]]$pts) == 0 && nrow(unm) == 0) break
  skip <- skip + CHUNK_ROWS
}

#### 4. COMBINE + SAVE ####
pts <- rbindlist(lapply(agg, `[[`, "pts"))
pts <- pts[, .(n = sum(n), year_first = suppressWarnings(min(year_first)), year_last = suppressWarnings(max(year_last))),
           by = .(sci_name, ebird_name, lon, lat)]     # ebird_name kept: the bird pipeline (bird_programs_refresh.R) counts eBird names
pts[!is.finite(year_first), year_first := NA]; pts[!is.finite(year_last), year_last := NA]
pts[, `:=`(year_first = as.integer(year_first), year_last = as.integer(year_last))]
setkey(pts, lon)        # sorted by longitude: faster bounding-box reads
arrow::write_parquet(pts, OUT_FILE)
unm <- rbindlist(lapply(agg, `[[`, "unmatched"))[, .(records = sum(N)), by = ebird_name][order(-records)]
say("\nRecords read: %s | kept: %s | species: %d | species x location rows: %s",
    format(n_read, big.mark = ","), format(sum(pts$n), big.mark = ","), uniqueN(pts$sci_name), format(nrow(pts), big.mark = ","))
say("Saved %s (%.1f MB) in %.0f min", OUT_FILE, file.size(OUT_FILE) / 1e6, el())
if (nrow(unm)) {
  say("eBird names WITHOUT a BirdLife name (records dropped): %d names, %s records. Top 30:", nrow(unm), format(sum(unm$records), big.mark = ","))
  log_lines <- c(log_lines, capture.output(print(head(unm, 30), row.names = FALSE)))
  fwrite(unm, sub("\\.txt$", "_unmatched_names.csv", LOG_FILE))
}
writeLines(log_lines, LOG_FILE)
message("Log written to ", LOG_FILE, " - please send it to Claude.")
