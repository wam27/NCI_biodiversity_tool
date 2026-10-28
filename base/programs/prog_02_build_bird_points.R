# prog_02 — DuckDB streaming version (fixed for older duckdb API)
library(duckdb)
library(arrow)

if (!exists("PROJECT_DIR")) PROJECT_DIR <- "Z:/NCI_2026/"
setwd(PROJECT_DIR)

OUT_FILE  <- "Data/RDS/assess/points_birds.parquet"
dir.create(dirname(OUT_FILE), recursive = TRUE, showWarnings = FALSE)

EBIRD_FILE <- "Data/Occurrences/eBird/eBird_AOI/occ_mcepb_3445_Master_full.csv"

t0 <- Sys.time()
cat("Starting DuckDB read...\n")

con <- duckdb::dbConnect(duckdb::duckdb(), dbdir = ":memory:")

DBI::dbExecute(con, "SET threads = 4;")
DBI::dbExecute(con, "SET memory_limit = '6GB';")

cat("Running aggregation (may take 10-30 min)...\n")

query <- sprintf("
  CREATE TABLE pts AS
  SELECT
    sci_name,
    scientific_name AS ebird_name,
    ROUND(CAST(longitude AS DOUBLE), 4) AS lon,
    ROUND(CAST(latitude  AS DOUBLE), 4) AS lat,
    COUNT(*) AS n
  FROM read_csv_auto('%s',
    delim = ',', quote = '\"', header = true,
    ignore_errors = true, max_line_size = 10000000
  )
  WHERE sci_name IS NOT NULL AND sci_name != ''
    AND longitude IS NOT NULL AND latitude IS NOT NULL
  GROUP BY sci_name, scientific_name,
    ROUND(CAST(longitude AS DOUBLE), 4),
    ROUND(CAST(latitude  AS DOUBLE), 4)
", normalizePath(EBIRD_FILE, winslash = "/"))

DBI::dbExecute(con, query)

cat("Writing parquet...\n")

DBI::dbExecute(con, sprintf(
  "COPY pts TO '%s' (FORMAT PARQUET)",
  normalizePath(OUT_FILE, winslash = "/")
))

n_rows    <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pts")$n
n_species <- DBI::dbGetQuery(con, "SELECT COUNT(DISTINCT sci_name) AS n FROM pts")$n
DBI::dbDisconnect(con, shutdown = TRUE)

elapsed <- round(difftime(Sys.time(), t0, units = "mins"), 1)
cat(sprintf("Done in %s min. %s rows, %s species. File: %s\n",
            elapsed, format(n_rows, big.mark=","),
            format(n_species, big.mark=","), OUT_FILE))