# NCD-I-01: copy raw source rows into analysis/data/; run only to refresh inputs.
# The J4 candidate net is wider than the J45/J46 definition in 01_clean.R.
# No cleaning, deduplication, outcomes, weights or analytical aggregation in SQL.
# Credentials are read by libpq from .pgpass or environment variables.
required <- c("DBI", "RPostgres")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install first: install.packages(c(", paste(dQuote(missing), collapse = ", "), "))")
DATA <- if (dir.exists("analysis")) "analysis/data" else "data"
dir.create(DATA, recursive = TRUE, showWarnings = FALSE)
con <- DBI::dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"),
  host = Sys.getenv("BPJS_DB_HOST", Sys.getenv("BPJS_DB_HOST")),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")),
  user = Sys.getenv("BPJS_DB_USER", Sys.getenv("PGUSER", Sys.info()[["user"]]))
)
DBI::dbExecute(con, "BEGIN TRANSACTION ISOLATION LEVEL REPEATABLE READ READ ONLY")
q <- function(sql) DBI::dbGetQuery(con, sql)
log <- data.frame(file = character(), rows = integer(), source_rows = integer())
save_data <- function(sql, name, count_sql) {
  x <- q(sql)
  source_rows <- q(count_sql)$n
  stopifnot(nrow(x) == source_rows)
  saveRDS(x, file.path(DATA, name))
  log <<- rbind(log, data.frame(file = name, rows = nrow(x), source_rows = source_rows))
  message(name, ": ", nrow(x), " raw rows")
  invisible(NULL)
}
# IDs are cast to text so their integer digits survive R and CSV round trips.
candidate <- 'upper(concat_ws(\' \', "FKL15A", "FKL16", "FKL17A", "FKL18", "SDX")) ~ \'J4\''
cohort <- paste0('("PSTV01"::bigint)::text IN (SELECT ("PSTV01"::bigint)::text FROM reguler.fkrtl WHERE ', candidate, ")")
cols <- c(
  "PSTV15", "PSTV05", "PSTV03", "PSTV08", "PSTV07", "PSTV09", "PSTV10", "PSTV18",
  "FKL03", "FKL04", "FKL10", "FKL14", "FKL07", "FKL09", "FKL11", "FKL15A", "FKL16", "FKL17A", "FKL18",
  "SDX", "FKL19A", "FKL48", "FKP02", "FKL28", "FKL05", "FKL06", "FKL25", "FKL26"
)
save_data(
  paste0(
    'SELECT ("PSTV01"::bigint)::text AS "PSTV01", year, ',
    paste(DBI::dbQuoteIdentifier(con, cols), collapse = ", "),
    " FROM reguler.fkrtl WHERE ", cohort
  ), "fkrtl_candidates_all_claims.rds",
  paste0("SELECT count(*)::int AS n FROM reguler.fkrtl WHERE ", cohort)
)
partitions <- q("SELECT table_name FROM information_schema.tables WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
writeLines(partitions, file.path(DATA, "fktp_partitions.txt"))
for (tb in partitions) {
  source <- as.character(DBI::dbQuoteIdentifier(con, DBI::Id(schema = "reguler", table = tb)))
  net <- 'upper("FKP15") ~ \'J4\''
  save_data(
    paste0('SELECT ("PSTV01"::bigint)::text AS "PSTV01", "PSTV15", "PSTV05", "PSTV03", "PSTV08", "PSTV07", "PSTV09", "PSTV10", date_kap, "FKP15" FROM ', source, " WHERE ", net),
    paste0(tb, "_candidates.rds"), paste0("SELECT count(*)::int AS n FROM ", source, " WHERE ", net)
  )
}
# All membership snapshots, raw, for population and member/facility geography.
# This intentionally replaces the references' preaggregated population cubes.
save_data(
  'SELECT ("PSTV01"::bigint)::text AS "PSTV01", member_year, "PSTV15", "PSTV05", "PSTV03", "PSTV08", "PSTV07", "PSTV09", "PSTV10", "PSTV13", "PSTV14" FROM reguler.member',
  "member_raw.rds", "SELECT count(*)::int AS n FROM reguler.member"
)
# Raw IDs from all FKRTL rows reproduce the cohort-flow denominator in R.
save_data(
  'SELECT ("PSTV01"::bigint)::text AS "PSTV01" FROM reguler.fkrtl',
  "fkrtl_all_ids.rds", "SELECT count(*)::int AS n FROM reguler.fkrtl"
)
save_data(
  "SELECT icd10_code, icd10_description FROM icd10", "icd10_raw.rds",
  "SELECT count(*)::int AS n FROM icd10"
)
DBI::dbExecute(con, "COMMIT")
DBI::dbDisconnect(con)
log$md5 <- unname(tools::md5sum(file.path(DATA, log$file)))
log$bytes <- file.size(file.path(DATA, log$file))
write.csv(log, file.path(DATA, "extract_manifest.csv"), row.names = FALSE)
writeLines(c(
  paste("# Raw extraction:", Sys.time()),
  "Read-only repeatable-read snapshot of reguler and icd10.",
  "No analytical aggregation; SQL count(*)::int checks source row counts only.",
  "FKRTL candidate people: J4 anywhere in diagnosis fields, all their claims retained.",
  "FKTP candidate rows: J4 anywhere in raw FKP15. All member snapshots retained.",
  "See extract_manifest.csv for counts, sizes and MD5 checksums."
), file.path(DATA, "EXTRACT_LOG.md"))
