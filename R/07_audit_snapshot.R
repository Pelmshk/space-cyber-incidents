# Inspect the saved corpus and incident candidates without fetching new data.
audit_snapshot <- function(processed_dir = file.path("data", "processed")) {
  corpus <- readRDS(file.path(processed_dir, "corpus_mentions_v1.rds"))
  candidates <- readRDS(file.path(processed_dir, "incidents_verified_v1.rds"))
  csv <- read.csv(file.path(processed_dir, "corpus_mentions_v1.csv"),
                  fileEncoding = "UTF-8")

  sqlite_path <- file.path(processed_dir, "corpus_mentions_v1.sqlite")
  sqlite_available <- file.exists(sqlite_path) &&
    requireNamespace("RSQLite", quietly = TRUE) &&
    requireNamespace("DBI", quietly = TRUE)

  sqlite_rows <- NA_integer_
  if (sqlite_available) {
    connection <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path,
                                 flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(connection), add = TRUE)
    sqlite_rows <- DBI::dbGetQuery(
      connection, "SELECT COUNT(*) AS rows FROM corpus_mentions"
    )$rows
  }

  exports <- data.frame(
    format = c("RDS", "CSV", "SQLite"),
    rows = c(nrow(corpus), nrow(csv), sqlite_rows)
  )
  exports$row_count_status <- ifelse(
    is.na(exports$rows), "unchecked",
    ifelse(exports$rows == nrow(corpus), "match", "mismatch")
  )

  sources <- split(corpus$published_date, corpus$raw_source)
  date_coverage <- data.frame(
    source = names(sources),
    rows = as.integer(lengths(sources)),
    missing_publication_date = vapply(
      sources, function(dates) sum(is.na(dates)), integer(1), USE.NAMES = FALSE
    )
  )

  month <- as.data.frame(table(candidates$year_month), stringsAsFactors = FALSE)
  names(month) <- c("publication_month", "candidate_count")

  list(
    corpus_rows = nrow(corpus),
    candidate_rows = nrow(candidates),
    single_url = sum(candidates$n_sources == 1L, na.rm = TRUE),
    missing_month = sum(is.na(candidates$year_month)),
    out_of_scope = sum(candidates$vector == "Kinetic/Physical (Out of Scope)", na.rm = TRUE),
    exports = exports,
    date_coverage = date_coverage,
    publication_months = month
  )
}
