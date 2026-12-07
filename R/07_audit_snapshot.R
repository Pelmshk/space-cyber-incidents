# ============================================================================
# R/07_audit_snapshot.R
# Аудит сохранённого корпуса и кандидатов без загрузки новых данных
# ============================================================================

#' @importFrom DBI dbConnect dbDisconnect dbGetQuery
#' @importFrom RSQLite SQLite SQLITE_RO
#' @importFrom readr read_rds
#' @keywords internal
"_PACKAGE"

#' Аудит сохранённого корпуса и кандидатов
#'
#' Инспектирует сохранённый корпус упоминаний и кандидатов в инциденты
#' без обращения к внешним источникам. Проверяет согласованность форматов
#' (RDS, CSV, SQLite), покрытие дат по источникам и распределение по месяцам.
#'
#' @param processed_dir каталог с обработанными данными.
#'   По умолчанию — \code{file.path(tempdir(), "spacecyber_processed")}.
#' @return Именованный list с компонентами:
#' \describe{
#'   \item{corpus_rows}{число строк в корпусе (RDS)}
#'   \item{candidate_rows}{число кандидатов в инциденты}
#'   \item{single_url}{число кандидатов с единственным источником}
#'   \item{missing_month}{число кандидатов без месяца публикации}
#'   \item{out_of_scope}{число кандидатов вне скоупа (Kinetic/Physical)}
#'   \item{exports}{data.frame со сравнением строк в RDS/CSV/SQLite}
#'   \item{date_coverage}{data.frame с покрытием дат по источникам}
#'   \item{publication_months}{data.frame с распределением по месяцам}
#' }
#' @export
#' @examplesIf interactive()
#' # После запуска пайплайна:
#' audit <- audit_snapshot()
#' audit$corpus_rows
#' audit$exports
audit_snapshot <- function(processed_dir = file.path(tempdir(), "spacecyber_processed")) {
  corpus_path <- file.path(processed_dir, "corpus_mentions_v1.rds")
  candidates_path <- file.path(processed_dir, "incidents_verified_v1.rds")
  csv_path <- file.path(processed_dir, "corpus_mentions_v1.csv")
  sqlite_path <- file.path(processed_dir, "corpus_mentions_v1.sqlite")
  
  if (!file.exists(corpus_path)) {
    stop("Файл корпуса не найден: ", corpus_path, ". Запустите parse_and_clean().")
  }
  if (!file.exists(candidates_path)) {
    stop("Файл кандидатов не найден: ", candidates_path, ". Запустите verify_merge_label().")
  }
  
  corpus <- readr::read_rds(corpus_path)
  candidates <- readr::read_rds(candidates_path)
  csv <- utils::read.csv(csv_path, fileEncoding = "UTF-8")
  
  # Проверка SQLite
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
  
  # Сравнение форматов экспорта
  exports <- data.frame(
    format = c("RDS", "CSV", "SQLite"),
    rows = c(nrow(corpus), nrow(csv), sqlite_rows),
    stringsAsFactors = FALSE
  )
  exports$row_count_status <- ifelse(
    is.na(exports$rows), "unchecked",
    ifelse(exports$rows == nrow(corpus), "match", "mismatch")
  )
  
  # Покрытие дат по источникам
  sources <- split(corpus$published_date, corpus$raw_source)
  date_coverage <- data.frame(
    source = names(sources),
    rows = as.integer(lengths(sources)),
    missing_publication_date = vapply(
      sources, function(dates) sum(is.na(dates)), integer(1), USE.NAMES = FALSE
    ),
    stringsAsFactors = FALSE
  )
  
  # Распределение по месяцам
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
