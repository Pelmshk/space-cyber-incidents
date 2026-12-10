# ============================================================================
# R/07_audit_snapshot.R
# Аудит сохранённой базы инцидентов
# ============================================================================

#' @importFrom DBI dbConnect dbDisconnect dbGetQuery dbListTables dbListFields
#' @importFrom RSQLite SQLite
#' @keywords internal
"_PACKAGE"

#' Аудит сохранённой базы инцидентов
#'
#' Инспектирует SQLite-базу: схема, число строк, покрытие дат, распределение
#' по месяцам.
#'
#' @param db_path путь к SQLite-файлу.
#'   По умолчанию — "output/space_cyber_db.sqlite".
#' @return Именованный list с компонентами:
#' \describe{
#'   \item{incident_rows}{число строк в таблице incidents}
#'   \item{source_rows}{число строк в таблице incident_sources}
#'   \item{tables}{имена таблиц}
#'   \item{schema}{схема таблицы incidents}
#'   \item{date_coverage}{покрытие дат по векторам}
#'   \item{publication_months}{распределение по месяцам}
#' }
#' @export
#' @examplesIf interactive()
#' audit <- audit_snapshot()
#' audit$incident_rows
audit_snapshot <- function(db_path = "output/space_cyber_db.sqlite") {
  if (!file.exists(db_path)) {
    cli::cli_abort("База данных не найдена: {db_path}. Запустите export_db().")
  }
  
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  tables <- DBI::dbListTables(con)
  schema <- DBI::dbListFields(con, "incidents")
  incident_rows <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM incidents")$n
  source_rows <- if ("incident_sources" %in% tables) {
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM incident_sources")$n
  } else NA_integer_
  
  date_coverage <- DBI::dbGetQuery(con, "
    SELECT vector, COUNT(*) AS n,
           SUM(CASE WHEN first_seen IS NULL THEN 1 ELSE 0 END) AS missing_date
    FROM incidents GROUP BY vector
  ")
  
  publication_months <- DBI::dbGetQuery(con, "
    SELECT strftime('%Y-%m', first_seen) AS publication_month, COUNT(*) AS candidate_count
    FROM incidents GROUP BY publication_month ORDER BY publication_month
  ")
  
  cli::cli_h1("Аудит базы данных: {db_path}")
  cli::cli_alert_info("Таблицы: {paste(tables, collapse = ', ')}")
  cli::cli_alert_info("Строк в incidents: {incident_rows}")
  cli::cli_alert_info("Строк в incident_sources: {source_rows}")
  cli::cli_alert_info("Колонок в incidents: {length(schema)}")
  
  list(
    incident_rows = incident_rows,
    source_rows = source_rows,
    tables = tables,
    schema = schema,
    date_coverage = date_coverage,
    publication_months = publication_months
  )
}
